from ehrql import create_dataset, codelist_from_csv, years, days, minimum_of, case, when
from ehrql.tables.core import (
    clinical_events,
    medications,
    ons_deaths,
    patients,
    practice_registrations,
)
from ehrql.tables.tpp import (
    addresses,
    apcs,
    apcs_cost,
    appointments,
    clinical_events,
    clinical_events_ranges,
    covid_therapeutics,
    decision_support_values,
    ec,
    ec_cost,
    emergency_care_attendances,
    ethnicity_from_sus,
    household_memberships_2020,
    medications,
    occupation_on_covid_vaccine_record,
    ons_deaths,
    opa,
    opa_cost,
    opa_diag,
    opa_proc,
    open_prompt,
    parents,
    patients,
    practice_registrations,
    sgss_covid_all_tests,
    ukrr,
    vaccinations,
    wl_clockstops,
    wl_openpathways,
)

fit_codes = codelist_from_csv(
    "codelists/user-joewest-fit-and-fob-snomed.csv",
    column="code",
)

study_start_date = "2019-01-01"
study_end_date = "2024-12-31"

fit_event = (
    clinical_events_ranges
    .where(clinical_events_ranges.snomedct_code.is_in(fit_codes))
    .where(clinical_events_ranges.numeric_value.is_not_null())
    .where(clinical_events_ranges.numeric_value >= 0)
    .where(clinical_events_ranges.date.is_on_or_after(study_start_date))
    .where(clinical_events_ranges.date.is_on_or_before(study_end_date))
)
index_fit = (
    fit_event
    .sort_by(clinical_events_ranges.date, -clinical_events_ranges.numeric_value)
    .first_for_patient()
)
index_fit_date = index_fit.date

# Define eligibility criteria
## is alive at index FIT
is_alive = patients.is_alive_on(index_fit_date)

## is registered at FIT
has_registration = (
    practice_registrations.for_patient_on(index_fit_date)
    .exists_for_patient()
)

## Age 18 or older at index FIT
## Define the age of patients at the time of their first FIT test
age_at_index_fit = patients.age_on(index_fit_date)
age_eligible = (
    age_at_index_fit.is_not_null()
    & (age_at_index_fit >= 18)
    & (age_at_index_fit <= 110)
)

## Has valid index FIT
has_index_fit = index_fit_date.is_not_null()

## Combine eligibility criteria
eligible_cohort = (
    has_index_fit
    & is_alive
    & age_eligible
    & has_registration
)

# Registration observation window: 1 year before to 1 year after FIT
registration_window_start = index_fit_date - years(1)
registration_window_end = index_fit_date + years(1)

# Registration records overlapping this window
registration_period = (
    practice_registrations
    .where(
        practice_registrations.start_date.is_on_or_before(
            registration_window_end
        )
    )
    .where(
        practice_registrations.end_date.is_on_or_after(
            registration_window_start
        )
        | practice_registrations.end_date.is_null()
    )
)

# Create separate patient-level dataset
dataset = create_dataset()
dataset.define_population(eligible_cohort)
dataset.configure_dummy_data(population_size=10000, timeout=900)


# Index FIT date
dataset.index_fit_date = index_fit_date

# Number of registration records overlapping the 2-year window
dataset.n_registrations = registration_period.count_for_patient()

# Earliest registration start date among records overlapping the window
dataset.earliest_registration_start = (
    registration_period.start_date.minimum_for_patient()
)

# Latest recorded registration end date among records overlapping the window
dataset.latest_registration_end = (
    registration_period.end_date.maximum_for_patient()
)

# At least one registration record with no recorded end date
dataset.has_open_registration = (
    registration_period
    .where(registration_period.end_date.is_null())
    .exists_for_patient()
)

# Does one registration record cover the 1-year window after fit?
dataset.single_record_spans_1_year = (
    practice_registrations
    .spanning(index_fit_date, registration_window_end)
    .exists_for_patient()
)

# Does one registration record cover the entire 2-year window?
dataset.single_record_spans_2_years = (
    practice_registrations
    .spanning(registration_window_start, registration_window_end)
    .exists_for_patient()
)


# opensafely exec ehrql:v1 generate-dataset analysis/follow_up_definition.py --output output/dataset_follow_up.csv.gz