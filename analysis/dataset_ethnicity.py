from ehrql import create_dataset, codelist_from_csv, years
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

# create dummy data
# opensafely exec ehrql:v1 generate-dataset analysis/dataset_definition.py

# Define codelists
# note should probably restrict to just this FIT code 1049361000000101 (see nhs refsets code list)
# as seems to be the used SNOMED code for FIT test in TPP

ethnicity_codes = codelist_from_csv(
    "codelists/opensafely-ethnicity-snomed-0removed.csv",
    column="code",
)


# Define the study population
# Note: patients must have a practice registration that spans the enter_date and 2026-01-01,
# and be aged 18 or older at the time of their first FIT test
study_start_date = "2019-01-01"
study_end_date = "2024-12-31"

## Age 18 or older on 01/01/2019
age_at_start = patients.age_on(study_start_date)
age_eligible = (
    age_at_start.is_not_null()
    & (age_at_start >= 18)
    & (age_at_start < 110)
)

# Define eligibility criteria
## is alive at start
is_alive = patients.is_alive_on(study_start_date)

has_registration = (
    practice_registrations.for_patient_on(study_start_date)
    .exists_for_patient()
)

## Combine eligibility criteria
eligible_cohort = (
    everyone
    & is_alive
    & age_eligible
    & has_registration
)