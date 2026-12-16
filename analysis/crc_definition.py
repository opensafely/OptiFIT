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

crc_icdcodes = codelist_from_csv(
    "codelists/user-jck-ng-icd-10-colorectal-cancer-for-colofit.csv",
    column="code",
)

crc_smcodes = codelist_from_csv(
    "codelists/user-jck-ng-colorectal-cancer-for-colofit.csv",
    column="code",
)


study_start_date = "2019-01-01"
study_end_date = "2024-12-31"
follow_up_end_date = "2025-12-31"

dataset = create_dataset()

# 1. Primary care CRC
pc_crc = clinical_events.where(
    clinical_events.snomedct_code.is_in(crc_smcodes)
).where(
    clinical_events.date.is_on_or_before(follow_up_end_date)
).sort_by(
    clinical_events.date
).first_for_patient()
dataset.pc_date = pc_crc.date

# 2. HES / APCS CRC (primary and secondary diagnoses)
hes_crc = apcs.where(
    apcs.all_diagnoses.contains_any_of(crc_icdcodes)
).where(
    apcs.admission_date.is_on_or_before(follow_up_end_date)
).sort_by(
    apcs.admission_date
).first_for_patient()
dataset.hes_date = hes_crc.admission_date

# 3. ONS CRC
dataset.ons_crc = (
    ons_deaths.cause_of_death_is_in(crc_icdcodes)
    & ons_deaths.date.is_on_or_before(follow_up_end_date)
)
dataset.ons_date = case(
    when(dataset.ons_crc).then(ons_deaths.date)
)


# 4. CRC case identification
dataset.crc_case = (
    dataset.pc_date.is_not_null()
    | dataset.hes_date.is_not_null()
    | dataset.ons_date.is_not_null()
).when_null_then(False)

# 5. Earliest CRC date across all three sources
dataset.crc_date = minimum_of(
    dataset.pc_date,
    dataset.hes_date,
    dataset.ons_date
)

# 6. Age at earliest recorded CRC date
dataset.crc_age = patients.age_on(dataset.crc_date)

# 7. Define population
eligible_cohort = (
    dataset.crc_case
    & (dataset.crc_age >= 18)
)

dataset.define_population(eligible_cohort)
dataset.configure_dummy_data(population_size=15000, timeout=900)

# opensafely exec ehrql:v1 generate-dataset analysis/crc_definition.py --output output/dataset_crc.csv.gz