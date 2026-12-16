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

ethnicity_codes = codelist_from_csv(
    "codelists/opensafely-ethnicity-snomed-0removed.csv",
    column="code",
    category_column="Grouping_16",
)
eth_gp = (
    clinical_events
    .where(clinical_events.snomedct_code.is_in(ethnicity_codes))
    .sort_by(clinical_events.date)
    .last_for_patient()
)

dataset = create_dataset()
dataset.sex = patients.sex

## ---------- 2019 ----------
age_2019 = patients.age_on("2019-07-01")
denom_2019 = (
    practice_registrations.for_patient_on("2019-07-01").exists_for_patient()
    & patients.is_alive_on("2019-07-01")
    & (age_2019 >= 18)
    & (age_2019 < 110)
)
dataset.denom_2019 = denom_2019
dataset.age_2019 = age_2019
dataset.region_2019 = practice_registrations.for_patient_on("2019-07-01").practice_nuts1_region_name
dataset.imd_2019 = addresses.for_patient_on("2019-07-01").imd_quintile
dataset.eth_sus2019 = ethnicity_from_sus.code
dataset.eth_gp2019 = eth_gp.snomedct_code.to_category(ethnicity_codes)

## ---------- 2020 ----------
age_2020 = patients.age_on("2020-07-01")
denom_2020 = (
    practice_registrations.for_patient_on("2020-07-01").exists_for_patient()
    & patients.is_alive_on("2020-07-01")
    & (age_2020 >= 18)
    & (age_2020 < 110)
)
dataset.denom_2020 = denom_2020
dataset.age_2020 = age_2020
dataset.region_2020 = practice_registrations.for_patient_on("2020-07-01").practice_nuts1_region_name
dataset.imd_2020 = addresses.for_patient_on("2020-07-01").imd_quintile
dataset.eth_sus2020 = ethnicity_from_sus.code
dataset.eth_gp2020 = eth_gp.snomedct_code.to_category(ethnicity_codes)

## ---------- 2021 ----------
age_2021 = patients.age_on("2021-07-01")
denom_2021 = (
    practice_registrations.for_patient_on("2021-07-01").exists_for_patient()
    & patients.is_alive_on("2021-07-01")
    & (age_2021 >= 18)
    & (age_2021 < 110)
)
dataset.denom_2021 = denom_2021
dataset.age_2021 = age_2021
dataset.region_2021 = practice_registrations.for_patient_on("2021-07-01").practice_nuts1_region_name
dataset.imd_2021 = addresses.for_patient_on("2021-07-01").imd_quintile
dataset.eth_sus2021 = ethnicity_from_sus.code
dataset.eth_gp2021 = eth_gp.snomedct_code.to_category(ethnicity_codes)

## ---------- 2022 ----------
age_2022 = patients.age_on("2022-07-01")
denom_2022 = (
    practice_registrations.for_patient_on("2022-07-01").exists_for_patient()
    & patients.is_alive_on("2022-07-01")
    & (age_2022 >= 18)
    & (age_2022 < 110)
)
dataset.denom_2022 = denom_2022
dataset.age_2022 = age_2022
dataset.region_2022 = practice_registrations.for_patient_on("2022-07-01").practice_nuts1_region_name
dataset.imd_2022 = addresses.for_patient_on("2022-07-01").imd_quintile
dataset.eth_sus2022 = ethnicity_from_sus.code
dataset.eth_gp2022 = eth_gp.snomedct_code.to_category(ethnicity_codes)

## ---------- 2023 ----------
age_2023 = patients.age_on("2023-07-01")
denom_2023 = (
    practice_registrations.for_patient_on("2023-07-01").exists_for_patient()
    & patients.is_alive_on("2023-07-01")
    & (age_2023 >= 18)
    & (age_2023 < 110)
)
dataset.denom_2023 = denom_2023
dataset.age_2023 = age_2023
dataset.region_2023 = practice_registrations.for_patient_on("2023-07-01").practice_nuts1_region_name
dataset.imd_2023 = addresses.for_patient_on("2023-07-01").imd_quintile
dataset.eth_sus2023 = ethnicity_from_sus.code
dataset.eth_gp2023 = eth_gp.snomedct_code.to_category(ethnicity_codes)

## ---------- 2024 ----------
age_2024 = patients.age_on("2024-07-01")
denom_2024 = (
    practice_registrations.for_patient_on("2024-07-01").exists_for_patient()
    & patients.is_alive_on("2024-07-01")
    & (age_2024 >= 18)
    & (age_2024 < 110)
)
dataset.denom_2024 = denom_2024
dataset.age_2024 = age_2024
dataset.region_2024 = practice_registrations.for_patient_on("2024-07-01").practice_nuts1_region_name
dataset.imd_2024 = addresses.for_patient_on("2024-07-01").imd_quintile
dataset.eth_sus2024 = ethnicity_from_sus.code
dataset.eth_gp2024 = eth_gp.snomedct_code.to_category(ethnicity_codes)

## ---------- 2025 ----------


## ---------- who is in the dataset ----------
# Create the dataset and define the population
dataset.define_population(
    denom_2019 | denom_2020 | denom_2021 | denom_2022 | denom_2023 | denom_2024
)
dataset.configure_dummy_data(population_size=14000, timeout=900)

# opensafely exec ehrql:v1 generate-dataset analysis/denominator_definition.py --output output/dataset_denominator.csv.gz