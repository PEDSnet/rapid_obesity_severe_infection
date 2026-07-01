# build cohort
start_date = as.Date("2016-01-01")
end_date = as.Date("2023-12-31")

message("Patients with at least 1 BMI measurement")
bmi_tbl <- cdm_tbl('measurement_anthro') %>% 
    filter(measurement_concept_id==2000000043L) %>% # BMI z scores
    filter(!is.na(value_as_number)) %>% #, value_as_number>=-4, value_as_number<=8) %>%
    mutate(bmi_measurement_id=as.integer(regexp_extract(value_source_value, '\\d+'))) %>%
    select(bmi_z_measurement_id=measurement_id, 
            person_id, 
            bmi_date=measurement_date, 
            bmi_z=value_as_number, 
            bmi_measurement_id,
            site,
            visit_occurrence_id) %>% 
    inner_join(cdm_tbl("measurement_anthro") %>% 
                filter(measurement_concept_id==3038553L) %>% 
                select(bmi_measurement_id=measurement_id, 
                        bmi=value_as_number), by='bmi_measurement_id') %>% 
    # inner_join(cdm_tbl("measurement_anthro") %>% 
    #             filter(measurement_concept_id==2000000042L) %>% 
    #             select(height_z_measurement_id=measurement_id, 
    #                     height_z=value_as_number, value_source_value, measurement_source_value), by='height_z_measurement_id') %>% 
    # inner_join(cdm_tbl("measurement_anthro") %>% 
    #             filter(measurement_concept_id==2000000041L) %>% 
    #             select(weight_z_measurement_id=measurement_id, 
    #                     weight_z=value_as_number), by='weight_z_measurement_id') %>% 
    compute_new()

# bmi_tbl %>% arrange(bmi_measurement_id) %>% view()
bmi_tbl %>% output_tbl("all_bmi")

message("BMI measurements within start and end dates")
bmi_tbl_date <- results_tbl("all_bmi") %>% 
    filter(bmi_date>=start_date, bmi_date<=end_date) %>%
    compute_new()

# some visits dont have a voi, all from stanford????
# bmi_tbl_date %>%
#     filter(is.na(visit_occurrence_id)) %>%
#     group_by(site) %>%
#     summarise(n_bmi=n(), n_persons=n_distinct(person_id))

message("BMI measurements from outpatient visits")
# double check if all records were mapped correctly
bmi_tbl_outpatient <- bmi_tbl_date %>% 
    left_join(cdm_tbl("visit_occurrence") %>% 
                # filter(visit_concept_id==9201L) %>% 
                select(visit_occurrence_id, visit_concept_id), by='visit_occurrence_id') %>%
    # filter(is.na(visit_concept_id)) %>% count()
    filter(visit_concept_id %in% c(2000000469, 9202)) %>%
    compute_new()

bmi_tbl_outpatient %>%
    group_by(site) %>%
    summarise(n_bmi=n(), n_persons=n_distinct(person_id))

bmi_tbl_outpatient %>% output_tbl("bmi_outpatient")

message("BMI categorizations from BMI values")
library(childsds)

# we need age and sex of the patients
bmi_tbl_demo <- bmi_tbl_outpatient %>%
                    left_join(cdm_tbl("person") %>%
                                select(person_id, birth_date, 
                                        ethnicity_concept_name, gender_concept_name, race_concept_name, location_id), by = "person_id") %>%
                    compute_new()

# need to reformat to match childsds reference levels
bmi_tbl_demo <- bmi_tbl_demo %>% 
                    mutate(gender = case_when(gender_concept_name == "MALE" ~ "male",
                                            gender_concept_name == "FEMALE" ~ "female",
                                            TRUE ~ NA)) %>%
                    mutate(age_at_bmi = date_diff('day', birth_date, bmi_date)/365.25) %>%
                    mutate(age_months_at_bmi = date_diff('month', birth_date, bmi_date))

bmi_tbl_demo %>% output_tbl("bmi_outpatient_demo")

# patients must be between 2 and 20 yrs-old to compute bmi
bmi_tbl_valid <- results_tbl("bmi_outpatient_demo") %>%
                    filter(age_at_bmi >= 2, age_at_bmi <= 20) %>%
                    compute_new()

# since pnorm() doesn't work well with Trino table
# we'll define weight categories based on z-scores 
# 5th: −1.6449
# 85th: 1.0364
# 95th: 1.6449
ref <- get_95_perc_val() %>%
            distinct(sex, age, .keep_all = TRUE)

bmi_tbl_cat <- bmi_tbl_valid %>% 
    mutate(age_at_bmi = round(as.numeric(age_at_bmi), 1)) %>%
    left_join(ref, by = c("gender" = "sex", "age_at_bmi" = "age"), copy = TRUE) %>%
    # filter(is.na(perc_95_0)) %>%
    # mutate(bmi_perc = pnorm(bmi_z) * 100) %>%
    mutate(bmi_category=case_when(bmi_z < -1.6449 ~ "Underweight", # equivalent to bmi_perc < 5
                                bmi_z >= -1.6449 & bmi_z < 1.0364 ~ "Healthy weight", # equivalent to bmi_perc >= 5 & bmi_perc < 85
                                bmi_z >= 1.0364 & bmi_z < 1.6449 ~ "Overweight", # bmi_perc >= 85 & bmi_perc < 95
                                bmi_z >= 1.6449 & bmi < 120*perc_95_0 ~ "Obesity class 1",
                                (bmi >= 120*perc_95_0 & bmi < 140*perc_95_0) | (bmi >=35 & bmi <40)~ "Obesity class 1",
                                (bmi >= 140*perc_95_0) | (bmi >=40)~ "Obesity class 2",
                                !is.na(bmi_z) ~ "Other",
                                TRUE ~ NA)) %>%
     compute_new()

bmi_tbl_cat %>% 
    group_by(bmi_category) %>%
    summarise(n_bmi=n(), n_persons=n_distinct(person_id))

bmi_tbl_cat %>% output_tbl("bmi_outpatient_cat")

# exclude invalid bmi records
# exclude implausible values
# for dates with multiple values, take a random one
# can't take the earliest BMI as the index yet, for patients with multiple BMI, may be the one qualifying for the cohort
# is not the earliest one
bmi_tbl_index <- results_tbl("bmi_outpatient_cat") %>%
    filter(bmi_z >= -4, bmi_z <= 8) %>%
    filter(bmi_category != "Underweight") %>%
    distinct(person_id, bmi_date, .keep_all = TRUE) %>% 
    compute_new()

bmi_tbl_index %>% 
    output_tbl("bmi_outpatient_index")

############### Exclusions ############################################################################
# look for qualifying person_id, BMI pairs with at least 1 visit in the year prior
prior_visits_1 <- results_tbl("bmi_outpatient_index") %>%
                select(person_id, bmi_date, site) %>% 
                left_join(cdm_tbl("visit_occurrence") %>% 
                            select(person_id, visit_start_date, visit_end_date), by = "person_id") %>%
                compute_new()

prior_visits_2 <- results_tbl("bmi_outpatient_index") %>%
                        select(person_id, bmi_date, site) %>% 
                        left_join(cdm_tbl("visit_detail") %>% 
                                select(person_id, 
                                        visit_start_date = visit_detail_start_date, 
                                        visit_end_date = visit_detail_end_date), by = "person_id") %>% compute_new() 

prior_visits_1 %>%
    union(prior_visits_2) %>%
    mutate(visit_prior_days = date_diff('day', bmi_date, visit_start_date)) %>%
    filter(visit_prior_days < 0, visit_prior_days >-365) %>%
    distinct(person_id, bmi_date, site) %>%
    output_tbl("with_prior_visits")

# check for qualifying person_id, BMI pairs with at least 1 visit within 18 months after bmi dates
prior_visits_1 %>%
    union(prior_visits_2) %>%
    mutate(visit_followup_days = date_diff('day', bmi_date, visit_end_date)) %>%
    filter(visit_followup_days > 0, visit_followup_days < 545) %>%
    distinct(person_id, bmi_date, site) %>%
    output_tbl("with_followup_visits")

# check for patients qualifying for both prior and follow-up visits
# results_tbl("with_prior_visits") %>%
#     inner_join(results_tbl("with_followup_visits"), by = c("person_id", "bmi_date", "site")) %>%
#     output_tbl("with_prior_and_followup_visits")

# get geocode data
# for patients with more than 1 geocode record, we will use the one right before the index date, if not available, we will use the one closest to the index date
results_tbl("bmi_outpatient_index") %>%
    select(person_id, index_date = bmi_date) %>%
    get_nearest_tracts(cohort = .,
                    output_table_name = 'with_geocode')

# compute ADI from geocode data
adi_tbl <- get_adi(cohort_tbl = results_tbl("with_geocode_2020") %>%
                                  select(person_id, bmi_date = index_date, 
                                        census_block_group, site, 
                                        geocode_start_date = start_date, 
                                        geocode_end_date = end_date), 
                      adi = read_csv('./specs/US_2022_ADI_Census_Block_Group_v4_0_1.csv', col_types = 'cccc')) %>% 
            compute_new()

adi_tbl %>% output_tbl("with_adi_2020")

# get all infection dx
# exclude patients with an ED or hospitalization with infection dx within 3 years before index infection

################# Covariates ####################################################################################
# patients with an infectious disease diagnosis ever 
infection_tbl_1 <- cdm_tbl("condition_occurrence") %>% 
        inner_join(results_tbl("all_infection_dx_final"), by = c("condition_source_concept_id" = "concept_id")) %>% 
        inner_join(results_tbl("bmi_outpatient_index") %>% select(person_id, bmi_date), by = "person_id") %>%
        compute_new()
infection_tbl_1 %>% output_tbl("all_infection")
# we can skip checking for condition_concept_id
# infection_tbl_2 <- cdm_tbl("condition_occurrence") %>%
#         inner_join(results_tbl("all_infection_dx_final"), by = c("condition_concept_id" = "concept_id")) %>% 
#         inner_join(results_tbl("with_prior_visits") %>% select(person_id, index_date)) %>%
#         compute_new()

# check for capture across institutions and year
# looks good 
results_tbl("all_infection") %>% 
    mutate(year = year(as.Date(condition_start_date))) %>%
    group_by(site, year) %>%
    summarise(n_dx = n_distinct(condition_occurrence_id), 
            # n_person = n_distinct(person_id)
            ) %>% collect() %>%
    arrange(year) %>%
    pivot_wider(names_from = "year", values_from = "n_dx")

# now get the visit type associated with those infection dx
infection_tbl <- results_tbl("all_infection") %>%
    mutate(infection_days = date_diff('day', bmi_date, condition_start_date)) %>%
    # filter(prior_infection_days < 0, prior_infection_days >=-(365.25*3)) %>%
    select(person_id, bmi_date, 
            infection_date = condition_start_date, 
            infection_visit_occurrence_id = visit_occurrence_id, 
            infection_visit_detail_id = visit_detail_id, 
            infection_days) %>%
    filter(!is.na(infection_visit_occurrence_id) | !is.na(infection_visit_detail_id)) %>%
    left_join(cdm_tbl("visit_occurrence") %>% 
                select(person_id, visit_occurrence_id, visit_concept_id), by = c("person_id", "infection_visit_occurrence_id" = "visit_occurrence_id")) %>%
    left_join(cdm_tbl("visit_detail") %>% 
                select(person_id, visit_detail_id, #visit_occurrence_id, 
                visit_detail_source_value), by = c("person_id", "infection_visit_detail_id" = "visit_detail_id")) %>% compute_new()

infection_tbl %>% output_tbl("all_infection_w_visit_types")

# check to make sure either visit_occurrence_id or visit_detail_id was matched
results_tbl("all_infection_w_visit_types") %>%
    filter(is.na(visit_concept_id), is.na(visit_detail_source_value)) 

# only include severse infection, aka, infections happened at hospitalization or ED
results_tbl("all_infection_w_visit_types") %>% 
    filter(visit_concept_id %in% c(9201, 2000001532, 9203, 2000000048) |
        sql("REGEXP_LIKE(visit_detail_source_value, '(?i)Inpatient|Emergency')")) %>% # i is for case-insensitive match) 
    # distinct(person_id, bmi_date) %>% 
    output_tbl("severe_infection")

# look for patients with asthma diagnosis
asthma_tbl <- cdm_tbl("condition_occurrence") %>% 
        inner_join(load_codeset("dx_asthma"), by = c("condition_concept_id" = "concept_id")) %>% 
        inner_join(results_tbl("bmi_outpatient_index") %>% select(person_id, bmi_date), by = "person_id") %>%
        select(person_id, bmi_date, 
            asthma_date = condition_start_date) %>%
        distinct() %>%
        mutate(asthma_days = date_diff('day', bmi_date, asthma_date)) %>%
        compute_new()
asthma_tbl %>% output_tbl("all_asthma")

# look for patients with type 2 diabetes
# codeset is a mix of SNOMED and ICD9, 10
diabetes_tbl_1 <- cdm_tbl("condition_occurrence") %>% 
        inner_join(results_tbl("dx_type_2_diabetes_final"), by = c("condition_concept_id" = "concept_id")) %>% 
        inner_join(results_tbl("bmi_outpatient_index") %>% select(person_id, bmi_date), by = "person_id") %>%
        select(person_id, bmi_date, 
            diabetes_date = condition_start_date, site) %>%
        distinct() %>%
        mutate(diabetes_days = date_diff('day', bmi_date, diabetes_date)) %>%
        compute_new()

diabetes_tbl_2 <- cdm_tbl("condition_occurrence") %>% 
        inner_join(results_tbl("dx_type_2_diabetes_final"), by = c("condition_source_concept_id" = "concept_id")) %>% 
        inner_join(results_tbl("bmi_outpatient_index") %>% select(person_id, bmi_date), by = "person_id") %>%
        select(person_id, bmi_date, 
            diabetes_date = condition_start_date, site) %>%
        distinct() %>%
        mutate(diabetes_days = date_diff('day', bmi_date, diabetes_date)) %>%
        compute_new()

diabetes_tbl_1 %>%
    union(diabetes_tbl_2) %>%
    distinct() %>%
    output_tbl("all_type_2_diabetes")

# patients with maglinancy
cancer_tbl_1 <- cdm_tbl("condition_occurrence") %>%
        inner_join(load_codeset("dx_cancer"), by = c("condition_concept_id" = "concept_id")) %>% 
        inner_join(results_tbl("bmi_outpatient_index") %>% select(person_id, bmi_date), by = "person_id") %>%
        select(person_id, bmi_date, 
            cancer_date = condition_start_date, site) %>%
        distinct() %>%
        mutate(cancer_days = date_diff('day', bmi_date, cancer_date)) %>%
        compute_new()

cancer_tbl_2 <- cdm_tbl("condition_occurrence") %>%
        inner_join(results_tbl("dx_cancer"), by = c("condition_source_concept_id" = "concept_id")) %>% 
        inner_join(results_tbl("bmi_outpatient_index") %>% select(person_id, bmi_date), by = "person_id") %>%
        select(person_id, bmi_date, 
            cancer_date = condition_start_date, site) %>%
        distinct() %>%
        mutate(cancer_days = date_diff('day', bmi_date, cancer_date)) %>%
        compute_new()

# enrich with condition source value
cancer_tbl_1 %>%
    union(cancer_tbl_2) %>%
    distinct() %>%
    output_tbl("all_cancer")

# patients with HIV
hiv_tbl <- cdm_tbl("condition_occurrence") %>%
        inner_join(load_codeset("dx_hiv"), by = c("condition_concept_id" = "concept_id")) %>% 
        inner_join(results_tbl("bmi_outpatient_index") %>% select(person_id, bmi_date), by = "person_id") %>%
        select(person_id, bmi_date, 
            hiv_date = condition_start_date, site) %>%
        distinct() %>%
        mutate(hiv_days = date_diff('day', bmi_date, hiv_date)) %>%
        compute_new()

hiv_tbl %>%
    distinct() %>%
    output_tbl("all_hiv")


# patients with solid-organ or hematopoietic stem-cell transplant
# patients with primary immonodeficiency

# last visit date for censoring
last_visit <- cdm_tbl("visit_occurrence") %>%
        inner_join(results_tbl("bmi_outpatient_index") %>% select(person_id), by = "person_id") %>%
        select(person_id, 
            last_visit_date = visit_end_date, site) %>%
        distinct() %>%
        compute_new()
last_visit %>% output_tbl("last_visit")

# death
cdm_tbl("death") %>%
    inner_join(results_tbl("bmi_outpatient_index") %>% distinct(person_id), by = "person_id") %>%
    select(person_id, site, death_date) %>%
    output_tbl("all_death")
    
# infection-related death: ??? need inputs from clinician
results_tbl("all_death") %>%
    inner_join(results_tbl('all_infection_w_visit_types') %>%
                distinct(person_id, condition_start_date), by = "person_id") %>%
    mutate(death_days = date_diff('day', condition_start_date, death_date)) %>%
    filter(death_days>=0, death_days<=7)


