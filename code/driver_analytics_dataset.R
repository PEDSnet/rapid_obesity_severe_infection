#' Building the data analytics dataset for the study
start_date = as.Date("2016-01-01")
end_date = as.Date("2023-12-31")

# The cohort was built and derived from v61; only the visit types were from v62 because of better visit type coding in this version

# Start from patients with at least 1 valid outpatient BMI during the predefined study period
# and at least 1 outpatient visit from the year prior
cohort_tbl <- results_tbl("with_prior_visits") 

cohort_tbl %>% distinct_ct()
# make sure that BMI cat is valid
# cohort_tbl %>% filter(is.na(bmi_category))

#############################################################################################
# (1) exclude patients with any of the following conditions within 12 months before BMI
look_back_window <- 1 #year
prior_dx_tbl_1 <- #results_tbl("all_asthma") %>% 
#     select(person_id, bmi_date, prior_dx_date = asthma_date) %>%
#     mutate(prior_dx_type = "asthma") %>%
    # union(results_tbl("all_type_2_diabetes") %>% 
    #         select(person_id, bmi_date, prior_dx_date = diabetes_date) %>%
    #         mutate(prior_dx_type = "Type 2 diabetes")) %>%
    results_tbl("all_cancer") %>% 
            select(person_id, bmi_date, prior_dx_date = cancer_date) %>%
            mutate(prior_dx_type = "cancer") %>%
    union(results_tbl("all_hiv") %>% 
            select(person_id, bmi_date, prior_dx_date = hiv_date) %>%
            mutate(prior_dx_type = "HIV")) %>%
    union(results_tbl("all_immuno_deficiency") %>% 
            select(person_id, bmi_date, prior_dx_date = immunodef_date) %>%
            mutate(prior_dx_type = "Primary Immmuno Deficiency")) %>%
    mutate(prior_dx_days = date_diff('day', prior_dx_date, bmi_date)) %>%
    filter(prior_dx_days > 0 & prior_dx_days < look_back_window*365.25) %>% # within 12 months before BMI
    distinct(person_id, bmi_date)

# for transplant, exclude if ever received a transplant
prior_dx_tbl_2 <- results_tbl("all_solid_organ_transplant") %>% 
            select(person_id, bmi_date, prior_dx_date = transplant_date) %>%
            mutate(prior_dx_type = "Solid-organ transplant") %>%
    union(results_tbl("all_stem_cell_transplant") %>% 
            select(person_id, bmi_date, prior_dx_date = transplant_date) %>%
            mutate(prior_dx_type = "Hematopoietic transplant")) %>%
    mutate(prior_dx_days = date_diff('day', prior_dx_date, bmi_date)) %>%
    filter(prior_dx_days > 0) %>% #any time before
    distinct(person_id, bmi_date)

cohort_tbl_1 <- cohort_tbl %>%
    anti_join(prior_dx_tbl_1, by = c("person_id", "bmi_date")) %>%
    anti_join(prior_dx_tbl_2, by = c("person_id", "bmi_date")) 
cohort_tbl_1 %>% distinct_ct()
cohort_tbl_1 %>% output_tbl("cohort_with_prior_dx_excluded")

#############################################################################################
# (2a) only include patients with at least 1 visit following BMI index within 24 months
cohort_tbl_2 <- results_tbl("cohort_with_prior_dx_excluded") %>%
    inner_join(results_tbl("last_visit") %>%
                select(person_id, last_visit_date), by = "person_id") %>%
    mutate(last_visit_days = date_diff('day', bmi_date, last_visit_date)) %>%
    filter(last_visit_days > 0, last_visit_days <= 2*365.25) %>% 
    distinct(person_id, bmi_date, .keep_all = TRUE) %>% # need bmi_z_measurement_id
    compute_new()

cohort_tbl_2 %>% distinct_ct()
cohort_tbl_2 %>% output_tbl("cohort_with_followup_visit_within_24_months")

# (2b) or only include patients with at least 1 visit following BMI index EVER
cohort_tbl_2 <- results_tbl("cohort_with_prior_dx_excluded") %>%
    inner_join(results_tbl("last_visit") %>%
                select(person_id, last_visit_date), by = "person_id") %>%
    mutate(last_visit_days = date_diff('day', bmi_date, last_visit_date)) %>%
    filter(last_visit_days > 0) %>% 
    distinct(person_id, bmi_date, .keep_all = TRUE) %>% # need bmi_z_measurement_id
    compute_new()

cohort_tbl_2 %>% distinct_ct()
cohort_tbl_2 %>% output_tbl("cohort_with_followup_visit")

#############################################################################################
# (3a) exclude patients with a severe infections within 36 months before BMI index from (2a)
look_back_window <- 3 #year
prior_severe_dx <- results_tbl("cohort_with_followup_visit_within_24_months") %>%
                inner_join(results_tbl("severe_infection") %>%
                            select(person_id,
                            infection_date), by = c("person_id")) %>%
                mutate(prior_severe_dx_days = date_diff('day', infection_date, bmi_date)) %>%
                filter(prior_severe_dx_days >= 0 & prior_severe_dx_days <= look_back_window*365.25) %>% # within 12 months before BMI
                distinct(person_id, bmi_date)

cohort_tbl_3 <- results_tbl("cohort_with_followup_visit_within_24_months") %>%
    anti_join(prior_severe_dx, by = c("person_id", "bmi_date"))

cohort_tbl_3 %>% distinct_ct()
cohort_tbl_3 %>% output_tbl("cohort_with_prior_severe_infection_excluded_24months_fu")


# (3b) exclude patients with a severe infections within 36 months before BMI index from (2a)
look_back_window <- 3 #year
prior_severe_dx <- results_tbl("cohort_with_followup_visit") %>%
                inner_join(results_tbl("severe_infection") %>%
                            select(person_id,
                            infection_date), by = c("person_id")) %>%
                mutate(prior_severe_dx_days = date_diff('day', infection_date, bmi_date)) %>%
                filter(prior_severe_dx_days >= 0 & prior_severe_dx_days <= look_back_window*365.25) %>% # within 12 months before BMI
                distinct(person_id, bmi_date)

cohort_tbl_3 <- results_tbl("cohort_with_followup_visit") %>%
    anti_join(prior_severe_dx, by = c("person_id", "bmi_date"))

cohort_tbl_3 %>% distinct_ct()
cohort_tbl_3 %>% output_tbl("cohort_with_prior_severe_infection_excluded")

#############################################################################################
# (4a) patients between >=2 and <18 years old at the time of BMI index
age_max <- 18 # years of age
age_min <- 2 # years of age
cohort_tbl_4 <- results_tbl("cohort_with_prior_severe_infection_excluded_24months_fu") %>%
                        inner_join(cdm_tbl("person") %>%
                                    select(person_id, birth_date), by = "person_id") %>%
                        mutate(age_at_bmi = date_diff('year', birth_date, bmi_date)) %>%
                        filter(age_at_bmi >= age_min, age_at_bmi < age_max) %>% compute_new()

cohort_tbl_4 %>% distinct_ct()

# take the earliest qualifying bmi
cohort_tbl_4 %>%
    group_by(person_id) %>%
    slice_min(bmi_date, n = 1, with_ties = FALSE) %>%
    rename(index_date = bmi_date) %>%
    rename(age_at_index = age_at_bmi) %>%
    output_tbl("final_cohort_24months_fu")

# (4b) patients between >=2 and <18 years old at the time of BMI index
age_max <- 18 # years of age
age_min <- 2 # years of age
cohort_tbl_4 <- results_tbl("cohort_with_prior_severe_infection_excluded") %>%
                        inner_join(cdm_tbl("person") %>%
                                    select(person_id, birth_date), by = "person_id") %>%
                        mutate(age_at_bmi = date_diff('year', birth_date, bmi_date)) %>%
                        filter(age_at_bmi >= age_min, age_at_bmi < age_max) %>% compute_new()

cohort_tbl_4 %>% distinct_ct()

# take the earliest qualifying bmi
cohort_tbl_4 <- cohort_tbl_4 %>%
    group_by(person_id) %>%
    slice_min(bmi_date, n = 1, with_ties = FALSE) %>%
    rename(index_date = bmi_date) %>%
    rename(age_at_index = age_at_bmi) %>% ungroup()

# exclude patients with missing ADI values
cohort_tbl_4 %>%
    left_join(results_tbl("with_adi_2020") %>%
                select(person_id, bmi_date, adi_quintiles), by = c("index_date" = "bmi_date", "person_id")) %>%
    filter(!is.na(adi_quintiles), adi_quintiles != "Not Available") %>% 
    select(-adi_quintiles) %>%
    output_tbl("final_cohort")

#####################################################################################
####### Collect Covariates for Analytics Dataset
look_back_window <- 1 #year
cohort_final <- results_tbl("final_cohort") %>% #distinct_ct()
                    select(-last_visit_date, -last_visit_days)
cohort_final %>% count()   
cohort_final %>% distinct_ct() 

# get baseline eczema status
eczema_tbl <- cohort_final %>%
    left_join(results_tbl("all_eczema") %>%
                select(person_id, bmi_date, eczema_date), by = c("index_date" = "bmi_date", "person_id")) %>%
    filter(date_diff('day', eczema_date, index_date) > 0,
            date_diff('day', eczema_date, index_date) <= look_back_window*365.25) %>% # only include eczema prior to BMI index
    distinct(person_id, index_date)

# get baseline diabetes status
# count number of type 2 diabetes codes 
diabetes_2_tbl <- cohort_final %>%
    left_join(results_tbl("all_type_2_diabetes") %>%
                select(person_id, bmi_date, diabetes_date), by = c("index_date" = "bmi_date", "person_id")) %>%
    filter(date_diff('day', diabetes_date, index_date) > 0,
            date_diff('day', diabetes_date, index_date) <= look_back_window*365.25) %>% # only include eczema prior to BMI index
    group_by(person_id, index_date) %>%
    summarise(n_type_2 = n_distinct(diabetes_date)) %>% ungroup()

# count number of type 1 diabetes codes 
diabetes_1_tbl <- cohort_final %>%
    left_join(results_tbl("all_type_1_diabetes") %>%
                select(person_id, bmi_date, diabetes_date), by = c("index_date" = "bmi_date", "person_id")) %>%
    filter(date_diff('day', diabetes_date, index_date) > 0,
            date_diff('day', diabetes_date, index_date) <= look_back_window*365.25) %>% # only include eczema prior to BMI index
    group_by(person_id, index_date) %>%
    summarise(n_type_1 = n_distinct(diabetes_date)) %>% ungroup()

# get metformin exposure
metformin_tbl <- cohort_final %>%
    left_join(results_tbl("all_metformin") %>%
                select(person_id, metformin_date), by = c("person_id")) %>%
    filter(date_diff('day', metformin_date, index_date) > 0,
            date_diff('day', metformin_date, index_date) <= look_back_window*365.25) %>% # only include eczema prior to BMI index
    group_by(person_id, index_date) %>%
    summarise(n_metformin = n_distinct(metformin_date)) %>% ungroup()

# now get baseline diabetes
diabetes_tbl <- cohort_final %>%
    distinct(person_id, index_date) %>%
    left_join(diabetes_1_tbl, by = c("person_id", "index_date")) %>%
    left_join(diabetes_2_tbl, by = c("person_id", "index_date")) %>%
    left_join(metformin_tbl, by = c("person_id", "index_date")) %>%
    mutate(diabetes_flag = case_when(n_type_2 > n_type_1 | (!is.na(n_type_2) & is.na(n_type_1)) ~ "Type 2 diabetes",
                                    n_type_2 < n_type_1 | (is.na(n_type_2) & !is.na(n_type_1)) ~ "Type 1 diabetes",
                                    n_type_2 == n_type_1 &  n_metformin> 0 ~ "Type 2 diabetes",
                                    n_type_2 == n_type_1 &  is.na(n_metformin) ~ "Type 1 diabetes",
                                    is.na(n_type_2) & is.na(n_type_1) ~ "No diabetes",
                                    TRUE ~ "No diabetes")) %>%
    select(person_id, index_date, diabetes_flag)

# get baseline asthma status
asthma_tbl <- cohort_final %>%
    left_join(results_tbl("all_asthma") %>%
                select(person_id, bmi_date, asthma_date), by = c("index_date" = "bmi_date", "person_id")) %>%
    filter(date_diff('day', asthma_date, index_date) > 0,
            date_diff('day', asthma_date, index_date) <= look_back_window*365.25) %>% # only include eczema prior to BMI index
    distinct(person_id, index_date)

# get death data
death_tbl <- cohort_final %>%
    select(person_id, index_date) %>%
    inner_join(results_tbl("all_death") %>%
                distinct(person_id, death_date), by = c("person_id")) %>%
    filter(date_diff('day', index_date, death_date) > 0,
            death_date <= as.Date("2025-12-31"))

# get date of last visit
last_visit_tbl <- cohort_final %>%
    select(person_id, index_date) %>%
    inner_join(results_tbl("last_visit") %>%
                select(person_id, last_visit_date, last_visit_type), by = "person_id") %>%
    mutate(last_visit_days = date_diff('day', index_date, last_visit_date)) 

cohort_final_2 <- cohort_final %>%
    # get demography
    left_join(results_tbl("bmi_outpatient_demo") %>% 
                distinct(person_id, ethnicity_concept_name, gender_concept_name, race_concept_name), by = "person_id") %>% 
    # get BMI cat
    left_join(results_tbl("bmi_outpatient_cat") %>% 
                select(person_id, bmi_z_measurement_id, bmi, bmi_z, bmi_category, visit_occurrence_id), by = c("person_id", "bmi_z_measurement_id")) %>% 
    # filter(is.na(bmi_category)) %>%
    # get insurance type
    left_join(results_tbl("bmi_outpatient_with_insurance") %>% 
                select(visit_occurrence_id, insurance_type), by = "visit_occurrence_id") %>% 
    # filter(is.na(insurance_type)) %>%
    # get ADI
    left_join(results_tbl("with_adi_2020") %>%
                select(person_id, bmi_date, adi_natrank, adi_quintiles), by = c("index_date" = "bmi_date", "person_id")) %>% 
    # get PMCA
    left_join(results_tbl("bmi_outpatient_index_general_pmca_info") %>%
                select(person_id, bmi_date, complex_chronic_flag, progressive_flag), by = c("index_date" = "bmi_date", "person_id")) %>% 
    # baseline eczemba
    left_join(eczema_tbl %>%
                mutate(eczema_flag = "Yes"), by = c("index_date", "person_id")) %>% 
    # baseline diabetes
    left_join(diabetes_tbl, by = c("index_date", "person_id")) %>% 
    # baseline asthma
    left_join(asthma_tbl %>%
                mutate(asthma_flag = "Yes"), by = c("index_date", "person_id")) %>% 
    # death 
    left_join(death_tbl %>%
                mutate(death_flag = "Yes"), by = c("index_date", "person_id")) %>% 
    # last visit
    left_join(last_visit_tbl, by = c("index_date", "person_id")) %>%
    mutate(across(c("complex_chronic_flag", "progressive_flag", "eczema_flag", "asthma_flag", "death_flag"), ~if_else(is.na(.x), "No", .x))) 
# cohort_final_2 %>% count() 
# cohort_final_2 %>% distinct_ct()   

# derive variables
cohort_final_3 <- cohort_final_2 %>%
                mutate(age_group_at_index = case_when(
                                    age_at_index < 6 ~ "2-5",
                                    age_at_index < 12 ~ "6-11",
                                    age_at_index <= 18 ~ "12-18")) %>%
                mutate(race_eth = case_when(ethnicity_concept_name == "Hispanic or Latino" ~ "Hispanic",
                                    ethnicity_concept_name == "Not Hispanic or Latino" & race_concept_name == "White" ~ "Non-Hispanic White",
                                    ethnicity_concept_name == "Not Hispanic or Latino" & race_concept_name == "Black or African American" ~ "Non-Hispanic Black/African American",
                                    ethnicity_concept_name == "Not Hispanic or Latino" & race_concept_name == "Asian" ~ "Non-Hispanic Asian",
                                    ethnicity_concept_name == "Not Hispanic or Latino" ~ "Non-Hispanic Other/Unknown",
                                    TRUE ~ "Other/Unknown")) %>%
                mutate(insurance_type = if_else(!(insurance_type %in% c("Private/Commercial", "Medicaid/sCHIP"))|is.na(insurance_type), "Other/Unknown", insurance_type)) %>% 
                mutate(index_period = paste0("Q", as.character(quarter(index_date)),"-",as.character(year(index_date)))) #%>% 
                # compute_new()
# cohort_final_3 %>% count() 
# cohort_final_3 %>% distinct_ct()   

# Now ACG scores and quintiles
cohort_final_4 <- cohort_final_3 %>%
    left_join(results_tbl("final_cohort_unscaled_concurrent_risk") %>%
                select(person_id, index_end_date, acg_code, 
                    unscaled_concurrent_risk, unscaled_concurrent_risk_percentile), by = c("person_id", "index_date" = "index_end_date")) %>%
    mutate(acg_quantile = case_when(
        acg_code == "5200" ~ "ACG Non-user",
        unscaled_concurrent_risk_percentile < 0.25 | is.na(unscaled_concurrent_risk_percentile) ~ "ACG DxPM Q1",
        unscaled_concurrent_risk_percentile < 0.5 ~ "ACG DxPM Q2",
        unscaled_concurrent_risk_percentile < 0.75 ~ "ACG DxPM Q3",
        unscaled_concurrent_risk_percentile <= 1.0 ~ "ACG DxPM Q4",
        TRUE ~ NA_character_)) %>% compute_new()

# cohort_final_4 %>% count() 
# cohort_final_4 %>% distinct_ct()  

############## outcomes #####################################
# This calculation looks for the first incident infections, excluding infections outside study period
infection_dx_first <- results_tbl("all_infection") %>% 
    # distinct(person_id, condition_start_date) %>%
    inner_join(cohort_final%>%
                select(person_id, index_date, site), by = "person_id") %>%
    mutate(incident_infection_days = date_diff('day', index_date, condition_start_date)) %>%
    mutate(year = year(as.Date(condition_start_date))) %>%
    filter(incident_infection_days >0) %>% 
    filter(year>=2016, year<=2025) %>%
    group_by(person_id) %>%
    slice_min(incident_infection_days, n =1, with_ties = TRUE) %>% ungroup() %>%
    select(person_id, 
            incident_infection_date = condition_start_date, 
            index_date, 
            incident_infection_days,
            incident_viral_type = viral_type,
            incident_bac_type = bac_type,
            incident_chronicity = chronicity,
            incident_type = type,
            incident_common_infectious_diseases = common_infectious_diseases)

# which one has more than 1 common_infection
infection_dx_multiple <- infection_dx_first %>%
    group_by(person_id, incident_infection_date) %>%
    summarise(n = n()) %>%
    ungroup() %>% filter(n>1) %>% select(-n) %>%
    inner_join(infection_dx_first, by = c("person_id", "incident_infection_date")) %>% 
    distinct(person_id, incident_infection_date, incident_infection_days, index_date, 
            incident_common_infectious_diseases, .keep_all = TRUE) %>% collect() %>%
    group_by(person_id, incident_infection_date, incident_infection_days, index_date) %>%
    summarise(incident_viral_type = paste(incident_viral_type, collapse = "|"),
            incident_bac_type = paste(incident_bac_type, collapse = "|"),
            incident_chronicity = paste(incident_chronicity, collapse = "|"),
            incident_type = paste(incident_type, collapse = "|"),
            incident_common_infectious_diseases = paste(incident_common_infectious_diseases, collapse = "|")) %>% ungroup()

# no need to rerun unless there is a change in the codeset            

infection_dx_multiple %>% 
    mutate(batch = row_number()%%300) %>%
    output_tbl("infection_dx_multiple", chunk.fields = c("batch"))

infection_dx_first <- infection_dx_first %>% 
    anti_join(results_tbl("infection_dx_multiple") %>% select(-batch), by = c("person_id")) %>% 
    union(results_tbl("infection_dx_multiple")%>% select(-batch))
infection_dx_first %>% count()
infection_dx_first %>% distinct_ct()

# infection_dx_first %>% output_tbl("temp_infection_dx_first")

# first infection after bmi index that is an ED or inpatient visit
# previous outpatient infections are ignored 
# infection_dx_ed_first <- results_tbl("ed_inpatient_infection") %>% 
#     # distinct(person_id, infection_date) %>%
#     inner_join(cohort_final %>%
#                 select(person_id, index_date, site), by = "person_id") %>%
#     mutate(incident_infection_days = date_diff('day', index_date, infection_date)) %>%
#     mutate(year = year(as.Date(infection_date))) %>%
#     filter(incident_infection_days > 0) %>% 
#     filter(year>=2016, year<=2025) %>%
#     filter(visit_type %in% c("ED", "Inpatient")) %>%
#     group_by(person_id) %>%
#     slice_min(incident_infection_days, n =1, with_ties = FALSE) %>% ungroup() %>%
#     select(person_id, 
#             incident_infection_date = infection_date, 
#             index_date, 
#             incident_infection_visit_type = visit_type, 
#             incident_infection_days)
    
# first infection that is a severe infection
infection_dx_severe_first <- results_tbl("severe_infection") %>% 
    inner_join(cohort_final %>%
                select(person_id, index_date, site), by = "person_id") %>%
    mutate(infection_days = date_diff('day', index_date, infection_date)) %>%
    mutate(year = year(as.Date(infection_date))) %>%
    filter(infection_days > 0) %>% 
    filter(year>=2016, year<=2025) %>%
    # filter(infection_visit_type %in% c("ED", "Inpatient")) %>%
    group_by(person_id) %>%
    slice_min(infection_days, n =1, with_ties = TRUE) %>% ungroup() %>%
    select(person_id, 
            sev_infection_date = infection_date, 
            index_date, 
            sev_infection_visit_type = infection_visit_type, 
            sev_infection_days = infection_days,
            severe_infection,
            sev_viral_type = viral_type,
            sev_bac_type = bac_type,
            sev_chronicity = chronicity,
            sev_type = type,
            sev_common_infectious_diseases = common_infectious_diseases) %>% compute_new()

# which one has more than 1 common_infection
infection_dx_sev_multiple <- infection_dx_severe_first %>%
    group_by(person_id, sev_infection_date) %>%
    summarise(n = n()) %>%
    ungroup() %>% filter(n>1) %>% select(-n) %>% 
    inner_join(infection_dx_severe_first, by = c("person_id", "sev_infection_date")) %>% collect() %>%
    group_by(person_id, sev_infection_date, sev_infection_days, index_date) %>%
    summarise(sev_viral_type = paste(sev_viral_type, collapse = "|"),
            sev_bac_type = paste(sev_bac_type, collapse = "|"),
            sev_chronicity = paste(sev_chronicity, collapse = "|"),
            sev_viral_type = paste(sev_viral_type, collapse = "|"),
            sev_common_infectious_diseases = paste(sev_common_infectious_diseases, collapse = "|")) %>% ungroup() %>%
    mutate(sev_infection_visit_type = "Inpatient", severe_infection = TRUE)

# no need to rerun unless there is a change in the codeset
infection_dx_sev_multiple %>% #distinct(sev_common_infectious_diseases)
    mutate(batch = row_number()%%100) %>%
    output_tbl("infection_dx_sev_multiple", chunk.fields = c("batch"))

infection_dx_severe_first <- infection_dx_severe_first %>% #distinct(sev_common_infectious_diseases)
    anti_join(results_tbl("infection_dx_sev_multiple"), by = c("person_id")) %>%
    union(results_tbl("infection_dx_sev_multiple")%>% select(-batch)) 
infection_dx_severe_first %>% count()
infection_dx_severe_first %>% distinct_ct()

cohort_final_5 <- cohort_final_4 %>% 
        left_join(infection_dx_first, by = c("person_id", "index_date")) %>% 
        left_join(infection_dx_severe_first, by = c("person_id", "index_date")) %>% 
        mutate(sev_infection_visit_type = if_else(is.na(sev_infection_visit_type), "No infection", sev_infection_visit_type)) %>%
        mutate(severe_infection = if_else(is.na(severe_infection) | !severe_infection, "No severe infection", "Severe infection")) %>%
        mutate(last_visit_date = if_else(death_date < last_visit_date & !is.na(death_date), death_date, last_visit_date)) %>%    
        mutate(last_visit_days = date_diff('day', index_date, last_visit_date)) %>%
        mutate(follow_up_yrs = as.numeric(last_visit_days/365.25)) 

cohort_final_5 %>% count() 
cohort_final_5 %>% distinct_ct() 

cohort_final_5 %>% 
    # group_by(bmi_category) %>%
    # summarise(n())
    output_tbl("analytics_dataset")


# Check if a patient had a TB or HIV diagnosis before their CED
# This calculation looks for the first incident infections, excluding infections outside study period
hiv_tb_tbl <- results_tbl("all_infection") %>% 
    # distinct(person_id, condition_start_date) %>%
    inner_join(cohort_final%>%
                select(person_id, index_date, site), by = "person_id") %>%
    mutate(incident_infection_days = date_diff('day', index_date, condition_start_date)) %>%
    # mutate(year = year(as.Date(condition_start_date))) %>%
    filter(incident_infection_days <0) %>% 
    filter(common_infectious_diseases %in% c("HIV", "Tuberculosis")) 
    
hiv_tb_tbl %>% distinct_ct()

# which one has severe infections and a TB or HIV diagnosis before their CED
hiv_tb_tbl %>%
    distinct(person_id) %>%
    inner_join(results_tbl("analytics_dataset"), by = "person_id") %>%
    filter(sev_common_infectious_diseases %in% c("HIV", "Tuberculosis")) %>% distinct_ct()

# check for patients with more than 1 kind of insurance
insurance_type_1 <- results_tbl("bmi_outpatient_cat") %>%
                        inner_join(cdm_tbl("visit_payer") %>%
                                select(visit_occurrence_id, insurance_type =  plan_class, visit_payer_type_concept_id), by = "visit_occurrence_id") %>%
                                select(person_id, bmi_z_measurement_id, bmi_date, site, visit_occurrence_id, insurance_type, visit_payer_type_concept_id) %>%
                                compute_new()

insurance_type_2 <- results_tbl("bmi_outpatient_cat") %>%
                        inner_join(cdm_tbl("visit_payer") %>%
                                select(visit_detail_id, insurance_type =  plan_class, visit_payer_type_concept_id), by = c("visit_occurrence_id" = "visit_detail_id")) %>%
                        select(person_id, bmi_z_measurement_id, bmi_date, site, visit_occurrence_id, insurance_type, visit_payer_type_concept_id) %>%
                        compute_new()

insurance_tbl <- insurance_type_1 %>%
    union(insurance_type_2) #%>%
    # # filter(is.na(insurance_type)) # everybody should have a valid insurance type since this is a required field 
    # distinct(person_id, visit_occurrence_id, .keep_all = TRUE) %>% # need to keep the bmi_z_measurement_id to link to bmi cat, select an arbitrary bmi for dates with more than 1 BMI
    # output_tbl("bmi_outpatient_with_insurance")

cohort_final_2 %>%
    inner_join(insurance_tbl, by = c("person_id", "bmi_z_measurement_id", "visit_occurrence_id")) %>% #distinct(visit_payer_type_concept_id)
    mutate(insurance_rank = case_when(visit_payer_type_concept_id == 31968 ~ 2, # primary insurance
                                visit_payer_type_concept_id == 31969 ~ 1, # secondary insurance
                                TRUE ~ 0)) %>%
    group_by(person_id, visit_occurrence_id) %>%
    slice_max(insurance_rank, n = 1, with_ties = FALSE) %>%
    ungroup() %>%
    group_by(visit_payer_type_concept_id) %>%
    summarise(n = n()) %>% ungroup() %>% collect() %>%
    mutate(pct = n/sum(n)*100 )
