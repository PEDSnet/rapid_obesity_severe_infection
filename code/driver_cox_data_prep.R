# this script reads the final analytics dataset and make a dataset with appropriate censoring for HR models
cohort_tbl <- results_tbl("analytics_dataset")
# cohort_tbl %>% colnames()
cohort_tbl %>% distinct_ct()
#' Outcome 1: any incident infections
#' censor outcomes at time of
#' a. first incident infection
#' b. death
#' c. date of last visit
#' d. end of study period

cohort_tbl_1 <- cohort_tbl %>%
    # filter out patients with missing dates, n = 1
    filter(!is.na(death_date) | !is.na(last_visit_date) | !is.na(incident_infection_date)) %>%
    # for patients with a visit after their death date, censor it to their death date
    mutate(last_visit_date = if_else(death_date < last_visit_date & !is.na(death_date), death_date, last_visit_date)) %>%    
    get_censored_days_and_outcomes(., date_var = "incident_infection_date") %>%
    rename(incident_infection_date_censored = date_censored, 
          incident_infection_days_censored = days_censored, 
          incident_infection_censored_event_type = censored_event_type,
          incident_infection_censored_flag = censored_flag)

cohort_tbl_1 %>% distinct_ct()
# double check
# cohort_tbl_1 %>% 
#     filter(censor_event_type == "last visit") %>%
#     # filter(last_visit_type %in% c("Outpatient", "Inpatient")) %>%
#     select(person_id, index_date, death_date, incident_infection_date, last_visit_date, last_visit_type)

#' Outcome 2: severe infection
#' censor outcomes at time of
#' a. first severe infection
#' b. death
#' c. date of last visit
#' d. end of study period
#' 
#' 
cohort_tbl_2 <- cohort_tbl_1 %>% 
    # filter out patients with missing dates, n = 1
    filter(!is.na(death_date) | !is.na(last_visit_date) | !is.na(sev_infection_date)) %>%
    get_censored_days_and_outcomes(., date_var = "sev_infection_date") %>%
    rename(sev_infection_date_censored = date_censored, 
          sev_infection_days_censored = days_censored, 
          sev_infection_censored_event_type = censored_event_type,
          sev_infection_censored_flag = censored_flag)
cohort_tbl_2 %>% distinct_ct()

# double check
# cohort_tbl_2 %>% 
#     filter(sev_infection_censored_event_type == "severe infection") %>%
#     # filter(last_visit_type %in% c("Outpatient", "Inpatient")) %>%
#     select(person_id, index_date, death_date, sev_infection_date, last_visit_date, last_visit_type)

# create the new date variable
cohort_tbl_3 <- cohort_tbl_2 %>% 
    mutate(sev_phary_tonsil_date = if_else(!sql("REGEXP_LIKE(sev_common_infectious_diseases, '(?i)Acute pharyngitis or tonsillitis')") | is.na(sev_common_infectious_diseases), 
                                        NA, sev_infection_date)) %>%
    mutate(sev_urinary_date = if_else(!sql("REGEXP_LIKE(sev_common_infectious_diseases, '(?i)Urinary tract infections')") | is.na(sev_common_infectious_diseases), 
                                         NA, sev_infection_date)) %>%
    mutate(sev_covid_date = if_else(!sql("REGEXP_LIKE(sev_common_infectious_diseases, '(?i)COVID')") | is.na(sev_common_infectious_diseases), 
                                         NA, sev_infection_date)) %>%
    mutate(sev_skin_date = if_else(!sql("REGEXP_LIKE(sev_common_infectious_diseases, '(?i)Skin and soft tissue')") | is.na(sev_common_infectious_diseases), 
                                         NA, sev_infection_date)) %>%
    mutate(sev_lower_res_date = if_else(!sql("REGEXP_LIKE(sev_common_infectious_diseases, '(?i)Lower respiratory')") | is.na(sev_common_infectious_diseases), 
                                         NA, sev_infection_date)) %>%
    mutate(sev_gastro_date = if_else(!sql("REGEXP_LIKE(sev_common_infectious_diseases, '(?i)Lower respiratory')") | is.na(sev_common_infectious_diseases), 
                                         NA, sev_infection_date)) %>%
    mutate(sev_pneumo_date = if_else(!sql("REGEXP_LIKE(sev_common_infectious_diseases, '(?i)Pneumonia')") | is.na(sev_common_infectious_diseases), 
                                         NA, sev_infection_date)) %>%
    mutate(sev_hiv_date = if_else(!sql("REGEXP_LIKE(sev_common_infectious_diseases, '(?i)HIV')") | is.na(sev_common_infectious_diseases), 
                                         NA, sev_infection_date)) %>%
    mutate(sev_tuberculosis_date = if_else(!sql("REGEXP_LIKE(sev_common_infectious_diseases, '(?i)tuberculosis')") | is.na(sev_common_infectious_diseases), 
                                         NA, sev_infection_date)) %>%
    mutate(sev_influenza_date = if_else(!sql("REGEXP_LIKE(sev_common_infectious_diseases, '(?i)influenza')") | is.na(sev_common_infectious_diseases), 
                                         NA, sev_infection_date)) %>%
    mutate(sev_bac_sepsis_date = if_else(!sql("REGEXP_LIKE(sev_bac_type, '(?i)Bacterial infections with sepsis')") | is.na(sev_bac_type), 
                                         NA, sev_infection_date)) %>%
    mutate(sev_viral_date = if_else(!sql("REGEXP_LIKE(sev_type, '(?i)Viral Infections')") | is.na(sev_type), 
                                         NA, sev_infection_date)) %>%
    # other infections not accounted for
    mutate(sev_other_infections_date = if_else(is.na(sev_phary_tonsil_date) & 
                              is.na(sev_urinary_date) &
                              is.na(sev_covid_date) &
                              is.na(sev_phary_tonsil_date) &
                              is.na(sev_skin_date) &
                              is.na(sev_lower_res_date) &
                              is.na(sev_gastro_date) &
                              is.na(sev_hiv_date) &
                              is.na(sev_pneumo_date) &
                              is.na(sev_tuberculosis_date) &
                              is.na(sev_influenza_date) &
                              is.na(sev_bac_sepsis_date) &
                              is.na(sev_viral_date) &
                              !is.na(sev_infection_date), sev_infection_date, NA))
# double check
# cohort_tbl_3 %>% 
#     filter(sev_infection_censored_event_type == "severe infection") %>%
#     view()

#' Outcome 3: severe infection for common infections
#' censor outcomes at time of
#' a. first severe infection
#' b. death
#' c. date of last visit
#' d. end of study period
#' 
#' 
cohort_tbl_4 <- cohort_tbl_3 %>% 
    get_censored_days_and_outcomes(., date_var = "sev_phary_tonsil_date") %>%
    rename(sev_phary_tonsil_date_censored = date_censored, 
          sev_phary_tonsil_days_censored = days_censored, 
          sev_phary_tonsil_censored_event_type = censored_event_type,
          sev_phary_tonsil_censored_flag = censored_flag) %>%
    get_censored_days_and_outcomes(., date_var = "sev_urinary_date") %>%
    rename(sev_urinary_date_censored = date_censored, 
          sev_urinary_days_censored = days_censored, 
          sev_urinary_censored_event_type = censored_event_type,
          sev_urinary_censored_flag = censored_flag) %>%
    get_censored_days_and_outcomes(., date_var = "sev_covid_date") %>%
    rename(sev_covid_date_censored = date_censored, 
          sev_covid_days_censored = days_censored, 
          sev_covid_censored_event_type = censored_event_type,
          sev_covid_censored_flag = censored_flag) %>%
    get_censored_days_and_outcomes(., date_var = "sev_skin_date") %>%
    rename(sev_skin_date_censored = date_censored, 
          sev_skin_days_censored = days_censored, 
          sev_skin_censored_event_type = censored_event_type,
          sev_skin_censored_flag = censored_flag) 

cohort_tbl_5 <- cohort_tbl_4 %>% 
    get_censored_days_and_outcomes(., date_var = "sev_lower_res_date") %>%
    rename(sev_lower_res_date_censored = date_censored, 
          sev_lower_res_days_censored = days_censored, 
          sev_lower_res_censored_event_type = censored_event_type,
          sev_lower_res_censored_flag = censored_flag) %>%
    get_censored_days_and_outcomes(., date_var = "sev_gastro_date") %>%
    rename(sev_gastro_date_censored = date_censored, 
          sev_gastro_days_censored = days_censored, 
          sev_gastro_censored_event_type = censored_event_type,
          sev_gastro_censored_flag = censored_flag) %>%
    get_censored_days_and_outcomes(., date_var = "sev_pneumo_date") %>%
    rename(sev_pneumo_date_censored = date_censored, 
          sev_pneumo_days_censored = days_censored, 
          sev_pneumo_censored_event_type = censored_event_type,
          sev_pneumo_censored_flag = censored_flag) %>%
    get_censored_days_and_outcomes(., date_var = "sev_hiv_date") %>%
    rename(sev_hiv_date_censored = date_censored, 
          sev_hiv_days_censored = days_censored, 
          sev_hiv_censored_event_type = censored_event_type,
          sev_hiv_censored_flag = censored_flag) 

cohort_tbl_6 <- cohort_tbl_5 %>% 
    get_censored_days_and_outcomes(., date_var = "sev_tuberculosis_date") %>%
    rename(sev_tuberculosis_date_censored = date_censored, 
          sev_tuberculosis_days_censored = days_censored, 
          sev_tuberculosis_censored_event_type = censored_event_type,
          sev_tuberculosis_censored_flag = censored_flag) %>%
    get_censored_days_and_outcomes(., date_var = "sev_influenza_date") %>%
    rename(sev_influenza_date_censored = date_censored, 
          sev_influenza_days_censored = days_censored, 
          sev_influenza_censored_event_type = censored_event_type,
          sev_influenza_censored_flag = censored_flag) %>%
    get_censored_days_and_outcomes(., date_var = "sev_bac_sepsis_date") %>%
    rename(sev_bac_sepsis_date_censored = date_censored, 
          sev_bac_sepsis_days_censored = days_censored, 
          sev_bac_sepsis_censored_event_type = censored_event_type,
          sev_bac_sepsis_censored_flag = censored_flag) %>%
    get_censored_days_and_outcomes(., date_var = "sev_viral_date") %>%
    rename(sev_viral_date_censored = date_censored, 
          sev_viral_days_censored = days_censored, 
          sev_viral_censored_event_type = censored_event_type,
          sev_viral_censored_flag = censored_flag) %>%
    get_censored_days_and_outcomes(., date_var = "sev_other_infections_date") %>%
    rename(sev_other_infections_date_censored = date_censored, 
          sev_other_infections_days_censored = days_censored, 
          sev_other_infections_censored_event_type = censored_event_type,
          sev_other_infections_censored_flag = censored_flag) 


cohort_tbl_6 %>% #colnames()#distinct(incident_infection_censor)
    output_tbl("survival_dataset")




