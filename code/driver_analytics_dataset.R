#' Building the data analytics dataset for the study
start_date = as.Date("2016-01-01")
end_date = as.Date("2023-12-31")

# Start from patients with at least 1 valid outpatient BMI during the predefined study period
# and at least 1 outpatient visit from the year prior
cohort_tbl <- results_tbl("with_prior_visits") 

cohort_tbl %>% distinct_ct()
# make sure that BMI cat is valid
# cohort_tbl %>% filter(is.na(bmi_category))

#############################################################################################
# (1) exclude patients with any of the following conditions within 36 months before BMI
prior_dx_tbl <- results_tbl("all_asthma") %>% 
    select(person_id, bmi_date, prior_dx_date = asthma_date) %>%
    mutate(prior_dx_type = "asthma") %>%
    union(results_tbl("all_type_2_diabetes") %>% 
            select(person_id, bmi_date, prior_dx_date = diabetes_date) %>%
            mutate(prior_dx_type = "Type 2 diabetes")) %>%
    union(results_tbl("all_cancer") %>% 
            select(person_id, bmi_date, prior_dx_date = cancer_date) %>%
            mutate(prior_dx_type = "cancer")) %>%
    union(results_tbl("all_hiv") %>% 
            select(person_id, bmi_date, prior_dx_date = hiv_date) %>%
            mutate(prior_dx_type = "HIV")) %>%
    mutate(prior_dx_days = date_diff('day', prior_dx_date, bmi_date)) %>%
    filter(prior_dx_days > 0 & prior_dx_days <= 3*365.25) %>% # within 36 months before BMI
    distinct(person_id, bmi_date)

cohort_tbl_1 <- cohort_tbl %>%
    anti_join(prior_dx_tbl, by = c("person_id", "bmi_date"))
cohort_tbl_1 %>% distinct_ct()
cohort_tbl_1 %>% output_tbl("cohort_with_prior_dx_excluded")

#############################################################################################
# (2) only include patients with at least 1 visit following BMI index
cohort_tbl_2 <- cohort_tbl_1 %>%
    inner_join(results_tbl("last_visit") %>%
                select(person_id, last_visit_date), by = "person_id") %>%
    mutate(last_visit_days = date_diff('day', bmi_date, last_visit_date)) %>%
    filter(last_visit_days > 0) %>% # within 18 months following BMI
    distinct(person_id, bmi_date, site) %>%
    compute_new()

cohort_tbl_2 %>% distinct_ct()
cohort_tbl_2 %>% output_tbl("cohort_with_followup_visit")

#############################################################################################
# (3) exclude patients with a severe infections within 36 months before BMI index
prior_severe_dx <- cohort_tbl_2 %>%
                inner_join(results_tbl("severe_infection") %>%
                            select(person_id, bmi_date), by = c("person_id", "bmi_date")) %>%
                distinct(person_id, bmi_date)

cohort_tbl_3 <- cohort_tbl_2 %>%
    anti_join(prior_severe_dx, by = c("person_id", "bmi_date"))

cohort_tbl_3 %>% distinct_ct()
cohort_tbl_3 %>% output_tbl("cohort_with_prior_severe_infection_excluded")

#############################################################################################
# (4) patients between 2 and 18 years old at the time of BMI index
cohort_tbl_4 <- cohort_tbl_3 %>%
                        inner_join(cdm_tbl("person") %>%
                                    select(person_id, birth_date), by = "person_id") %>%
                        mutate(age_at_index = date_diff('year', birth_date, bmi_date)) %>%
                        filter(age_at_index >= 2, age_at_index <= 18) %>% compute_new()

cohort_tbl_4 %>% distinct_ct()

# take the earliest qualifying bmi
cohort_tbl_4 %>%
    group_by(person_id) %>%
    slice_min(bmi_date, n = 1, with_ties = FALSE) %>%
    rename(index_date = bmi_date) %>%
    output_tbl("final_cohort")



