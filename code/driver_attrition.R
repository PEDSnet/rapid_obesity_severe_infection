######################### ATRITTION ###################################################################################
start_date = as.Date("2016-01-01")
end_date = as.Date("2023-12-31")

attrition_tbl <- data.frame()
  
attrition_tbl <- rbind.data.frame(attrition_tbl, 
                        data.frame(step = 1, 
                                    cohort = 'Patients with at least 1 BMI measurement',
                                    results_tbl("all_bmi") %>% 
                                        group_by(site) %>%
                                        summarise(n_persons = n_distinct(person_id)) %>% collect()))

attrition_tbl_1 <- rbind.data.frame(attrition_tbl, 
                        data.frame(step = 2, 
                                    cohort = paste0('(1) with BMI measurement between ', start_date, ' and ', end_date),
                                    results_tbl("all_bmi") %>% 
                                        filter(bmi_date>=start_date, bmi_date<=end_date) %>%
                                        group_by(site) %>%
                                        summarise(n_persons = n_distinct(person_id)) %>% collect()))

attrition_tbl_2 <- rbind.data.frame(attrition_tbl_1, 
                        data.frame(step = 3, 
                                    cohort = "(2) with BMI from an outpatient visit",
                                    results_tbl("bmi_outpatient") %>% 
                                        group_by(site) %>%
                                        summarise(n_persons = n_distinct(person_id)) %>% collect()))

attrition_tbl_3 <- rbind.data.frame(attrition_tbl_2, 
                        data.frame(step = 4, 
                                    cohort = "(3) excludes underweight BMI category & implausible BMI values",
                                    results_tbl("bmi_outpatient_index") %>% 
                                        group_by(site) %>%
                                        summarise(n_persons = n_distinct(person_id)) %>% collect()))

attrition_tbl_4 <- rbind.data.frame(attrition_tbl_3, 
                        data.frame(step = 5, 
                                    cohort = "(4) with at least 1 visit within 365 days before BMI date",
                                    results_tbl("with_prior_visits") %>% 
                                        group_by(site) %>%
                                        summarise(n_persons = n_distinct(person_id)) %>% collect()))

attrition_tbl_5 <- rbind.data.frame(attrition_tbl_4, 
                        data.frame(step = 6, 
                                    cohort = "(5) excludes patients with HIV/cancer/solid organ transplant/hematopoietic transplant/primary immunodeficiencey prior to BMI date",
                                    results_tbl("cohort_with_prior_dx_excluded") %>% 
                                        group_by(site) %>%
                                        summarise(n_persons = n_distinct(person_id)) %>% collect()))

attrition_tbl_6 <- rbind.data.frame(attrition_tbl_5, 
                        data.frame(step = 7, 
                                    cohort = "(6) excludes patient without any visit following BMI date",
                                    results_tbl("cohort_with_followup_visit") %>% 
                                        group_by(site) %>%
                                        summarise(n_persons = n_distinct(person_id)) %>% collect()))

attrition_tbl_7 <- rbind.data.frame(attrition_tbl_6, 
                        data.frame(step = 7.1, 
                                    cohort = "(6) excludes patient without any visit within 24 months following BMI date",
                                    results_tbl("cohort_with_followup_visit_within_24_months") %>% 
                                        group_by(site) %>%
                                        summarise(n_persons = n_distinct(person_id)) %>% collect()))

attrition_tbl_8 <- rbind.data.frame(attrition_tbl_7, 
                        data.frame(step = 8, 
                                    cohort = "(7) exclude patients with a severe infectious infection within 36 months before BMI date",
                                    results_tbl("cohort_with_prior_severe_infection_excluded") %>% 
                                        group_by(site) %>%
                                        summarise(n_persons = n_distinct(person_id)) %>% collect()))

attrition_tbl_9 <- rbind.data.frame(attrition_tbl_8, 
                        data.frame(step = 8.1, 
                                    cohort = "(7.1) exclude patients with a severe infectious infection within 36 months before BMI date",
                                    results_tbl("cohort_with_prior_severe_infection_excluded_24months_fu") %>% 
                                        group_by(site) %>%
                                        summarise(n_persons = n_distinct(person_id)) %>% collect()))

attrition_tbl_10 <- rbind.data.frame(attrition_tbl_9, 
                        data.frame(step = 9, 
                                    cohort = "(8) excludes patients <2 or >=18 years old at the time of BMI index",
                                    results_tbl("final_cohort") %>% 
                                        group_by(site) %>%
                                        summarise(n_persons = n_distinct(person_id)) %>% collect()))

attrition_tbl_final <- rbind.data.frame(attrition_tbl_10, 
                        data.frame(step = 9.1, 
                                    cohort = "(8.1) excludes patients <2 or >=18 years old at the time of BMI index",
                                    results_tbl("final_cohort_24months_fu") %>% 
                                        group_by(site) %>%
                                        summarise(n_persons = n_distinct(person_id)) %>% collect()))

# attrition_tbl_final <- rbind.data.frame(attrition_tbl_8, 
#                         data.frame(step = 10, 
#                                     cohort = "(9) excludes patients without valid ADI",
#                                     results_tbl("analytics_dataset") %>% 
#                                         filter(adi_quintiles != "Not Available", !is.na(adi_quintiles)) %>%
#                                         group_by(site) %>%
#                                         summarise(n_persons = n_distinct(person_id)) %>% collect()))

attrition_tbl_final <- attrition_tbl_final %>%
    group_by(cohort) %>%
    mutate(total = sum(n_persons)) %>% ungroup() %>%
    pivot_wider(names_from = site, values_from = n_persons) 
    
attrition_tbl_final %>% #view()
    output_tbl("attrition_table_v62")
