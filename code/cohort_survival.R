# cox proportional hazard fits
cox_ph_fit <- function(cox_fit_data,
                        covariates = c("age_at_index", "gender_concept_name", "bmi_category"),
                        outcome_var = "incident_infection_censored_flag", 
                        time_var = "incident_infection_days_censored", 
                        extra_var = "None",
                        by_infection = FALSE,
                        index_ref = "Q1-2016"){

    message("Reset ref levels")                       
    cox_fit_data <- cox_fit_data %>% 
        set_ref_levels(., 
                    by_infection = by_infection,
                    index_ref = index_ref)     

    cox_formula <- as.formula(paste("Surv(", time_var, "/365.25, ", outcome_var, ") ~" , 
                                paste(covariates, collapse = "+")))

    message("Perform cox proportional model fit")                    
    cox_models <- coxph(cox_formula, 
                        data = cox_fit_data)

    # Extract data 
    cox_sum <- summary(cox_models)
    cox_results_df <- cbind.data.frame(cox_sum$conf.int, 
                                    cox_sum$coefficients) %>%
                    select(HR = "exp(coef)",
                            lower =  "lower .95", 
                            upper = "upper .95", 
                            p_val_num = "Pr(>|z|)") %>%
                            mutate(p_val = case_when(p_val_num <= 0.0001~ paste0(round(p_val_num, 5), "***"), 
                                                    p_val_num <= 0.001~ paste0(round(p_val_num, 5), "**"), 
                                                    p_val_num <= 0.01~ paste0(round(p_val_num, 5), "*"), 
                                                    p_val_num <= 0.05~ paste0(round(p_val_num, 5), "*"), 
                                                    TRUE ~ as.character(round(p_val_num, 5)))) %>%
                            mutate(HR = (round(HR, 4))) %>%
                            mutate(covariate = rownames(.), .before = "HR") 

    # Remove the row names
    rownames(cox_results_df) <- NULL

    # get summary data for plotting
    data_sum <- cox_fit_data %>%
                    group_by(bmi_category) %>%
                    summarise(n_cases = sum(.data[[outcome_var]], na.rm = TRUE), 
                                n = n()) %>% ungroup() %>%
                    mutate(bmi_category = if_else(bmi_category == "Healthy weight", "Healthy weight (ref)", bmi_category))

    # add a ref level for Healthy weight group
    # add model header
    data.frame(covariate = extra_var, 
                                HR = NA, 
                                p_val_num = NA, 
                                p_val = "", 
                                lower = NA,
                                upper = NA,
                                type = "header") %>%
    rbind.data.frame(cox_results_df %>%
                        mutate(type = "results")) %>%
    rbind.data.frame(data.frame(covariate = "Healthy weight (ref)", 
                                HR = 1, 
                                p_val_num = NA, 
                                p_val = "", 
                                lower = 1,
                                upper = 1,
                                type = "results")) %>%
    mutate(covariate = case_when(covariate == "bmi_categoryObesity" ~ "Obesity",
                                covariate == "bmi_categoryObesity class 1" ~ "Obesity class 1",
                                covariate == "bmi_categoryObesity class 2" ~ "Obesity class 2",
                                covariate == "bmi_categoryObesity class 3" ~ "Obesity class 3",
                                covariate == "bmi_categoryOverweight" ~ "Overweight",
                                TRUE ~ covariate)) %>%
    # add summary data
    left_join(data_sum, by = c("covariate" = "bmi_category")) %>%
    # add formatting
    mutate(hr_ci = case_when(covariate == "Healthy weight (ref)" ~ "1.00 (ref)", 
                            !is.na(HR) ~ paste0(sprintf("%.2f", HR), " (", sprintf("%.2f", lower), "-", sprintf("%.2f", upper), ")"), 
                            is.na(HR) ~ "")) %>%
    mutate(n_n_cases = if_else(!is.na(HR), 
                                paste0(n, " (", n_cases, ")"), 
                                "")) %>%
    return()
}

set_ref_levels <- function(tbl,
                            by_infection = FALSE,
                            index_ref = "Q1-2016"){
    tbl <- tbl %>%
        # mutate(bmi_category = if_else(grepl("Obesity", bmi_category, ignore.case = TRUE), "Obesity", bmi_category)) %>%
        mutate(gender_concept_name = relevel(as.factor(gender_concept_name), ref = "FEMALE")) %>%
        mutate(bmi_category = relevel(as.factor(bmi_category), ref = "Healthy weight")) %>%
        mutate(site = relevel(as.factor(site), ref = "chop")) %>%
        mutate(race_eth = relevel(as.factor(race_eth), ref = "Non-Hispanic White")) %>%
        mutate(asthma_flag = relevel(as.factor(asthma_flag), ref = "No")) %>%
        mutate(diabetes_flag = relevel(as.factor(diabetes_flag), ref = "No diabetes")) %>%
        mutate(eczema_flag = relevel(as.factor(eczema_flag), ref = "No")) %>%
        mutate(adi_quintiles = relevel(as.factor(adi_quintiles), ref = "ADI Q1")) %>%
        mutate(acg_quantile = relevel(as.factor(acg_quantile), ref = "ACG DxPM Q1")) %>%
        mutate(insurance_type = relevel(as.factor(insurance_type), ref = "Medicaid/sCHIP")) %>%
        mutate(index_period = relevel(as.factor(index_period), ref = index_ref))
        

    if(by_infection){
        tbl <- tbl %>%
            mutate(sev_phary_tonsil_censored_flag = as.integer(sev_phary_tonsil_censored_flag)) %>%
            mutate(sev_urinary_censored_flag = as.integer(sev_urinary_censored_flag)) %>%
            mutate(sev_covid_censored_flag = as.integer(sev_covid_censored_flag)) %>%
            mutate(sev_skin_censored_flag = as.integer(sev_skin_censored_flag)) %>%
            mutate(sev_lower_res_censored_flag = as.integer(sev_lower_res_censored_flag)) %>%
            mutate(sev_gastro_censored_flag = as.integer(sev_gastro_censored_flag)) %>%
            mutate(sev_pneumo_censored_flag = as.integer(sev_pneumo_censored_flag)) %>%
            mutate(sev_hiv_censored_flag = as.integer(sev_hiv_censored_flag)) %>%
            mutate(sev_bac_sepsis_censored_flag = as.integer(sev_bac_sepsis_censored_flag)) %>%
            mutate(sev_tuberculosis_censored_flag = as.integer(sev_tuberculosis_censored_flag)) %>%
            mutate(sev_influenza_censored_flag = as.integer(sev_influenza_censored_flag)) %>%
            mutate(sev_viral_censored_flag = as.integer(sev_viral_censored_flag)) %>%
            mutate(sev_other_infections_censored_flag = as.integer(sev_other_infections_censored_flag)) 
    } else{
        tbl <- tbl %>%
            mutate(incident_infection_censored_flag = as.integer(incident_infection_censored_flag)) %>%
            mutate(sev_infection_censored_flag = as.integer(sev_infection_censored_flag))
    }
        
    return(tbl)
}

rename_covariates <- function(tbl){
  tbl %>%
    mutate(covariate = recode(covariate,  "gender_concept_name" = "MALE",
                                          "gender_concept_nameMALE" = "MALE",
                                          "bmi_categoryObesity" = "Obesity",
                                          "bmi_categoryOverweight" = "Overweight",
                                          "bmi_categoryObesity class 1" = "Obesity class 1",
                                          "bmi_categoryObesity class 2" = "Obesity class 2",
                                          "bmi_categoryObesity class 3" = "Obesity class 3",
                                          "race_ethNon-Hispanic Asian" = "Non-Hispanic Asian", 
                                          "race_ethNon-Hispanic Black/African American" = "Non-Hispanic Black/African American", 
                                          "race_eth" = "Race/Ethnicity", 
                                          "asthma_flag" = "Asthma",
                                          "diabetes_flag" = "Diabetes", 
                                          "eczema_flag" = "Eczema", 
                                          "site" = "Site", 
                                          "adi_quintiles" = "ADI Quintiles",
                                          "acg_quantile" = "ACG DxPM Quantiles", 
                                          "insurance_type" = "Insurance", 
                                          "index_period" = "Index Period",
                                          "sev_phary_tonsil" = "Acute pharyngitis or tonsillitis",
                                          "sev_urinary" = "Urinary tract infections", 
                                          "sev_covid" = "COVID-19", 
                                          "sev_skin" = "Skin and soft tissue infections", 
                                          "sev_lower_res" = "Lower respiratory tract infections", 
                                          "sev_gastro" = "Gastrointestinal infections", 
                                          "sev_pneumo" = "Pneumonia (excluding pneumonia from influenza)", 
                                          "sev_influenza" = "Influenza",
                                          "sev_tuberculosis" = "Tuberculosis",
                                          "sev_bac_sepsis" = "Bacterial infection with sepsis",
                                          "sev_viral" = "Viral Infections",
                                          "sev_other_infections" = "Other Infections",
                                          "sev_hiv" = "HIV")) %>%
    # note that the last level will show up first in the plot
    mutate(covar_levels = case_when(covariate == "None" ~ 1,
                                    covariate == "Healthy weight (ref)" & extra_var == "None" ~ 2,
                                    covariate == "Overweight" & extra_var == "None" ~ 3,
                                    covariate == "Obesity" & extra_var == "None" ~ 4,
                                    covariate == "Obesity class 1" & extra_var == "None" ~ 5,
                                    covariate == "Obesity class 2" & extra_var == "None" ~ 6,
                                    covariate == "Obesity class 3" & extra_var == "None" ~ 7,

                                    covariate == "Race/Ethnicity" ~ 8,
                                    covariate == "Healthy weight (ref)" & extra_var == "race_eth" ~ 9,
                                    covariate == "Overweight" & extra_var == "race_eth" ~ 10,
                                    covariate == "Obesity" & extra_var == "race_eth" ~ 11,
                                    covariate == "Obesity class 1" & extra_var == "race_eth" ~ 12,
                                    covariate == "Obesity class 2" & extra_var == "race_eth" ~ 13,
                                    covariate == "Obesity class 3" & extra_var == "race_eth" ~ 14,


                                    covariate == "Insurance" ~ 15,
                                    covariate == "Obesity" & extra_var == "insurance_type" ~ 18,
                                    covariate == "Overweight" & extra_var == "insurance_type" ~ 17,
                                    covariate == "Healthy weight (ref)" & extra_var == "insurance_type" ~ 16,
                                    covariate == "Obesity class 1" & extra_var == "insurance_type" ~ 19,
                                    covariate == "Obesity class 2" & extra_var == "insurance_type" ~ 20,
                                    covariate == "Obesity class 3" & extra_var == "insurance_type" ~ 21,

                                    covariate == "ADI Quintiles" ~ 22,
                                    covariate == "Obesity" & extra_var == "adi_quintiles" ~ 25,
                                    covariate == "Overweight" & extra_var == "adi_quintiles" ~ 24,
                                    covariate == "Healthy weight (ref)" & extra_var == "adi_quintiles" ~ 23,
                                    covariate == "Obesity class 1" & extra_var == "adi_quintiles" ~ 26,
                                    covariate == "Obesity class 2" & extra_var == "adi_quintiles" ~ 27,
                                    covariate == "Obesity class 3" & extra_var == "adi_quintiles" ~ 28,

                                    covariate == "ACG DxPM Quantiles" ~ 29,
                                    covariate == "Obesity" & extra_var == "acg_quantile" ~ 32,
                                    covariate == "Overweight" & extra_var == "acg_quantile" ~ 31,
                                    covariate == "Healthy weight (ref)" & extra_var == "acg_quantile" ~ 30,
                                    covariate == "Obesity class 1" & extra_var == "acg_quantile" ~ 33,
                                    covariate == "Obesity class 2" & extra_var == "acg_quantile" ~ 34,
                                    covariate == "Obesity class 3" & extra_var == "acg_quantile" ~ 35,


                                    covariate == "Asthma" ~ 36,
                                    covariate == "Obesity" & extra_var == "asthma_flag" ~ 39,
                                    covariate == "Overweight" & extra_var == "asthma_flag" ~ 38,
                                    covariate == "Healthy weight (ref)" & extra_var == "asthma_flag" ~ 37,
                                    covariate == "Obesity class 1" & extra_var == "asthma_flag" ~ 40,
                                    covariate == "Obesity class 2" & extra_var == "asthma_flag" ~ 41,
                                    covariate == "Obesity class 3" & extra_var == "asthma_flag" ~ 42,

                                    covariate == "Diabetes" ~ 43,
                                    covariate == "Obesity" & extra_var == "diabetes_flag" ~ 46,
                                    covariate == "Overweight" & extra_var == "diabetes_flag" ~ 45,
                                    covariate == "Healthy weight (ref)" & extra_var == "diabetes_flag" ~ 44,
                                    covariate == "Obesity class 1" & extra_var == "diabetes_flag" ~ 47,
                                    covariate == "Obesity class 2" & extra_var == "diabetes_flag" ~ 48,
                                    covariate == "Obesity class 3" & extra_var == "diabetes_flag" ~ 49,

                                    covariate == "Eczema" ~ 50,
                                    covariate == "Obesity" & extra_var == "eczema_flag" ~ 53,
                                    covariate == "Overweight" & extra_var == "eczema_flag" ~ 52,
                                    covariate == "Healthy weight (ref)" & extra_var == "eczema_flag" ~ 51,
                                    covariate == "Obesity class 1" & extra_var == "eczema_flag" ~ 54,
                                    covariate == "Obesity class 2" & extra_var == "eczema_flag" ~ 55,
                                    covariate == "Obesity class 3" & extra_var == "eczema_flag" ~ 56,

                                    covariate == "Site" ~ 57,
                                    covariate == "Obesity" & extra_var == "site" ~ 60,
                                    covariate == "Overweight" & extra_var == "site" ~ 59,
                                    covariate == "Healthy weight (ref)" & extra_var == "site" ~ 58,
                                    covariate == "Obesity class 1" & extra_var == "site" ~ 61,
                                    covariate == "Obesity class 2" & extra_var == "site" ~ 62,
                                    covariate == "Obesity class 3" & extra_var == "site" ~ 63,

                                    covariate == "Index Period" ~ 64,
                                    covariate == "Obesity" & extra_var == "index_period" ~ 67,
                                    covariate == "Overweight" & extra_var == "index_period" ~ 66,
                                    covariate == "Healthy weight (ref)" & extra_var == "index_period" ~ 65, 
                                    covariate == "Obesity class 1" & extra_var == "index_period" ~ 68,
                                    covariate == "Obesity class 2" & extra_var == "index_period" ~ 69,
                                    covariate == "Obesity class 3" & extra_var == "index_period" ~ 70,
                                    
                                    covariate == "All Above" ~ 71,
                                    covariate == "Obesity" & extra_var == "All" ~ 74,
                                    covariate == "Overweight" & extra_var == "All" ~ 73,
                                    covariate == "Healthy weight (ref)" & extra_var == "All" ~ 72,
                                    covariate == "Obesity class 1" & extra_var == "All" ~ 75,
                                    covariate == "Obesity class 2" & extra_var == "All" ~ 76,
                                    covariate == "Obesity class 3" & extra_var == "All" ~ 77,
                                    
                                    covariate == "All excl. insurance and ADI" ~ 78,
                                    covariate == "Obesity" & extra_var == "All excl. insurance and ADI" ~ 81,
                                    covariate == "Overweight" & extra_var == "All excl. insurance and ADI" ~ 80,
                                    covariate == "Healthy weight (ref)" & extra_var == "All excl. insurance and ADI" ~ 79,
                                    covariate == "Obesity class 1" & extra_var == "All excl. insurance and ADI" ~ 82,
                                    covariate == "Obesity class 2" & extra_var == "All excl. insurance and ADI" ~ 83,
                                    covariate == "Obesity class 3" & extra_var == "All excl. insurance and ADI" ~ 84,

                                    covariate == "All excl. insurance" ~ 85,
                                    covariate == "Obesity" & extra_var == "All excl. insurance" ~ 88,
                                    covariate == "Overweight" & extra_var == "All excl. insurance" ~ 87,
                                    covariate == "Healthy weight (ref)" & extra_var == "All excl. insurance" ~ 86,
                                    covariate == "Obesity class 1" & extra_var == "All excl. insurance" ~ 89,
                                    covariate == "Obesity class 2" & extra_var == "All excl. insurance" ~ 90,
                                    covariate == "Obesity class 3" & extra_var == "All excl. insurance" ~ 91,

                                    covariate == "All excl. ADI" ~ 92,
                                    covariate == "Obesity" & extra_var == "All excl. ADI" ~ 95,
                                    covariate == "Overweight" & extra_var == "All excl. ADI" ~ 94,
                                    covariate == "Healthy weight (ref)" & extra_var == "All excl. ADI" ~ 93,
                                    covariate == "Obesity class 1" & extra_var == "All excl. ADI" ~ 96,
                                    covariate == "Obesity class 2" & extra_var == "All excl. ADI"~ 97,
                                    covariate == "Obesity class 3" & extra_var == "All excl. ADI" ~ 98,

                                    covariate == "Not-adjusted" ~ 99,
                                    covariate == "Obesity" & extra_var == "Not-adjusted" ~ 102,
                                    covariate == "Overweight" & extra_var == "Not-adjusted" ~ 101,
                                    covariate == "Healthy weight (ref)" & extra_var =="Not-adjusted" ~ 100,
                                    covariate == "Obesity class 1" & extra_var == "Not-adjusted" ~ 103,
                                    covariate == "Obesity class 2" & extra_var == "Not-adjusted" ~ 104,
                                    covariate == "Obesity class 3" & extra_var == "Not-adjusted" ~ 105,
                                    
                                    covariate == "Skin and soft tissue infections" ~ 1,
                                    covariate == "Obesity" & extra_var == "sev_skin" ~ 4,
                                    covariate == "Overweight" & extra_var == "sev_skin" ~ 3,
                                    covariate == "Healthy weight (ref)" & extra_var == "sev_skin" ~ 2,
                                    covariate == "Obesity class 1" & extra_var == "sev_skin" ~ 5,
                                    covariate == "Obesity class 2" & extra_var == "sev_skin" ~ 6,
                                    covariate == "Obesity class 3" & extra_var == "sev_skin" ~ 7,

                                    covariate == "COVID-19" ~ 8,
                                    covariate == "Healthy weight (ref)" & extra_var == "sev_covid" ~ 9,
                                    covariate == "Overweight" & extra_var == "sev_covid" ~ 10,
                                    covariate == "Obesity" & extra_var == "sev_covid" ~ 11,
                                    covariate == "Obesity class 1" & extra_var == "sev_covid" ~ 12,
                                    covariate == "Obesity class 2" & extra_var == "sev_covid" ~ 13,
                                    covariate == "Obesity class 3" & extra_var == "sev_covid" ~ 14,

                                    covariate == "Urinary tract infections" ~ 15,
                                    covariate == "Obesity" & extra_var == "sev_urinary" ~ 18,
                                    covariate == "Overweight" & extra_var == "sev_urinary" ~ 17,
                                    covariate == "Healthy weight (ref)" & extra_var == "sev_urinary" ~ 16,
                                    covariate == "Obesity class 1" & extra_var == "sev_urinary" ~ 19,
                                    covariate == "Obesity class 2" & extra_var == "sev_urinary" ~ 20,
                                    covariate == "Obesity class 3" & extra_var == "sev_urinary" ~ 21,

                                    covariate == "Lower respiratory tract infections" ~ 22,
                                    covariate == "Obesity" & extra_var == "sev_lower_res" ~ 25,
                                    covariate == "Overweight" & extra_var == "sev_lower_res" ~ 24,
                                    covariate == "Healthy weight (ref)" & extra_var == "sev_lower_res" ~ 23,
                                    covariate == "Obesity class 1" & extra_var == "sev_lower_res" ~ 26,
                                    covariate == "Obesity class 2" & extra_var == "sev_lower_res" ~ 27,
                                    covariate == "Obesity class 3" & extra_var == "sev_lower_res" ~ 28,

                                    covariate == "Influenza" ~ 29,
                                    covariate == "Obesity" & extra_var == "sev_influenza" ~ 32,
                                    covariate == "Overweight" & extra_var == "sev_influenza" ~ 31,
                                    covariate == "Healthy weight (ref)" & extra_var == "sev_influenza" ~ 30,
                                    covariate == "Obesity class 1" & extra_var == "sev_influenza" ~ 33,
                                    covariate == "Obesity class 2" & extra_var == "sev_influenza" ~ 34,
                                    covariate == "Obesity class 3" & extra_var == "sev_influenza" ~ 35,

                                    covariate == "Pneumonia (excluding pneumonia from influenza)" ~ 36,
                                    covariate == "Obesity" & extra_var == "sev_pneumo" ~ 39,
                                    covariate == "Overweight" & extra_var == "sev_pneumo" ~ 38,
                                    covariate == "Healthy weight (ref)" & extra_var == "sev_pneumo" ~ 37,
                                    covariate == "Obesity class 1" & extra_var == "sev_pneumo" ~ 40,
                                    covariate == "Obesity class 2" & extra_var == "sev_pneumo" ~ 41,
                                    covariate == "Obesity class 3" & extra_var == "sev_pneumo" ~ 42,

                                    covariate == "Acute pharyngitis or tonsillitis" ~ 43,
                                    covariate == "Obesity" & extra_var == "sev_phary_tonsil" ~ 46,
                                    covariate == "Overweight" & extra_var == "sev_phary_tonsil" ~ 45,
                                    covariate == "Healthy weight (ref)" & extra_var == "sev_phary_tonsil" ~ 44,
                                    covariate == "Obesity class 1" & extra_var == "sev_phary_tonsil" ~ 47,
                                    covariate == "Obesity class 2" & extra_var == "sev_phary_tonsil" ~ 48,
                                    covariate == "Obesity class 3" & extra_var == "sev_phary_tonsil" ~ 49,

                                    covariate == "HIV" ~ 50,
                                    covariate == "Obesity" & extra_var == "sev_hiv" ~ 53,
                                    covariate == "Overweight" & extra_var == "sev_hiv" ~ 52,
                                    covariate == "Healthy weight (ref)" & extra_var == "sev_hiv" ~ 51,
                                    covariate == "Obesity class 1" & extra_var == "sev_hiv" ~ 54,
                                    covariate == "Obesity class 2" & extra_var == "sev_hiv" ~ 55,
                                    covariate == "Obesity class 3" & extra_var == "sev_hiv" ~ 56,

                                    covariate == "Tuberculosis" ~ 57,
                                    covariate == "Obesity" & extra_var == "sev_tuberculosis" ~ 60,
                                    covariate == "Overweight" & extra_var == "sev_tuberculosis" ~ 59,
                                    covariate == "Healthy weight (ref)" & extra_var == "sev_tuberculosis" ~ 58,
                                    covariate == "Obesity class 1" & extra_var == "sev_tuberculosis" ~ 61,
                                    covariate == "Obesity class 2" & extra_var == "sev_tuberculosis" ~ 62,
                                    covariate == "Obesity class 3" & extra_var == "sev_tuberculosis" ~ 63,

                                    covariate == "Gastrointestinal infections" ~ 64,
                                    covariate == "Obesity" & extra_var == "sev_gastro" ~ 67,
                                    covariate == "Overweight" & extra_var == "sev_gastro" ~ 66,
                                    covariate == "Healthy weight (ref)" & extra_var == "sev_gastro" ~ 65,
                                    covariate == "Obesity class 1" & extra_var == "sev_gastro" ~ 68,
                                    covariate == "Obesity class 2" & extra_var == "sev_gastro" ~ 69,
                                    covariate == "Obesity class 3" & extra_var == "sev_gastro" ~ 70,

                                    covariate == "Bacterial infection with sepsis" ~ 71,
                                    covariate == "Obesity" & extra_var == "sev_bac_sepsis" ~ 74,
                                    covariate == "Overweight" & extra_var == "sev_bac_sepsis" ~ 73,
                                    covariate == "Healthy weight (ref)" & extra_var == "sev_bac_sepsis" ~ 72,
                                    covariate == "Obesity class 1" & extra_var == "sev_bac_sepsis" ~ 75,
                                    covariate == "Obesity class 2" & extra_var == "sev_bac_sepsis" ~ 76,
                                    covariate == "Obesity class 3" & extra_var == "sev_bac_sepsis" ~ 77,

                                    covariate == "Viral Infections" ~ 78,
                                    covariate == "Obesity" & extra_var == "sev_viral" ~ 81,
                                    covariate == "Overweight" & extra_var == "sev_viral" ~ 80,
                                    covariate == "Healthy weight (ref)" & extra_var == "sev_viral" ~ 79,
                                    covariate == "Obesity class 1" & extra_var == "sev_viral" ~ 82,
                                    covariate == "Obesity class 2" & extra_var == "sev_viral" ~ 83,
                                    covariate == "Obesity class 3" & extra_var == "sev_viral" ~ 84,
                                    
                                    covariate == "Other Infections" ~ 85,
                                    covariate == "Obesity" & extra_var == "sev_other_infections" ~ 88,
                                    covariate == "Overweight" & extra_var == "sev_other_infections" ~ 87,
                                    covariate == "Healthy weight (ref)" & extra_var == "sev_other_infections" ~ 86,
                                    covariate == "Obesity class 1" & extra_var == "sev_other_infections" ~ 89,
                                    covariate == "Obesity class 2" & extra_var == "sev_other_infections" ~ 90,
                                    covariate == "Obesity class 3" & extra_var == "sev_other_infections" ~ 91)) %>%
    return()
}

# create censored outcome:
get_censored_days_and_outcomes <- function(cohort_tbl, 
                                            date_var = "incident_infection_date"){
    cohort_tbl %>% 
        mutate(date_censored = sql(paste0("
            LEAST(
                COALESCE(death_date, DATE '9999-12-31'),
                COALESCE(", date_var, ", DATE '9999-12-31'),
                COALESCE(last_visit_date, DATE '9999-12-31'),
                DATE '2025-12-31')"))) %>%
        mutate(days_censored = date_diff('day', index_date, date_censored)) %>%
        mutate(censored_event_type = sql(paste0("
                CASE
                    WHEN death_date = LEAST(
                            COALESCE(death_date, DATE '9999-12-31'),
                            COALESCE(", date_var, ", DATE '9999-12-31'),
                            COALESCE(last_visit_date, DATE '9999-12-31'),
                            DATE '2025-12-31'
                        ) THEN 'death'
                    WHEN sev_infection_date = LEAST(
                            COALESCE(death_date, DATE '9999-12-31'),
                            COALESCE(", date_var, ", DATE '9999-12-31'),
                            COALESCE(last_visit_date, DATE '9999-12-31'),
                            DATE '2025-12-31'
                        ) THEN 'severe infection'
                    WHEN last_visit_date = LEAST(
                            COALESCE(death_date, DATE '9999-12-31'),
                            COALESCE(", date_var, ", DATE '9999-12-31'),
                            COALESCE(last_visit_date, DATE '9999-12-31'),
                            DATE '2025-12-31'
                        ) THEN 'last visit'
                    ELSE 'end of study period'
                END"))) %>%
        mutate(censored_flag = case_when(censored_event_type %in% c('end of study period', 'last visit') ~ 0, 
                                        censored_event_type %in% c("severe infection", 'death') ~ 1)) %>%
        compute_new() %>% return()
}

