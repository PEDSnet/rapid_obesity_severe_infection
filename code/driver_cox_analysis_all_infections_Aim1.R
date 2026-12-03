library(survival)
library(survminer)
library(ggsurvfit)
require(forestplot)
require(broom.mixed) # plot plot_summs and export_summs
require(sjPlot)
require(jtools)
require(gridExtra)
require(scales) # to start geom_bar() from non-zero base
library(ggalluvial) #sanky-diagram
require(mstate) #plot comp risk models
library(tidycmprsk) # for cumulative incidence with competing risk
require(GGally) # to plot pairwise correlation

base_dir = "."
if(Sys.getenv("RUNNING_REPORT") == "TRUE"){
    base_dir = ".."
} 

################################# ALL Infections ############################################################
# update the local data files for speed
all_covars <- c("age_at_index", "gender_concept_name", "race_eth", 
                    "insurance_type", "adi_quintiles",
                     "index_period", "site", "acg_quantile", 
                    "asthma_flag", "diabetes_flag", "eczema_flag", 
                    "bmi_category")

all_outcomes <- c("incident_infection_days_censored", "incident_infection_censored_flag",
                "sev_infection_censored_flag", "sev_infection_days_censored")

options(rpresto.max.rows = 5000000)  # or Inf to remove the limit entirely

# Pull down only the columns actually needed for these models
surv_data_local <- results_tbl("survival_dataset") %>%
    select(
        all_of(all_outcomes),
        all_of(all_covars)) %>% collect()

surv_data_local %>% 
    write.csv("results/survival_dataset_all_infections.csv", row.names = FALSE)

#############################################################################################
################ Cox Analysis and Plot OBESITY CLASS 1-3 ####################################
#############################################################################################

all_covars <- c("age_at_index", "gender_concept_name", "race_eth", 
                    "insurance_type", "adi_quintiles", "index_period", "site", 
                    "asthma_flag", "diabetes_flag", "eczema_flag", "acg_quantile", 
                    "bmi_category")

all_outcomes <- c("incident_infection_days_censored", "incident_infection_censored_flag",
                "sev_infection_censored_flag", "sev_infection_days_censored")

options(rpresto.max.rows = 5000000)  # or Inf to remove the limit entirely

# read data locally 
surv_data_local <- read.csv(file.path(base_dir, "results/survival_dataset_by_infections.csv")) #%>%
                        # mutate(bmi_category_combined = if_else(grepl("Obesity", bmi_category, ignore.case = TRUE), "Obesity", bmi_category)) 

# loop through the list of covariates
base_covars <- c("age_at_index", "gender_concept_name", "bmi_category")

# base model
cox_results_base <- cox_ph_fit(cox_fit_data = surv_data_local,
                    covariates = base_covars,
                    outcome_var = "sev_infection_censored_flag", 
                    time_var = "sev_infection_days_censored") 

# now add one variable at a time
cox_results_extra_var <- data.frame()
for (extra_var in all_covars[!all_covars %in% base_covars]){
    covariates_extra <- c(base_covars, extra_var)

    message(paste0("Cox fit for ", extra_var))

    cox_results_each <- cox_ph_fit(cox_fit_data = surv_data_local,
                       covariates = covariates_extra,
                       outcome_var = "sev_infection_censored_flag", 
                       time_var = "sev_infection_days_censored",
                       extra_var = extra_var)
    # add results
    cox_results_extra_var <- rbind.data.frame(cox_results_extra_var, 
                                    cox_results_each %>% mutate(extra_var = extra_var))}

# all covariates model
cox_results_all <- cox_ph_fit(cox_fit_data = surv_data_local,
                    covariates = all_covars,
                    outcome_var = "sev_infection_censored_flag", 
                    time_var = "sev_infection_days_censored",
                    extra_var = "All Above") 

bmi_colors <- c("black", "#1B7837",  # green
                "#A6D96A",  # orange
                "#F46D43",  
                "red")  

# add the 3 sets of results
cox_plot_df <- cox_results_base %>%
                    mutate(extra_var = "None") %>%
                    rbind.data.frame(cox_results_extra_var) %>%
                    rbind.data.frame(cox_results_all %>% 
                                        mutate(extra_var = "All") %>%
                                        filter(covariate %in% c("All Above", "Obesity class 1", "Obesity class 2", "Obesity class 3", 
                                                            "Overweight", "Healthy weight (ref)"))) %>%
                    # filter(!covariate %in% c("age_at_index", "MALE")) %>%
                    filter((!is.na(n_cases) &  !is.na(HR)) | 
                        (is.na(n_cases) & is.na(HR))) %>%
                    rename_covariates() %>%
                    arrange(covar_levels) %>%
                    mutate(plot_color = case_when(covariate == "Healthy weight (ref)" ~ bmi_colors[1], 
                                                covariate == "Overweight"           ~ bmi_colors[2], 
                                                covariate == "Obesity"              ~ bmi_colors[3], 
                                                covariate == "Obesity class 1"              ~ bmi_colors[3], 
                                                covariate == "Obesity class 2"              ~ bmi_colors[4], 
                                                covariate == "Obesity class 3"              ~ bmi_colors[5], 
                                                TRUE ~ "darkblue"))

# save results for report
cox_plot_df %>%
    # rename_covariates() %>%
    # filter(!covariate %in% c("age_at_index", "MALE")) %>%
    # filter((!is.na(n_cases) &  !is.na(HR)) | 
    #     (is.na(n_cases) & is.na(HR))) %>%
    arrange(covar_levels) %>%
    write.csv(file.path(base_dir, "results", "cox_results_all_infections.csv"), row.names = FALSE)

# Add 2 placeholder colors at the top for the header rows
plot_colors_padded <- c(rep(NA, 2), cox_plot_df$plot_color)

healthy_rows    <- which(cox_plot_df$covariate == "Healthy weight (ref)")
overweight_rows <- which(cox_plot_df$covariate == "Overweight")
obesity_rows    <- which(cox_plot_df$covariate == "Obesity")
obesity_1_rows    <- which(cox_plot_df$covariate == "Obesity class 1")
obesity_2_rows    <- which(cox_plot_df$covariate == "Obesity class 2")
obesity_3_rows    <- which(cox_plot_df$covariate == "Obesity class 3")

library(svglite)
svglite(
    filename = file.path(base_dir, "results", "figures", "severe_infection_cox_forest_plot.svg"),
    width = 10,      # inches
    height = 15)       # inches

cox_plot_df %>%
    forestplot(labeltext = c("covariate", "hr_ci", "n_n_cases"),
             mean = HR, 
             upper = upper,
             lower = lower, 
             clip = c(0.8, 2.0), #xlim
             xticks = c(0.8, 1.0, 1.2, 1.4, 1.6),
             xlog = FALSE,
             xlab = "Hazard ratios", 
             boxsize = 0.25, zero = 1, graph.pos = "right") |>
  fp_set_style(box = plot_colors_padded, #cox_plot_df$plot_color,
              line = plot_colors_padded, #cox_plot_df$plot_color,
              txt_gp = fpTxtGp(label = gpar(cex = 0.7),
                                  ticks = gpar(cex = 0.6),
                                  xlab  = gpar(cex = 0.7),
                                  title = gpar(cex = 0.8))) |>
  fp_set_summary(type %in% c("header")) |> #bold the header
  fp_align_where(align = "l", cols = c("hr_ci", "n_n_cases")) |> #align columns
  fp_txt_where(rows = overweight_rows, cols = c("covariate", "hr_ci", "n_n_cases"), gp = gpar(col = bmi_colors[2])) |> # green
  fp_txt_where(rows = obesity_1_rows, cols = c("covariate", "hr_ci", "n_n_cases"), gp = gpar(col = bmi_colors[3])) |>    # orrange
  fp_txt_where(rows = obesity_2_rows, cols = c("covariate", "hr_ci", "n_n_cases"), gp = gpar(col = bmi_colors[4])) |>    # orrange
  fp_txt_where(rows = obesity_3_rows, cols = c("covariate", "hr_ci", "n_n_cases"), gp = gpar(col = bmi_colors[5])) |>    # orrange
  fp_add_header(covariate = c("", ""),
                hr_ci = c("HR(95% CI)", ""),
                n_n_cases = c("N(cases)", "")) #|>
#   fp_set_zebra_style(zebra_colors)  

dev.off()

## extra analysis to figure out which covariates are driving the effect of obesity on severe infection
# add one more model: all covars except insurance and adi_quintiles
# all covariates model
cox_results_all <- cox_ph_fit(cox_fit_data = surv_data_local,
                    covariates = all_covars,
                    outcome_var = "sev_infection_censored_flag", 
                    time_var = "sev_infection_days_censored",
                    extra_var = "All Above") 

cox_results_all_excl_insurance_adi <- cox_ph_fit(cox_fit_data = surv_data_local,
                    covariates = all_covars[!all_covars %in% c("insurance_type", "adi_quintiles")],
                    outcome_var = "sev_infection_censored_flag", 
                    time_var = "sev_infection_days_censored",
                    extra_var = "All excl. insurance and ADI") 

# add one more model: all covars except insurance 
cox_results_all_excl_insurance <- cox_ph_fit(cox_fit_data = surv_data_local,
                    covariates = all_covars[!all_covars %in% c("insurance_type")],
                    outcome_var = "sev_infection_censored_flag", 
                    time_var = "sev_infection_days_censored",
                    extra_var = "All excl. insurance") 

# add one more model: all covars except insurance and adi_quintiles
cox_results_all_excl_adi <- cox_ph_fit(cox_fit_data = surv_data_local,
                    covariates = all_covars[!all_covars %in% c("adi_quintiles")],
                    outcome_var = "sev_infection_censored_flag", 
                    time_var = "sev_infection_days_censored",
                    extra_var = "All excl. ADI") 

# Non-adjusted model
cox_results_none <- cox_ph_fit(cox_fit_data = surv_data_local,
                    covariates = c("bmi_category"),
                    outcome_var = "sev_infection_censored_flag", 
                    time_var = "sev_infection_days_censored",
                    extra_var = "Not-adjusted") 

cox_plot_df <- cox_results_all %>%
                    mutate(extra_var = "All") %>%
                    rbind.data.frame(cox_results_all_excl_insurance_adi %>% 
                                    mutate(extra_var = "All excl. insurance and ADI")) %>%
                    rbind.data.frame(cox_results_all_excl_insurance %>%
                                    mutate(extra_var = "All excl. insurance")) %>%
                    rbind.data.frame(cox_results_all_excl_adi %>% 
                                    mutate(extra_var = "All excl. ADI")) %>%
                    rbind.data.frame(cox_results_none %>% 
                                    mutate(extra_var = "Not-adjusted")) %>%
                    filter(covariate %in% c("All Above", "All excl. insurance and ADI", "All excl. insurance", "All excl. ADI", "Not-adjusted", 
                                        "Obesity class 1", "Obesity class 2", "Obesity class 3", 
                                        "Overweight", "Healthy weight (ref)")) %>%
                    rename_covariates() %>%
                    arrange(covar_levels) %>%
                    mutate(plot_color = case_when(covariate == "Healthy weight (ref)" ~ bmi_colors[1], 
                                                covariate == "Overweight"           ~ bmi_colors[2], 
                                                covariate == "Obesity"              ~ bmi_colors[3], 
                                                covariate == "Obesity class 1"              ~ bmi_colors[3], 
                                                covariate == "Obesity class 2"              ~ bmi_colors[4], 
                                                covariate == "Obesity class 3"              ~ bmi_colors[5], 
                                                TRUE ~ "darkblue"))
cox_plot_df %>%
    arrange(covar_levels) %>%
    write.csv(file.path(base_dir, "results", "cox_results_all_infections_extra_analysis.csv"), row.names = FALSE)

#############################################################################################
################ Cox Analysis and Plot OBESITY combibned ###################################
#############################################################################################


# loop through the list of covariates
base_covars <- c("age_at_index", "gender_concept_name", "bmi_category")

# base model
cox_results_base <- cox_ph_fit(cox_fit_data = surv_data_local %>%
                                    mutate(bmi_category = if_else(grepl("Obesity", bmi_category, ignore.case = TRUE), "Obesity", bmi_category)),
                    covariates = base_covars,
                    outcome_var = "sev_infection_censored_flag", 
                    time_var = "sev_infection_days_censored") 

# now add one variable at a time
cox_results_extra_var <- data.frame()
for (extra_var in all_covars[!all_covars %in% base_covars]){
    covariates_extra <- c(base_covars, extra_var)

    message(paste0("Cox fit for ", extra_var))

    cox_results_each <- cox_ph_fit(cox_fit_data = surv_data_local %>%
                                            mutate(bmi_category = if_else(grepl("Obesity", bmi_category, ignore.case = TRUE), "Obesity", bmi_category)),
                       covariates = covariates_extra,
                       outcome_var = "sev_infection_censored_flag", 
                       time_var = "sev_infection_days_censored",
                       extra_var = extra_var)
    # add results
    cox_results_extra_var <- rbind.data.frame(cox_results_extra_var, 
                                    cox_results_each %>% mutate(extra_var = extra_var))}

# all covariates model
cox_results_all <- cox_ph_fit(cox_fit_data = surv_data_local %>%
                                    mutate(bmi_category = if_else(grepl("Obesity", bmi_category, ignore.case = TRUE), "Obesity", bmi_category)),
                    covariates = all_covars,
                    outcome_var = "sev_infection_censored_flag", 
                    time_var = "sev_infection_days_censored",
                    extra_var = "All Above") 

bmi_colors <- c("black", "#1B7837",  # green
                # "#A6D96A",  # orange
                # "#F46D43",  
                "red")  

# add the 3 sets of results
cox_plot_df <- cox_results_base %>%
                    mutate(extra_var = "None") %>%
                    rbind.data.frame(cox_results_extra_var) %>%
                    rbind.data.frame(cox_results_all %>% 
                                        mutate(extra_var = "All") %>%
                                        filter(covariate %in% c("All Above", "Obesity",
                                                            "Overweight", "Healthy weight (ref)"))) %>%
                    # filter(!covariate %in% c("age_at_index", "MALE")) %>%
                    filter((!is.na(n_cases) &  !is.na(HR)) | 
                        (is.na(n_cases) & is.na(HR))) %>%
                    rename_covariates() %>%
                    arrange(covar_levels) %>%
                    mutate(plot_color = case_when(covariate == "Healthy weight (ref)" ~ bmi_colors[1], 
                                                covariate == "Overweight"           ~ bmi_colors[2], 
                                                covariate == "Obesity"              ~ bmi_colors[3], 
                                                TRUE ~ "darkblue"))

# save results for report
cox_plot_df %>%
    arrange(covar_levels) %>%
    write.csv(file.path(base_dir, "results", "cox_results_all_infections_obesity_combined.csv"), row.names = FALSE)

# Add 2 placeholder colors at the top for the header rows
plot_colors_padded <- c(rep(NA, 2), cox_plot_df$plot_color)

healthy_rows    <- which(cox_plot_df$covariate == "Healthy weight (ref)")
overweight_rows <- which(cox_plot_df$covariate == "Overweight")
obesity_rows    <- which(cox_plot_df$covariate == "Obesity")

svglite(
    filename = file.path(base_dir, "results", "figures", "severe_infection_cox_forest_plot_obesity_combined.svg"),
    width = 10,      # inches
    height = 15)
    
cox_plot_df %>%
    forestplot(labeltext = c("covariate", "hr_ci", "n_n_cases"),
             mean = HR, 
             upper = upper,
             lower = lower, 
             clip = c(0.8, 2.0), #xlim
             xticks = seq(0.8, 1.4, by = 0.1), 
             xlog = FALSE,
             xlab = "Hazard ratios", 
             boxsize = 0.25, zero = 1, graph.pos = "right") |>
  fp_set_style(box = plot_colors_padded, #cox_plot_df$plot_color,
              line = plot_colors_padded, #cox_plot_df$plot_color,
              txt_gp = fpTxtGp(label = gpar(cex = 0.7),
                                  ticks = gpar(cex = 0.6),
                                  xlab  = gpar(cex = 0.7),
                                  title = gpar(cex = 0.8))) |>
  fp_set_summary(type %in% c("header")) |> #bold the header
  fp_align_where(align = "l", cols = c("hr_ci", "n_n_cases")) |> #align columns
  fp_txt_where(rows = overweight_rows, cols = c("covariate", "hr_ci", "n_n_cases"), gp = gpar(col = bmi_colors[2])) |> # green
  fp_txt_where(rows = obesity_rows, cols = c("covariate", "hr_ci", "n_n_cases"), gp = gpar(col = bmi_colors[3])) |>    # orrange
  fp_add_header(covariate = c("", ""),
                hr_ci = c("HR(95% CI)", ""),
                n_n_cases = c("N(cases)", "")) #|>
#   fp_set_zebra_style(zebra_colors)  

dev.off()


#############################################################################################
################ Test age and sex as effect modifier for 3 obesity clases ###################
#############################################################################################

surv_data_local <- surv_data_local %>%
                        mutate(age_group_at_index = case_when(
                            age_at_index < 6 ~ "2-5",
                            age_at_index < 12 ~ "6-11",
                            age_at_index <= 18 ~ "12-18"))

#############################################################################################
# Test for age and BMI interaction

# perform model fitting explicitly
message("Reset ref levels")                       
cox_fit_data <- surv_data_local %>% 
    set_ref_levels(., 
                by_infection = FALSE,
                index_ref = "Q1-2016") %>%
    mutate(age_group_at_index = relevel(as.factor(age_group_at_index), ref = "2-5"))
         
outcome_var = "sev_infection_censored_flag", 
time_var = "sev_infection_days_censored"
covariates = c("age_group_at_index*bmi_category", "gender_concept_name")
cox_formula <- as.formula(paste("Surv(", time_var, "/365.25, ", outcome_var, ") ~" , 
                                paste(covariates, collapse = "+")))

message("Perform cox proportional model fit")                    
cox_models <- coxph(cox_formula, 
                    data = cox_fit_data)

# Extract data 
cox_sum <- summary(cox_models)

#############################################################################################
# Test for gender and BMI interaction

# perform model fitting explicitly
message("Reset ref levels")                       
cox_fit_data <- surv_data_local %>% 
    set_ref_levels(., 
                by_infection = FALSE,
                index_ref = "Q1-2016") %>%
    mutate(age_group_at_index = relevel(as.factor(age_group_at_index), ref = "2-5"))
         
outcome_var = "sev_infection_censored_flag", 
time_var = "sev_infection_days_censored"
covariates = c("age_group_at_index", "bmi_category*gender_concept_name")
cox_formula <- as.formula(paste("Surv(", time_var, "/365.25, ", outcome_var, ") ~" , 
                                paste(covariates, collapse = "+")))

message("Perform cox proportional model fit")                    
cox_models <- coxph(cox_formula, 
                    data = cox_fit_data)

# Extract data 
cox_sum <- summary(cox_models)

#############################################################################################
# Subgroup analysis for asthma patients
all_covars <- c("age_at_index", "gender_concept_name", "race_eth", 
                    "insurance_type", "adi_quintiles", "index_period", "site", 
                    "asthma_flag", "diabetes_flag", "eczema_flag", "acg_quantile", 
                    "bmi_category")

all_outcomes <- c("incident_infection_days_censored", "incident_infection_censored_flag",
                "sev_infection_censored_flag", "sev_infection_days_censored")

# perform model fitting explicitly
message("Reset ref levels")                       
cox_fit_data <- surv_data_local %>% 
    set_ref_levels(., 
                by_infection = FALSE,
                index_ref = "Q1-2016") %>%
    filter(asthma_flag == "No")
    # mutate(age_group_at_index = relevel(as.factor(age_group_at_index), ref = "2-5"))

outcome_var = "sev_infection_censored_flag"
time_var = "sev_infection_days_censored"
# full model
covariates = c("age_at_index", "gender_concept_name", "race_eth", 
                    "insurance_type", "adi_quintiles", "index_period", "site", 
                    "diabetes_flag", "acg_quantile", "eczema_flag",
                    "bmi_category")

# base model
covariates = c("age_at_index", "gender_concept_name", 
                    "bmi_category")

cox_formula <- as.formula(paste("Surv(", time_var, "/365.25, ", outcome_var, ") ~" , 
                                paste(covariates, collapse = "+")))

message("Perform cox proportional model fit")                    
cox_models <- coxph(cox_formula, 
                    data = cox_fit_data)

# Extract data 
cox_sum <- summary(cox_models)

surv_data_local %>%
    # filter(eczema_flag == "Yes") %>%
    mutate(incident_infection_censored_flag = if_else(incident_infection_censored_flag == 0, "No", "Yes")) %>%
    group_by(asthma_flag, bmi_category, incident_infection_censored_flag) %>%
    summarise(n = n()) %>% ungroup() %>%
    pivot_wider(names_from = incident_infection_censored_flag, values_from = n) %>%
    mutate(total = Yes + No) %>%
    mutate(pct = round(Yes/total*100, 1)) 
