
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


################################# By Infection Type ############################################################
# update the local data files for speed
all_covars <- c("age_at_index", "gender_concept_name", "race_eth", 
                    "insurance_type", "adi_quintiles", "acg_quantile", 
                    "index_period", "site", 
                    "asthma_flag", "diabetes_flag", "eczema_flag", 
                    "bmi_category")

all_outcomes <- c("incident_infection_days_censored", "incident_infection_censored_flag",
                "sev_infection_censored_flag", "sev_infection_days_censored", 
                "sev_phary_tonsil_days_censored", "sev_phary_tonsil_censored_flag",
                "sev_urinary_days_censored", "sev_urinary_censored_flag",
                "sev_covid_days_censored", "sev_covid_censored_flag",
                "sev_skin_days_censored", "sev_skin_censored_flag", 
                "sev_lower_res_days_censored", "sev_lower_res_censored_flag",
                "sev_gastro_days_censored", "sev_gastro_censored_flag",
                "sev_pneumo_days_censored", "sev_pneumo_censored_flag",
                "sev_hiv_days_censored", "sev_hiv_censored_flag",
                "sev_tuberculosis_days_censored", "sev_tuberculosis_censored_flag",
                "sev_influenza_days_censored", "sev_influenza_censored_flag",
                "sev_bac_sepsis_days_censored", "sev_bac_sepsis_censored_flag",
                "sev_viral_days_censored", "sev_viral_censored_flag", 
                "sev_other_infections_days_censored", "sev_other_infections_censored_flag")

options(rpresto.max.rows = 5000000)  # or Inf to remove the limit entirely

# Pull down only the columns actually needed for these models
surv_data <- results_tbl("survival_dataset") %>% 
    select(all_of(all_outcomes),
        all_of(all_covars)) 

surv_data_local <- surv_data %>% collect()

surv_data_local %>% 
    write.csv("results/survival_dataset_by_infections.csv", row.names = FALSE)

################ Cox Analysis and Plot #######################################################

all_covars <- c("age_at_index", "gender_concept_name", "race_eth", 
                    "insurance_type", "adi_quintiles", "acg_quantile", 
                    "index_period", "site", 
                    "asthma_flag", "diabetes_flag", "eczema_flag", 
                    "bmi_category")

all_outcomes <- c("sev_phary_tonsil_days_censored", "sev_phary_tonsil_censored_flag",
                "sev_urinary_days_censored", "sev_urinary_censored_flag",
                "sev_covid_days_censored", "sev_covid_censored_flag",
                "sev_skin_days_censored", "sev_skin_censored_flag", 
                "sev_lower_res_days_censored", "sev_lower_res_censored_flag",
                "sev_gastro_days_censored", "sev_gastro_censored_flag",
                "sev_pneumo_days_censored", "sev_pneumo_censored_flag",
                "sev_hiv_days_censored", "sev_hiv_censored_flag",
                "sev_tuberculosis_days_censored", "sev_tuberculosis_censored_flag",
                "sev_influenza_days_censored", "sev_influenza_censored_flag",
                "sev_bac_sepsis_censored", "sev_bac_sepsis_censored_flag",
                "sev_viral_days_censored", "sev_viral_censored_flag",
                "sev_other_infections_days_censored", "sev_other_infections_censored_flag")

options(rpresto.max.rows = 5000000)  # or Inf to remove the limit entirely

# read data locally 
surv_data_by_infections <- #surv_data_local %>%
        read.csv(file.path(base_dir, "results/survival_dataset_by_infections.csv")) %>%
        mutate(bmi_category_combined = if_else(grepl("Obesity", bmi_category, ignore.case = TRUE), "Obesity", bmi_category))

#######################################################################################################
############################## BASE MODEL #############################################################
#######################################################################################################

base_covars <- c("age_at_index", "gender_concept_name", "bmi_category")

# loop through the list of outcomes
outcomes_abbre <- c("sev_phary_tonsil", 
                    "sev_urinary", 
                    "sev_covid", 
                    "sev_skin", 
                    "sev_lower_res", 
                    "sev_gastro", 
                    "sev_pneumo", 
                    "sev_hiv",
                    "sev_influenza", 
                    "sev_tuberculosis",
                    "sev_bac_sepsis",
                    "sev_viral",
                    "sev_other_infections")

cox_results_by_infections_base <- data.frame()

for (outcome in outcomes_abbre){

    message(paste0("Cox fit for ", outcome))

    cox_results_each <- cox_ph_fit(cox_fit_data = surv_data_by_infections,
                       covariates = base_covars,
                       outcome_var = paste0(outcome, "_censored_flag"), 
                       time_var = paste0(outcome, "_days_censored"),
                       extra_var = outcome,
                       by_infection = TRUE)
    # add results
    cox_results_by_infections_base <- rbind.data.frame(cox_results_by_infections_base, 
                                    cox_results_each %>% mutate(extra_var = outcome))}

# save results for report
cox_results_by_infections_base %>%
    rename_covariates() %>%
    filter(!covariate %in% c("age_at_index", "MALE")) %>%
    # filter((!is.na(n_cases) &  !is.na(HR)) | 
    #     (is.na(n_cases) & is.na(HR))) %>%
    arrange(covar_levels) %>%
    write.csv(file.path(base_dir, "results", "cox_results_by_infections_base_model.csv"), row.names = FALSE)

bmi_colors <- c("black", "#1B7837",  # green
                "#A6D96A",  # orange
                "#F46D43",  
                "red")  
cox_results_by_infections_base <- read.csv(file.path(base_dir, "results", "cox_results_by_infections_base_model.csv"))

cox_plot_df <- cox_results_by_infections_base %>%
                    rename_covariates() %>%
                    filter(!covariate %in% c("age_at_index", "MALE")) %>%
                    # filter((!is.na(n_cases) &  !is.na(HR)) | 
                    #     (is.na(n_cases) & is.na(HR))) %>%
                    arrange(covar_levels) %>%
                    mutate(plot_color = case_when(covariate == "Healthy weight (ref)" ~ bmi_colors[1], 
                                                covariate == "Overweight"           ~ bmi_colors[2], 
                                                covariate == "Obesity"              ~ bmi_colors[3], 
                                                covariate == "Obesity class 1"              ~ bmi_colors[3], 
                                                covariate == "Obesity class 2"              ~ bmi_colors[4], 
                                                covariate == "Obesity class 3"              ~ bmi_colors[5], 
                                                TRUE ~ "darkblue"))

# Add 2 placeholder colors at the top for the header rows
plot_colors_padded <- c(rep(NA, 2), cox_plot_df$plot_color)

# zebra colors 4 blocks at a time
n_rows <- nrow(cox_plot_df) # +2 for the header rows added by fp_add_header()
zebra_colors <- c("white", "white", 
                rep(c("#acddf099", "white"), each = 4, length.out = n_rows))

healthy_rows    <- which(cox_plot_df$covariate == "Healthy weight (ref)")
overweight_rows <- which(cox_plot_df$covariate == "Overweight")
obesity_rows    <- which(cox_plot_df$covariate == "Obesity")
obesity_1_rows    <- which(cox_plot_df$covariate == "Obesity class 1")
obesity_2_rows    <- which(cox_plot_df$covariate == "Obesity class 2")
obesity_3_rows    <- which(cox_plot_df$covariate == "Obesity class 3")

png(
    filename = file.path(base_dir, "results", "figures", "sev_by_infections_base_model_cox_forest_plot_all_covars.png"),
    width = 10,      # inches
    height = 20,       # inches
    units = "in",
    res = 300         # 300 dpi = publication quality
)

cox_plot_df %>%
    forestplot(labeltext = c("covariate", "hr_ci", "n_n_cases"),
             mean = HR, 
             upper = upper,
             lower = lower, 
             clip = c(0.8, 2.0), #xlim
             xticks = c(0.5, 1.0, 1.5, 2.0, 2.5),
             xlog = FALSE,
             xlab = "Hazard ratios", 
             boxsize = 0.25, zero = 1, graph.pos = "right") |>
  fp_set_style(box = plot_colors_padded, #cox_plot_df$plot_color,
              line = plot_colors_padded, #cox_plot_df$plot_color,
              txt_gp = fpTxtGp(label = gpar(cex = 0.7),
                                  ticks = gpar(cex = 0.6),
                                  xlab  = gpar(cex = 0.7),
                                  title = gpar(cex = 0.8))) |>
#   fp_set_style(box = "darkblue",
#                line = "darkblue",
#                txt_gp = fpTxtGp(label = gpar(cex = 0.7),   # row label text
#                  ticks = gpar(cex = 0.6),   # x-axis tick labels
#                  xlab  = gpar(cex = 0.7),   # x-axis title
#                  title = gpar(cex = 0.8))) |>   # header text) |>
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

# if only plot the obesity HRs
cox_plot_df <- cox_results_by_infections_base %>%
                    rename_covariates() %>%
                    filter(!covariate %in% c("age_at_index", "MALE", "Healthy weight (ref)", "Overweight")) %>%
                    mutate(plot_color = case_when(covariate == "Healthy weight (ref)" ~ bmi_colors[1], 
                                                covariate == "Overweight"           ~ bmi_colors[2], 
                                                covariate == "Obesity"              ~ bmi_colors[3], 
                                                covariate == "Obesity class 1"              ~ bmi_colors[3], 
                                                covariate == "Obesity class 2"              ~ bmi_colors[4], 
                                                covariate == "Obesity class 3"              ~ bmi_colors[5], 
                                                TRUE ~ "darkblue")) %>%
                    # filter(type == "results") %>%
                    # mutate(covariate = case_when(extra_var == "sev_phary_tonsil" ~ "Acute pharyngitis or tonsillitis",
                    #                       extra_var == "sev_urinary" ~ "Urinary tract infections", 
                    #                       extra_var == "sev_covid" ~ "COVID-19", 
                    #                       extra_var == "sev_skin" ~ "Skin and soft tissue infections", 
                    #                       extra_var == "sev_lower_res" ~ "Lower respiratory tract infections", 
                    #                       extra_var == "sev_gastro" ~ "Gastrointestinal infections", 
                    #                       extra_var == "sev_pneumo" ~ "Pneumonia (excluding pneumonia from influenza)", 
                    #                       extra_var == "sev_influenza" ~ "Influenza",
                    #                       extra_var == "sev_tuberculosis" ~ "Tuberculosis",
                    #                       extra_var == "sev_bac_sepsis" ~ "Bacterial infection with sepsis",
                    #                       extra_var == "sev_viral" ~ "Viral Infections",
                    #                       extra_var == "sev_other_infections" ~ "Viral Infections",
                    #                       extra_var == "sev_hiv" ~ "HIV"))
                    arrange(covar_levels) 

svglite(
    filename = file.path(base_dir, "results", "figures", "sev_by_infections_base_model_cox_forest_plot_only_obesity.svg"),
    width = 10,      # inches
    height = 15)   # 300 dpi = publication quality


# Add 2 placeholder colors at the top for the header rows
plot_colors_padded <- c(rep(NA, 2), cox_plot_df$plot_color)

obesity_1_rows    <- which(cox_plot_df$covariate == "Obesity class 1")
obesity_2_rows    <- which(cox_plot_df$covariate == "Obesity class 2")
obesity_3_rows    <- which(cox_plot_df$covariate == "Obesity class 3")

cox_plot_df %>%
    forestplot(labeltext = c("covariate", "hr_ci", "n_n_cases"),
             mean = HR, 
             upper = upper,
             lower = lower, 
             clip = c(0.8, 2.0), #xlim
             xticks = c(0.5, 1.0, 1.5, 2.0, 2.5),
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
  fp_txt_where(rows = obesity_1_rows, cols = c("covariate", "hr_ci", "n_n_cases"), gp = gpar(col = bmi_colors[3])) |>    
  fp_txt_where(rows = obesity_2_rows, cols = c("covariate", "hr_ci", "n_n_cases"), gp = gpar(col = bmi_colors[4])) |>    
  fp_txt_where(rows = obesity_3_rows, cols = c("covariate", "hr_ci", "n_n_cases"), gp = gpar(col = bmi_colors[5])) |>    
  fp_add_header(covariate = c("", ""),
                hr_ci = c("HR(95% CI)", ""),
                n_n_cases = c("N(cases)", "")) #|>
#   fp_set_zebra_style(zebra_colors)  

dev.off()

###########################################################################################
#################### FULL MODEL ###########################################################
###########################################################################################

# loop through the list of outcomes
outcomes_abbre <- c("sev_phary_tonsil", 
                    "sev_urinary", 
                    "sev_covid", 
                    "sev_skin", 
                    "sev_lower_res", 
                    "sev_gastro", 
                    "sev_pneumo", 
                    "sev_hiv",
                    "sev_influenza", 
                    "sev_tuberculosis",
                    "sev_bac_sepsis",
                    "sev_viral",
                    "sev_other_infections")

cox_results_by_infections_full <- data.frame()

for (outcome in outcomes_abbre){

    message(paste0("Cox fit for ", outcome))

    cox_results_each <- cox_ph_fit(cox_fit_data = surv_data_by_infections,
                       covariates = all_covars,
                       outcome_var = paste0(outcome, "_censored_flag"), 
                       time_var = paste0(outcome, "_days_censored"),
                       extra_var = outcome,
                       by_infection = TRUE)
    # add results
    cox_results_by_infections_full <- rbind.data.frame(cox_results_by_infections_full, 
                                    cox_results_each %>% mutate(extra_var = outcome))}

# save results for report
cox_results_by_infections_full %>%
    rename_covariates() %>%
    arrange(covar_levels) %>%
    write.csv(file.path(base_dir, "results", "cox_results_by_infections_full_model.csv"), row.names = FALSE)

cox_results_by_infections_full <- read.csv(file.path(base_dir, "results", "cox_results_by_infections_full_model.csv"))

cox_plot_df <- cox_results_by_infections_full %>%
                    rename_covariates() %>%
                    filter(type == "header" | covariate %in% c("Obesity", "Obesity class 1", "Obesity class 2", "Obesity class 3",
                                                    "Overweight", "Healthy weight (ref)")) %>%
                    arrange(covar_levels) %>%
                    mutate(plot_color = case_when(covariate == "Healthy weight (ref)" ~ bmi_colors[1], 
                                                covariate == "Overweight"           ~ bmi_colors[2], 
                                                covariate == "Obesity"              ~ bmi_colors[3], 
                                                covariate == "Obesity class 1"              ~ bmi_colors[3], 
                                                covariate == "Obesity class 2"              ~ bmi_colors[4], 
                                                covariate == "Obesity class 3"              ~ bmi_colors[5], 
                                                TRUE ~ "darkblue"))



png(
    filename = file.path(base_dir, "results", "figures", "sev_by_infections_full_model_cox_forest_plot_all_covars.png"),
    width = 10,      # inches
    height = 20,       # inches
    units = "in",
    res = 300         # 300 dpi = publication quality
)

# Add 2 placeholder colors at the top for the header rows
plot_colors_padded <- c(rep(NA, 2), cox_plot_df$plot_color)

healthy_rows    <- which(cox_plot_df$covariate == "Healthy weight (ref)")
overweight_rows <- which(cox_plot_df$covariate == "Overweight")
obesity_1_rows    <- which(cox_plot_df$covariate == "Obesity class 1")
obesity_2_rows    <- which(cox_plot_df$covariate == "Obesity class 2")
obesity_3_rows    <- which(cox_plot_df$covariate == "Obesity class 3")

cox_plot_df %>%
    forestplot(labeltext = c("covariate", "hr_ci", "n_n_cases"),
             mean = HR, 
             upper = upper,
             lower = lower, 
             clip = c(0.8, 2.0), #xlim
             xticks = c(0.5, 1.0, 1.5, 2.0),
             xlog = FALSE,
             xlab = "Hazard ratios", 
             boxsize = 0.25, zero = 1, graph.pos = "right") |>
  fp_set_style(box = plot_colors_padded, #cox_plot_df$plot_color,
              line = plot_colors_padded, #cox_plot_df$plot_color,
              txt_gp = fpTxtGp(label = gpar(cex = 0.7),
                                  ticks = gpar(cex = 0.6),
                                  xlab  = gpar(cex = 0.7),
                                  title = gpar(cex = 0.8))) |>
#                  title = gpar(cex = 0.8))) |>   # header text) |>
  fp_set_summary(type %in% c("header")) |> #bold the header
  fp_align_where(align = "l", cols = c("hr_ci", "n_n_cases")) |> #align columns
  fp_txt_where(rows = overweight_rows, cols = c("covariate", "hr_ci", "n_n_cases"), gp = gpar(col = bmi_colors[2])) |> 
  fp_txt_where(rows = obesity_1_rows, cols = c("covariate", "hr_ci", "n_n_cases"), gp = gpar(col = bmi_colors[3])) |>    
  fp_txt_where(rows = obesity_2_rows, cols = c("covariate", "hr_ci", "n_n_cases"), gp = gpar(col = bmi_colors[4])) |>    
  fp_txt_where(rows = obesity_3_rows, cols = c("covariate", "hr_ci", "n_n_cases"), gp = gpar(col = bmi_colors[5])) |>    
  fp_add_header(covariate = c("", ""),
                hr_ci = c("HR(95% CI)", ""),
                n_n_cases = c("N(cases)", ""))
dev.off()


# if only plot the obesity HRs
cox_plot_df <- cox_results_by_infections_full %>%
                    rename_covariates() %>%
                    filter(type == "header" | covariate %in% c("Obesity class 1", "Obesity class 2", "Obesity class 3")) %>%
                    arrange(covar_levels) %>%
                    mutate(plot_color = case_when(covariate == "Healthy weight (ref)" ~ bmi_colors[1], 
                                                covariate == "Overweight"           ~ bmi_colors[2], 
                                                covariate == "Obesity"              ~ bmi_colors[3], 
                                                covariate == "Obesity class 1"              ~ bmi_colors[3], 
                                                covariate == "Obesity class 2"              ~ bmi_colors[4], 
                                                covariate == "Obesity class 3"              ~ bmi_colors[5], 
                                                TRUE ~ "darkblue"))
                    
library(svglite)
svglite(
    filename = file.path(base_dir, "results", "figures", "sev_by_infections_full_model_cox_forest_plot_only_obesity.svg"),
    width = 10,      # inches
    height = 15)       # inches

plot_colors_padded <- c(rep(NA, 2), cox_plot_df$plot_color)
obesity_1_rows    <- which(cox_plot_df$covariate == "Obesity class 1")
obesity_2_rows    <- which(cox_plot_df$covariate == "Obesity class 2")
obesity_3_rows    <- which(cox_plot_df$covariate == "Obesity class 3")

cox_plot_df %>%
    forestplot(labeltext = c("covariate", "hr_ci", "n_n_cases"),
             mean = HR, 
             upper = upper,
             lower = lower, 
             clip = c(0.8, 2.0), #xlim
             xticks = c(0.5, 1.0, 1.5, 2.0),
             xlog = FALSE,
             xlab = "Hazard ratios", 
             boxsize = 0.25, zero = 1, graph.pos = "right") |>
  fp_set_style(box = plot_colors_padded,
              line = plot_colors_padded, 
              txt_gp = fpTxtGp(label = gpar(cex = 0.7),
                                  ticks = gpar(cex = 0.6),
                                  xlab  = gpar(cex = 0.7),
                                  title = gpar(cex = 0.8))) |>
  fp_set_summary(type %in% c("header")) |> #bold the header
  fp_align_where(align = "l", cols = c("hr_ci", "n_n_cases")) |> #align columns
  fp_txt_where(rows = obesity_1_rows, cols = c("covariate", "hr_ci", "n_n_cases"), gp = gpar(col = bmi_colors[3])) |>    
  fp_txt_where(rows = obesity_2_rows, cols = c("covariate", "hr_ci", "n_n_cases"), gp = gpar(col = bmi_colors[4])) |>    
  fp_txt_where(rows = obesity_3_rows, cols = c("covariate", "hr_ci", "n_n_cases"), gp = gpar(col = bmi_colors[5])) |>    
  fp_add_header(covariate = c("", ""),
                hr_ci = c("HR(95% CI)", ""),
                n_n_cases = c("N(cases)", "")) 

dev.off()

################################################################################################################
################## GROUPING OBESITY CLASSES 1-3 TOGETHER #######################################################
################## BASE MODEL ##################################################################################
################################################################################################################

base_covars <- c("age_at_index", "gender_concept_name", "bmi_category")

# loop through the list of outcomes
outcomes_abbre <- c("sev_phary_tonsil", 
                    "sev_urinary", 
                    "sev_covid", 
                    "sev_skin", 
                    "sev_lower_res", 
                    "sev_gastro", 
                    "sev_pneumo", 
                    "sev_hiv",
                    "sev_influenza", 
                    "sev_tuberculosis",
                    "sev_bac_sepsis",
                    "sev_viral",
                    "sev_other_infections")

cox_results_by_infections_base <- data.frame()

for (outcome in outcomes_abbre){

    message(paste0("Cox fit for ", outcome))

    cox_results_each <- cox_ph_fit(cox_fit_data = surv_data_by_infections %>%
                                    mutate(bmi_category = if_else(grepl("Obesity", bmi_category, ignore.case = TRUE), "Obesity", bmi_category)),
                       covariates = base_covars,
                       outcome_var = paste0(outcome, "_censored_flag"), 
                       time_var = paste0(outcome, "_days_censored"),
                       extra_var = outcome,
                       by_infection = TRUE)
    # add results
    cox_results_by_infections_base <- rbind.data.frame(cox_results_by_infections_base, 
                                    cox_results_each %>% mutate(extra_var = outcome))}

# save results for report
cox_results_by_infections_base %>%
    rename_covariates() %>%
    filter(!covariate %in% c("age_at_index", "MALE")) %>%
    arrange(covar_levels) %>%
    write.csv(file.path(base_dir, "results", "cox_results_by_infections_base_model_obesity_combined.csv"), row.names = FALSE)

cox_results_by_infections_base <- read.csv(file.path(base_dir, "results", "cox_results_by_infections_base_model_obesity_combined.csv"))

bmi_colors <- c("black", "#1B7837",  # green
                # "#A6D96A",  # orange
                # "#F46D43",  
                "red")  

cox_plot_df <- cox_results_by_infections_base %>%
                    rename_covariates() %>%
                    filter(!covariate %in% c("age_at_index", "MALE")) %>%
                    arrange(covar_levels) %>%
                    mutate(plot_color = case_when(covariate == "Healthy weight (ref)" ~ bmi_colors[1], 
                                                covariate == "Overweight"           ~ bmi_colors[2], 
                                                covariate == "Obesity"              ~ bmi_colors[3], 
                                                TRUE ~ "darkblue"))

# Add 2 placeholder colors at the top for the header rows
plot_colors_padded <- c(rep(NA, 2), cox_plot_df$plot_color)

healthy_rows    <- which(cox_plot_df$covariate == "Healthy weight (ref)")
overweight_rows <- which(cox_plot_df$covariate == "Overweight")
obesity_rows    <- which(cox_plot_df$covariate == "Obesity")

png(
    filename = file.path(base_dir, "results", "figures", "sev_by_infections_base_model_cox_forest_plot_all_covars_obesity_combined.png"),
    width = 10,      # inches
    height = 20,       # inches
    units = "in",
    res = 300         # 300 dpi = publication quality
)

cox_plot_df %>%
    forestplot(labeltext = c("covariate", "hr_ci", "n_n_cases"),
             mean = HR, 
             upper = upper,
             lower = lower, 
             clip = c(0.8, 2.0), #xlim
             xticks = c(0.8, 1.0, 1.2, 1.4, 1.6 ),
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
  fp_txt_where(rows = obesity_rows, cols = c("covariate", "hr_ci", "n_n_cases"), gp = gpar(col = bmi_colors[3])) |> # green
  fp_add_header(covariate = c("", ""),
                hr_ci = c("HR(95% CI)", ""),
                n_n_cases = c("N(cases)", "")) 

dev.off()

# if only plot the obesity HRs
cox_plot_df <- cox_results_by_infections_base %>%
                    rename_covariates() %>%
                    filter(!covariate %in% c("age_at_index", "MALE", "Healthy weight (ref)", "Overweight")) %>%
                    mutate(plot_color = case_when(covariate == "Healthy weight (ref)" ~ bmi_colors[1], 
                                                covariate == "Overweight"           ~ bmi_colors[2], 
                                                covariate == "Obesity"              ~ bmi_colors[3], 
                                                TRUE ~ "darkblue")) %>%
                    filter(type == "results") %>%
                    mutate(covariate = case_when(extra_var == "sev_phary_tonsil" ~ "Acute pharyngitis or tonsillitis",
                                          extra_var == "sev_urinary" ~ "Urinary tract infections", 
                                          extra_var == "sev_covid" ~ "COVID-19", 
                                          extra_var == "sev_skin" ~ "Skin and soft tissue infections", 
                                          extra_var == "sev_lower_res" ~ "Lower respiratory tract infections", 
                                          extra_var == "sev_gastro" ~ "Gastrointestinal infections", 
                                          extra_var == "sev_pneumo" ~ "Pneumonia (excluding pneumonia from influenza)", 
                                          extra_var == "sev_influenza" ~ "Influenza",
                                          extra_var == "sev_tuberculosis" ~ "Tuberculosis",
                                          extra_var == "sev_bac_sepsis" ~ "Bacterial infection with sepsis",
                                          extra_var == "sev_viral" ~ "Viral Infections",
                                          extra_var == "sev_other_infections" ~ "Other Infections",
                                          extra_var == "sev_hiv" ~ "HIV"))
                    arrange(covar_levels)

svglite(
    filename = file.path(base_dir, "results", "figures", "sev_by_infections_base_model_cox_forest_plot_only_obesity_combined.svg"),
    width = 10,      # inches
    height = 8)       # inches

# Add 2 placeholder colors at the top for the header rows
plot_colors_padded <- c(rep(NA, 2), cox_plot_df$plot_color)

obesity_rows    <- which(cox_plot_df$covariate == "Obesity")

cox_plot_df %>%
    forestplot(labeltext = c("covariate", "hr_ci", "n_n_cases"),
             mean = HR, 
             upper = upper,
             lower = lower, 
             clip = c(0.8, 2.0), #xlim
             xticks = c(0.8, 1.0, 1.2, 1.4, 1.6 ),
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
  fp_txt_where(rows = obesity_rows, cols = c("covariate", "hr_ci", "n_n_cases"), gp = gpar(col = bmi_colors[3])) |>    
  fp_add_header(covariate = c("", ""),
                hr_ci = c("HR(95% CI)", ""),
                n_n_cases = c("N(cases)", "")) #|>
#   fp_set_zebra_style(zebra_colors)  

dev.off()


################################################################################################################
################## GROUPING OBESITY CLASSES 1-3 TOGETHER #######################################################
################## FULL MODEL ##################################################################################
################################################################################################################

# loop through the list of outcomes
outcomes_abbre <- c("sev_phary_tonsil", 
                    "sev_urinary", 
                    "sev_covid", 
                    "sev_skin", 
                    "sev_lower_res", 
                    "sev_gastro", 
                    "sev_pneumo", 
                    "sev_hiv",
                    "sev_influenza", 
                    "sev_tuberculosis",
                    "sev_bac_sepsis",
                    "sev_viral",
                    "sev_other_infections")

cox_results_by_infections_full <- data.frame()

for (outcome in outcomes_abbre){

    message(paste0("Cox fit for ", outcome))

    cox_results_each <- cox_ph_fit(cox_fit_data = surv_data_by_infections %>%
                            mutate(bmi_category = if_else(grepl("Obesity", bmi_category, ignore.case = TRUE), "Obesity", bmi_category)),
                       covariates = all_covars,
                       outcome_var = paste0(outcome, "_censored_flag"), 
                       time_var = paste0(outcome, "_days_censored"),
                       extra_var = outcome,
                       by_infection = TRUE)
    # add results
    cox_results_by_infections_full <- rbind.data.frame(cox_results_by_infections_full, 
                                    cox_results_each %>% mutate(extra_var = outcome))}

# save results for report
cox_results_by_infections_full %>%
    rename_covariates() %>%
    arrange(covar_levels) %>%
    write.csv(file.path(base_dir, "results", "cox_results_by_infections_full_model_obesity_combined.csv"), row.names = FALSE)

cox_results_by_infections_full <- read.csv(file.path(base_dir, "results", "cox_results_by_infections_full_model_obesity_combined.csv"))

cox_plot_df <- cox_results_by_infections_full %>%
                    rename_covariates() %>%
                    filter(type == "header" | covariate %in% c("Obesity", "Overweight", "Healthy weight (ref)")) %>%
                    arrange(covar_levels) %>%
                    mutate(plot_color = case_when(covariate == "Healthy weight (ref)" ~ bmi_colors[1], 
                                                covariate == "Overweight"           ~ bmi_colors[2], 
                                                covariate == "Obesity"              ~ bmi_colors[3], 
                                                TRUE ~ "darkblue"))



png(
    filename = file.path(base_dir, "results", "figures", "sev_by_infections_full_model_cox_forest_plot_all_covars_obesity_combined.png"),
    width = 10,      # inches
    height = 20,       # inches
    units = "in",
    res = 300         # 300 dpi = publication quality
)

# Add 2 placeholder colors at the top for the header rows
plot_colors_padded <- c(rep(NA, 2), cox_plot_df$plot_color)

healthy_rows    <- which(cox_plot_df$covariate == "Healthy weight (ref)")
overweight_rows <- which(cox_plot_df$covariate == "Overweight")
obesity_rows    <- which(cox_plot_df$covariate == "Obesity")

cox_plot_df %>%
    forestplot(labeltext = c("covariate", "hr_ci", "n_n_cases"),
             mean = HR, 
             upper = upper,
             lower = lower, 
             clip = c(0.8, 2.0), #xlim
             xticks = c(0.5, 1.0, 1.5, 2.0),
             xlog = FALSE,
             xlab = "Hazard ratios", 
             boxsize = 0.25, zero = 1, graph.pos = "right") |>
  fp_set_style(box = plot_colors_padded, #cox_plot_df$plot_color,
              line = plot_colors_padded, #cox_plot_df$plot_color,
              txt_gp = fpTxtGp(label = gpar(cex = 0.7),
                                  ticks = gpar(cex = 0.6),
                                  xlab  = gpar(cex = 0.7),
                                  title = gpar(cex = 0.8))) |>
#                  title = gpar(cex = 0.8))) |>   # header text) |>
  fp_set_summary(type %in% c("header")) |> #bold the header
  fp_align_where(align = "l", cols = c("hr_ci", "n_n_cases")) |> #align columns
  fp_txt_where(rows = overweight_rows, cols = c("covariate", "hr_ci", "n_n_cases"), gp = gpar(col = bmi_colors[2])) |> 
  fp_txt_where(rows = obesity_rows, cols = c("covariate", "hr_ci", "n_n_cases"), gp = gpar(col = bmi_colors[3])) |>    
  fp_add_header(covariate = c("", ""),
                hr_ci = c("HR(95% CI)", ""),
                n_n_cases = c("N(cases)", ""))
dev.off()


# if only plot the obesity HRs
# cox_results_by_infections_full <- read.csv(file.path(base_dir, "results", "cox_results_by_infections_full_model_obesity_combined.csv"), row.names = FALSE)

cox_plot_df <- cox_results_by_infections_full %>%
                    rename_covariates() %>%
                    filter(type == "header" | covariate %in% c("Obesity")) %>%
                    arrange(covar_levels) %>%
                    mutate(plot_color = case_when(covariate == "Healthy weight (ref)" ~ bmi_colors[1], 
                                                covariate == "Overweight"           ~ bmi_colors[2], 
                                                covariate == "Obesity"              ~ bmi_colors[3], 
                                                TRUE ~ "darkblue"))
                    

svglite(
    filename = file.path(base_dir, "results", "figures", "sev_by_infections_full_model_cox_forest_plot_only_obesity_combined.svg"),
    width = 10,      # inches
    height = 8)

plot_colors_padded <- c(rep(NA, 2), cox_plot_df$plot_color)

obesity_rows    <- which(cox_plot_df$covariate == "Obesity")

cox_plot_df %>%
    forestplot(labeltext = c("covariate", "hr_ci", "n_n_cases"),
             mean = HR, 
             upper = upper,
             lower = lower, 
             clip = c(0.8, 2.0), #xlim
             xticks = c(0.5, 1.0, 1.5, 2.0),
             xlog = FALSE,
             xlab = "Hazard ratios", 
             boxsize = 0.25, zero = 1, graph.pos = "right") |>
  fp_set_style(box = plot_colors_padded,
              line = plot_colors_padded, 
              txt_gp = fpTxtGp(label = gpar(cex = 0.7),
                                  ticks = gpar(cex = 0.6),
                                  xlab  = gpar(cex = 0.7),
                                  title = gpar(cex = 0.8))) |>
  fp_set_summary(type %in% c("header")) |> #bold the header
  fp_align_where(align = "l", cols = c("hr_ci", "n_n_cases")) |> #align columns
  fp_txt_where(rows = obesity_rows, cols = c("covariate", "hr_ci", "n_n_cases"), gp = gpar(col = bmi_colors[3])) |>    
  fp_add_header(covariate = c("", ""),
                hr_ci = c("HR(95% CI)", ""),
                n_n_cases = c("N(cases)", "")) 

dev.off()
