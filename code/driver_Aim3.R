######################################################################
# Step 1: Import US Obesity data
# obesity and severe obesity prevalence estimates are independent (from non-overlapping population subgroups within the same survey), s
# tandard error propagation gives:
base_dir = "."
if(Sys.getenv("RUNNING_REPORT") == "TRUE"){
    base_dir = ".."
} 

us_obesity <- read.csv(file.path(base_dir, "data", "NHANES_obesity_prevalence_1971_2023.csv")) %>%
    filter(survey_period %in% c("2017-2018", "2021-2023")) %>%
    mutate(p_obesity_combined = p_obesity + p_severe_obesity) %>%
    mutate(se_obesity_combined = sqrt(se_obesity^2 + se_severe_obesity^2))

library(dplyr)
library(purrr)
library(tibble)

set.seed(1234)
n_sims <- 1000

######################################################################
## Step 2: Fit period-stratified Cox models to get period-specific HRs

# all_covars <- c("age_at_index", "gender_concept_name", "race_eth", 
#                     "insurance_type", "adi_quintiles", "acg_quantile", 
#                     "index_period", 
#                     "site", 
#                     "asthma_flag", "diabetes_flag", "eczema_flag", 
#                     "bmi_category")

options(rpresto.max.rows = 5000000)  # or Inf to remove the limit entirely

# read data locally 
surv_data_local <- read.csv(file.path(base_dir, "results/survival_dataset_by_infections.csv"))

# full model fits 2017-2018
cox_results_2017_2018 <- cox_ph_fit(cox_fit_data = surv_data_local %>%
                                        filter(index_period %in% c("Q1-2017", "Q2-2017", "Q3-2017", "Q4-2017", 
                                                                    "Q1-2018", "Q2-2018", "Q3-2018", "Q4-2018")) %>%
                                        mutate(bmi_category = if_else(grepl("Obesity", bmi_category, ignore.case = TRUE), "Obesity", bmi_category)),
                    covariates = all_covars,
                    outcome_var = "sev_infection_censored_flag", 
                    time_var = "sev_infection_days_censored",
                    extra_var = "All Above",
                    by_infection = FALSE,
                    index_ref = "Q1-2017") 

# full model fits 2021-2023
# take data from Aug-2021 to Aug-2023
cox_results_2021_2023 <- cox_ph_fit(cox_fit_data = surv_data_local %>%
                                        filter(index_period %in% c("Q3-2021", "Q4-2021",
                                                                    "Q1-2022", "Q2-2022", "Q3-2022", "Q4-2022",
                                                                    "Q1-2023", "Q2-2023")) %>%
                                        mutate(bmi_category = if_else(grepl("Obesity", bmi_category, ignore.case = TRUE), "Obesity", bmi_category)),
                    covariates = all_covars,
                    outcome_var = "sev_infection_censored_flag", 
                    time_var = "sev_infection_days_censored",
                    extra_var = "All Above",
                    by_infection = FALSE,
                    index_ref = "Q3-2021") 

# add the 2 set of results
cox_plot_df <- cox_results_2017_2018 %>% 
                    mutate(extra_var = "2017-2018") %>%
                    filter(covariate %in% c("Obesity", "Overweight", "Healthy weight (ref)")) %>%
                    rbind.data.frame(cox_results_2021_2023 %>% 
                                        mutate(extra_var = "2021-2023") %>%
                                        filter(covariate %in% c("Obesity", "Overweight", "Healthy weight (ref)"))) %>%
                    rename_covariates() %>%
                    arrange(covar_levels) %>%
                    mutate(plot_color = case_when(covariate == "Healthy weight (ref)" ~ "black", 
                                                covariate == "Overweight"           ~ "#1B7837",  # green
                                                covariate == "Obesity"              ~ "#E08214",  # orange
                                                TRUE ~ "darkblue"))

hr_df <- cox_plot_df %>%
    select(extra_var, covariate, hr = HR, lower, upper) %>%
    filter(covariate %in% c("Overweight", "Obesity")) %>%
    mutate(covariate = case_when(covariate == "Overweight"           ~ "overweight", 
                                 covariate == "Obesity"              ~ "obesity")) %>%
    tidyr::pivot_wider(names_from = covariate, values_from = c("hr", "lower", "upper")) %>%
    rename(period = extra_var)

######################################################################
## Step 3: Compute PAF per period

compute_paf_by_period <- function(cohort_tbl, 
                        prev_overweight, 
                        hr_overweight, 
                        prev_obesity, 
                        hr_obesity) {
    cohort_tbl <- cohort_tbl %>%
                    mutate(numerator_paf = {{prev_overweight}}*0.01 * ({{hr_overweight}} - 1) + {{prev_obesity}}*0.01 * ({{hr_obesity}} - 1)) %>%
                    mutate(denominator_paf = 1 + numerator_paf) %>%
                    mutate(paf = numerator_paf / denominator_paf) 

    return(cohort_tbl)}

paf_by_period <- as.data.frame(hr_df) %>%
                    inner_join(us_obesity, by = c("period" = "survey_period")) %>%
                    compute_paf_by_period(., 
                                prev_overweight = p_overweight, 
                                hr_overweight = hr_overweight, 
                                prev_obesity = p_obesity_combined, 
                                hr_obesity = hr_obesity)

## ---- Step 4: Helper functions for Monte Carlo draws ----

# Draw HR values from a log-normal distribution implied by the pooled HR and its 95% CI
# (standard approach: log(HR) is approximately normally distributed)
sample_hr <- function(hr, lower, upper, n) {
    log_hr    <- log(hr)
    log_se    <- (log(upper) - log(lower)) / (2 * 1.96)
    exp(rnorm(n, mean = log_hr, sd = log_se))
}

# Convert a proportion's mean + 95% CI into Beta distribution shape parameters
# (moment-matching approach), then draw from that Beta distribution.
# This keeps simulated prevalence bounded to [0,1], unlike a normal approximation.
# Draw from a Beta distribution using the mean prevalence and its standard error directly
sample_prevalence <- function(mean_p, se_p, n) {
    variance <- se_p^2
    alpha <- mean_p * ((mean_p * (1 - mean_p) / variance) - 1)
    beta  <- (1 - mean_p) * ((mean_p * (1 - mean_p) / variance) - 1)
    rbeta(n, shape1 = alpha, shape2 = beta)
}

# Levin's formula for a single binary exposure (obese vs. not obese)
compute_paf <- function(prev_overweight, hr_overweight, prev_obesity, hr_obesity) {
    numerator <- prev_overweight * (hr_overweight - 1) + prev_obesity * (hr_obesity - 1)
    denominator <- 1 + numerator
    numerator / denominator
}

## ---- Step 3: Monte Carlo simulation ----

simulate_paf_row <- function(row, n_sims) {
    hr_overweight_draws <- sample_hr(row$hr_overweight, row$lower_overweight, row$upper_overweight, n_sims)
    hr_obesity_draws    <- sample_hr(row$hr_obesity, row$lower_obesity, row$upper_obesity, n_sims)

    prev_overweight_draws <- sample_prevalence(row$p_overweight / 100, row$se_overweight / 100, n_sims)
    prev_obesity_draws    <- sample_prevalence(row$p_obesity_combined / 100, row$se_obesity_combined / 100, n_sims)

    paf_draws <- compute_paf(
        prev_overweight = prev_overweight_draws,
        hr_overweight   = hr_overweight_draws,
        prev_obesity    = prev_obesity_draws,
        hr_obesity      = hr_obesity_draws
    )

    tibble(
        period = row$period,
        sim_id = 1:n_sims,
        PAF    = paf_draws
    )
}

sim_results <- paf_by_period %>%
    mutate(se_obesity_combined = sqrt(se_obesity^2 + se_severe_obesity^2)) %>%
    split(1:nrow(.)) %>%
    map_dfr(~ simulate_paf_row(.x, n_sims = 1000))


paf_diff <- sim_results %>%
    filter(period %in% c("2017-2018", "2021-2023")) %>%
    select(period, sim_id, PAF) %>%
    tidyr::pivot_wider(names_from = period, values_from = PAF) %>%
    mutate(diff = `2017-2018` - `2021-2023`)

mean(paf_diff$diff)
