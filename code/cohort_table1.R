#' Function to compute summary statistics without collecting table
continuous_vars <- c("age", "bmi")  # add your continuous vars here

summary_table_Trino <- function(continuous_vars = c("age", "bmi"), 
                                categorical_vars = c("sex", "race", "diabetes_flag"),  # add your categorical vars here
                                table_name = "analytics_dataset",
                                schema_name = config("results_schema"),
                                catalog_name = config("catalog"),
                                con = config("db_src")) {

    rslt <- list()

    table_tbl = results_tbl(table_name) %>%
                    mutate(last_visit_date = if_else(death_date < last_visit_date & !is.na(death_date), death_date, last_visit_date)) %>%    
                    mutate(last_visit_days = date_diff('day', index_date, last_visit_date)) %>%
                    mutate(follow_up_yrs = as.numeric(last_visit_days/365.25)) %>%
                    mutate(age_at_index = date_diff('year', birth_date, index_date)) %>%
                    mask_site()
                    
    full_tbl_name <- sprintf("%s.%s.%s", 
                            catalog_name, 
                            schema_name, 
                            table_name)

    # compute summary statistics for continuous variables without collecting the table
    continuous_summary <- purrr::map_dfr(continuous_vars, function(var) {
    query <- sprintf("
        SELECT
        COUNT(*)                          AS n,
        AVG(%s)                           AS mean_val,
        STDDEV(%s)                        AS sd_val,
        approx_percentile(%s, 0.5)        AS median_val,
        approx_percentile(%s, 0.25)       AS q1_val,
        approx_percentile(%s, 0.75)       AS q3_val
        FROM (
            SELECT person_id, %s,
                   ROW_NUMBER() OVER (PARTITION BY person_id ORDER BY person_id) AS rn
            FROM %s
        ) t
        WHERE rn = 1
    ", var, var, var, var, var, var, full_tbl_name)

    DBI::dbGetQuery(config("db_src"), query) %>%
        mutate(
            across(c(n, mean_val, sd_val, median_val, q1_val, q3_val), as.numeric),
            variable = var
        )
})

    # format continuous outputs
    rslt$continuous_formatted <- continuous_summary %>%
                mutate(mean_sd    = sprintf("%.1f (%.1f)", mean_val, sd_val),
                    median_iqr = sprintf("%.1f (%.1f, %.1f)", median_val, q1_val, q3_val)) %>%
                select(variable, n, mean_sd, median_iqr) %>%
                pivot_longer(cols = c(mean_sd, median_iqr), names_to = "statistic", values_to = "value") %>%
                mutate(statistic = case_when(statistic == "mean_sd" ~ "Mean (SD)",
                                            statistic == "median_iqr" ~ "Median (IQR)"))

    # compute statistics for categorical variables without collecting the table
    categorical_summary <- purrr::map_dfr(categorical_vars, function(var) {
    table_tbl %>%
        group_by(.data[[var]]) %>%
        summarise(n = n(), .groups = "drop") %>%
        collect() %>%
        mutate(
        pct = n / sum(n) * 100,
        variable = var
        ) %>%
        rename(statistic = !!var) %>%
        ungroup()
    })

    # format categorical outputs
    rslt$categorical_formatted <- categorical_summary %>%
                mutate(value = sprintf("%d (%.1f%%)", n, pct)) %>%
                select(variable, statistic, value)

    return(rslt)
}

#'
#' This file contains functions to identify cohorts in a study.  Its
#' contents, as well as the contents of any R files whose name begins
#' with "cohort_", will be automatically sourced when the request is
#' executed.
#'
#' For simpler requests, it will often be possible to do all cohort
#' manipulation in functions within this file.  For more complex
#' requests, it may be more readable to separate different cohorts or
#' operations on cohorts into logical groups in different files.
#'
get_visit_type <- function(cohort_tbl, is_Pedsnet_cdm = TRUE){
    # Inpatient visits include: Inpatient Visit (IP) & non-acute institutional visits
    # Outpatient visits include: Outpatient Visit (OP), Ambulatory Visit (AMB), Telehealth, long term care visits
    # Observation Visit, and administrative visits
    if(is_Pedsnet_cdm){
        cohort_tbl %>% mutate(visit_type = case_when(visit_concept_id %in% c(9201, 2000001532) ~ "Inpatient",
                             visit_concept_id %in% c(9202, 2000000469) ~ "Outpatient",
                             visit_concept_id %in% c(9203) ~ "Emergency Department Visit (ED)",
                             visit_concept_id %in% c(2000000048) ~ "ED to Inpatient",
                             visit_concept_id%in% c(581399, 44814711) ~ "Telehealth/Other ambulatory (not inperson) visit",
                             visit_concept_id == 42898160 ~ "Long Term Care Visit",
                             visit_concept_id == 44814710 ~ "Non-Acute Institutional",
                             visit_concept_id == 2000001593 & sql("REGEXP_LIKE(visit_source_value, '(?i)Hospital Encounter|Inpatient')") ~ "Inpatient",
                             visit_concept_id == 2000001593 ~ "Nutrition Visit",
                             visit_concept_id == 2000001591 ~ "Dialysis Visit",
                             visit_concept_id == 2000001587 ~ "Surgery Visit",
                             visit_concept_id == 2000001589 ~ "Testing and Imaging Visit",
                             visit_concept_id == 2000001592 ~ "Infusion Visit",
                             visit_concept_id %in% c(2000000088, 2000000104) ~ "Observation/Adimistrative Visit",
                             visit_concept_id == 44814649 ~ "Other", 
                             TRUE ~ "Unknown") ) %>%
                            return()
    }

}

mask_site <- function(tbl){
    tbl %>% mutate(site_masked = case_when(site == "chop" ~ "Site_1",
                                    site == "nationwide" ~ "Site_2",
                                    site == "lurie" ~ "Site_3",
                                    site == "nemours" ~ "Site_4",
                                    site == "seattle" ~ "Site_5",
                                    site == "texas" ~ "Site_6",
                                    site == "cchmc" ~ "Site_7",
                                    site == "national" ~ "Site_8",
                                    site == "colorado" ~ "Site_9",
                                    site == "stanford" ~ "Site_10",
                                    TRUE ~ site)) %>%
        return()
}