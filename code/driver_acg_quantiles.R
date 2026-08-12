# get cohort to qiwei to compute ACG
results_tbl("analytics_dataset") %>% 
    select(person_id, index_date) %>%
    mutate(acg_start_date=date_add('day', -365L, index_date),
         acg_end_date=index_date) %>%
    select(person_id, acg_start_date, acg_end_date, index_date) %>% 
    output_tbl('final_cohort_acg_input')

#' This code computes the ACG quantiles 
#' n = 4224795

acg_tbl <- results_tbl("acg_output_final_cohort_acg_input") %>% 
                mutate(index_yr = year(index_start_date)) %>%
                select(person_id, 
                        index_start_date, 
                        index_end_date,
                        acg_code, 
                        index_yr, 
                        unscaled_concurrent_risk) 
                

acg_tbl %>% distinct(index_yr)
# In order to tranform  to percentile, we need a reference distribution
# i. use the cohort dist
# ii. use PEDSnet dist
# One subtlety is that for the full PEDSnet population, ACGs are computed once for each year. 
# So there’s not one distribution, but a set of them, one per year. 
# What we can do here was to pull the table of full ACG distributions, and calculate the cutoff values for each percentile.
# once for each year (grouped by year)

#' This function passes an array of 1,001 probabilities and 
#' returns an array of 1,001 corresponding quantile values in a single pass, 
#' all computed from the unscaled_concurrent_risk column.
#' note non-users are excluded, i.e. patients with acg_code = '5200'
#' 
acgs_full_distribution<-tbl(config('db_src'), sql("select * from postgres_v61.acg.acg")) #%>%
acgs_dist_query<- paste0("CREATE TABLE ", 
                        config("results_schema"), 
    ".percentiles_by_year AS
    WITH pct AS (
      SELECT
        acg_cohort_year,
        transform(SEQUENCE(0, 1000, 1), i -> CAST(i AS DOUBLE) / 1000.0) AS probs,
        approx_percentile(
          unscaled_concurrent_risk,
          transform(SEQUENCE(0, 1000, 1), i -> CAST(i AS DOUBLE) / 1000.0)
        ) AS quantiles
      FROM postgres_v61.acg.acg
      where acg_code!='5200'
      GROUP BY acg_cohort_year
    )
    SELECT
      acg_cohort_year,
      prob,
      quantile
    FROM pct
    CROSS JOIN UNNEST(probs, quantiles) AS t(prob, quantile)")

pedsnet_acg_perc_tbl <- results_tbl('percentiles_by_year', results_tag=FALSE) %>%
                            filter(acg_cohort_year >= 2015, acg_cohort_year <= 2022) 


## ACG_DXPM score and quintile (come back to this--make output for Qiwei)
#acgs_all<-results_tbl('acg_output_cohort')
cohort_acg_output<- acg_tbl %>%
    inner_join(pedsnet_acg_perc_tbl,by=c('index_yr'='acg_cohort_year')) %>%
    mutate(abs_diff=abs(unscaled_concurrent_risk-quantile)) %>%
    group_by(person_id) %>%
    slice_min(abs_diff, with_ties=FALSE) %>% ungroup %>% 
    rename(unscaled_concurrent_risk_percentile=prob) %>%
    select(-quantile, -abs_diff) %>%
    output_tbl('final_cohort_unscaled_concurrent_risk')

# results_tbl("final_cohort_unscaled_concurrent_risk")
# who did not get a risk score
acg_tbl %>%
    left_join(results_tbl("final_cohort_unscaled_concurrent_risk") %>%
                select(-unscaled_concurrent_risk, -index_yr, -acg_code), by="person_id") %>%
    filter(is.na(unscaled_concurrent_risk_percentile)) %>%
    select(person_id, acg_code, index_yr,
        unscaled_concurrent_risk, unscaled_concurrent_risk_percentile) %>% view()
