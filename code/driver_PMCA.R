require(dplyr)
require(tibble)
require(knitr)
require(kableExtra)
require(readr)
require(table1)
require(ggplot2)
library(GGally)
require(tidyverse)
require(lubridate)
library(wesanderson)
library(cobalt)
library(jtools)
require(tableone)
require(grid)
require(gridExtra)


.run <- function(){
  
    ###### this scripts compute PMCA flags for the general cohort #############################
    ### PMCA 
    ##############################################################################
    message('Steps 1 and 2: Calculate PMCA lookup table and summary table for all sites in cohort')

    #' The specified cohort should have person_id and observation_date; a 3-year lookback from
    #' the observation date is applied
    cohort_tbl <- results_tbl("bmi_outpatient_index") %>%
    rename(observation_date = bmi_date) %>%
    select(person_id, observation_date, site)

    pmca_lookup <- produce_pmca_lookup(cohort= cohort_tbl)

    pmca_summary <- compute_pmca_summary(pmca_lookup_tbl = pmca_lookup)

    pmca_summary %>% 
        output_tbl("bmi_outpatient_index_general_pmca_summary")#, chunk.fields = c('batch'))
    
    ##############################################################################
    message('Step 3: Apply most conservative PMCA algorithm and get PMCA flags')
    pmca_category <- compute_pmca_cats_cons(pmca_summary_tbl = pmca_summary,
                                            cohort_tbl = cohort_tbl)
    
    output_tbl(pmca_category, 'bmi_outpatient_index_general_pmca_category')
    
    ##############################################################################
    message('Steps 4 and 5: Compute PMCA complex chronic/progressive/malignant and body system flags')
    
    #' Compute flags, including:
    #' progressive_ct
    #' malignancy_ct
    #' complex_chronic, chronic, non_complex_chronic
    #' n_body_systems
    pmca_all_flags_tbl <- pmca_all_flags(pmca_summary_tbl = results_tbl("bmi_outpatient_index_general_pmca_summary"),
                                        cohort_tbl = cohort_tbl,
                                        pmca_category = results_tbl("bmi_outpatient_index_general_pmca_category"))
    
    # Compute flags for any indication of each PMCA body system in the prior 3 years
    pmca_bs_flags <- flag_pmca_bs(cohort_tbl = cohort_tbl,
                                pmca_summary=results_tbl("bmi_outpatient_index_general_pmca_summary"))
    output_tbl(pmca_bs_flags, 'bmi_outpatient_index_general_pmca_bs_flags_full')
    
    # results_tbl("bmi_outpatient_index_general_pmca_bs_flags_full") %>%
    #     group_by(person_id) %>%
    #     summarise(n = n_distinct(observation_date)) %>%
    #     ungroup() %>% filter(n>1)

    ##############################################################################
    message('Define PMCA flags in your cohort')
    #' Note: the complex_chronic, non_complex_chronic, and chronic flags are oddly defined:
    #' complex_chronic: flags patients who are identified as complex AND chronic patients
    #' chronic: flags patients who are identified as chronic patients (but not complex)
    #' non_complex_chronic: flags patients who are neither "complex chronic" nor "chronic" patients
    #' (patients who do not have any indication of chronic or complex chronic disease)
    
    cohort_pmca_flags <- cohort_tbl %>%
    select('person_id','observation_date') %>% 
    left_join(pmca_all_flags_tbl %>%
                select(-site), by= c('person_id', 'observation_date')) %>%
    left_join(pmca_bs_flags, by= c('person_id', "observation_date")) %>%
    mutate(complex_chronic_flag = case_when(complex_chronic == 1L ~ 'complex_chronic',
                                            non_complex_chronic == 1L ~ 'not_chronic_or_complex_chronic',
                                            chronic == 1L ~ 'chronic',
                                            TRUE ~ 'not_chronic_or_complex_chronic')) %>%
    mutate(progressive_flag = case_when(progressive_ct > 0L ~ 'yes',
                                        TRUE ~ 'no'),
            malignancy_flag = case_when(malignancy_ct > 0L ~ 'yes',
                                        TRUE ~ 'no')) %>%
    mutate(n_body_systems=case_when(is.na(n_body_systems) ~ 0L,
                                    TRUE ~ n_body_systems)) %>%
    mutate(nbs=case_when(
        n_body_systems>=5L~"05-17 body systems",
        n_body_systems>=3L~"03-04 body systems",
        n_body_systems==2L~"02 body systems",
        n_body_systems==1L~"01 body system",
        n_body_systems==0L~"No body systems")) %>% 
    compute_new()    
    
    cohort_pmca_flags %>% 
        rename(bmi_date = observation_date) %>%
        output_tbl("bmi_outpatient_index_general_pmca_info")

}










