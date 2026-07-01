
#' Get locations with the start_date that's closest to the index_date (before or after),
#' Get census tract closest to the index_date in the cohort table
#' concatenate geocode_state, geocode_county, geocode_tract, geocode_block_group to create a 12-digit FIPS code
#' State (2 digits) + County (3 digits) + Tract (6 digits) + Block Group (1 digit) = 12 digits total
#' 
get_nearest_tracts <- function(loc_hist = cdm_tbl('location_history_geocodes_cleaned'),
                               #loc_fips = cdm_tbl('location_fips'),
                               cohort = cohort_tbl,
                               seed_num=421,
                               output_table_name = 'all_people_loc_'
) {
  
  set.seed(seed_num)
  
  all_people_locs <- loc_hist %>%
    inner_join(cohort, by=c('person_id'))
  
  all_people_loc_2020 <- all_people_locs %>%
    filter(census_year == 2020L) %>%
    arrange(person_id, index_date, location_history_dedup_geocodes_id) %>%
    mutate(date_diff = abs(as.numeric(date_diff('day', as.Date(start_date), as.Date(index_date))))) %>%
    #mutate(date_diff = abs(date_diff('day', as.Date(start_date), as.Date(index_date)))) %>%
    # filter(date_diff >= 0L) %>% #' only looking at records where the location start_date is on or before the index_date
    group_by(person_id, index_date) %>%
    slice_min(date_diff, n=1, with_ties=FALSE) %>%
    ungroup() %>%
    select(person_id, index_date,
           location_history_dedup_geocodes_id, start_date, end_date,
           geocode_state, geocode_county, geocode_tract, geocode_block_group, census_year, site) %>%
    mutate(start_date = as.Date(start_date),
           end_date = as.Date(end_date)) %>%
    mutate(census_block_group = paste0(geocode_state, geocode_county, geocode_tract, geocode_block_group))   # 12-digit block group
  
  output_tbl(all_people_loc_2020, paste0(output_table_name, '_2020'))
  
  all_people_loc_2010 <- all_people_locs %>%
    filter(census_year==2010L) %>%
    arrange(person_id, index_date, location_history_dedup_geocodes_id) %>%
    mutate(date_diff = abs(as.numeric(date_diff('day', as.Date(start_date), as.Date(index_date))))) %>%
    group_by(person_id, index_date) %>%
    slice_min(date_diff, n=1, with_ties=FALSE) %>%
    ungroup() %>%
    select(person_id, index_date,
           location_history_dedup_geocodes_id, start_date, end_date,
           geocode_state, geocode_county, geocode_tract, geocode_block_group, census_year, site) %>%
    mutate(start_date = as.Date(start_date),
           end_date = as.Date(end_date)) %>%
    mutate(census_block_group = paste0(geocode_state, geocode_county, geocode_tract, geocode_block_group))   # 12-digit block group
  
  output_tbl(all_people_loc_2010, paste0(output_table_name, '_2010'))
  
#   all_people_loc_2020_2010 <- results_tbl(paste0(output_table_name, '_2010')) %>%
#     anti_join(results_tbl(paste0(output_table_name, '_2020')), by=c('person_id', 'cohort', 'index_date')) %>%
#     dplyr::union(results_tbl(paste0(output_table_name, '_2020')))
  
  return() #all_people_loc_2020_2010)
  
}
