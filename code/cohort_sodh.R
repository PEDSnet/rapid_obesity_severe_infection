#' Function to bin together adi and join to geocode data
#' 
#' @param cohort_tbl patient geocode data
#' @param adi adi mapping file
get_adi <- function(cohort_tbl,
                    adi) {
  
  adi_quintiles <- adi %>% 
    filter(!ADI_NATRANK %in% c('GQ', 'GQ-PH', 'PH', 'QDI')) %>% 
    mutate(ADI_NATRANK = as.numeric(ADI_NATRANK)) %>% 
    arrange(ADI_NATRANK) %>% 
    mutate(percent_rank = percent_rank(ADI_NATRANK),
           adi_quintiles = case_when(
             percent_rank <= 0.20 ~ "ADI Q1",
             percent_rank <= 0.40 ~ "ADI Q2",
             percent_rank <= 0.60 ~ "ADI Q3",
             percent_rank <= 0.80 ~ "ADI Q4",
             percent_rank <= 1 ~ "ADI Q5"
           )) %>% 
    mutate(ADI_NATRANK = as.character(ADI_NATRANK))
  
  adi_char <- adi %>% 
    filter(ADI_NATRANK %in% c('GQ', 'GQ-PH', 'PH', 'QDI')) %>% 
    mutate(percent_rank = NA,
           adi_quintiles = 'Not Available')
  
  adi_final <- adi_quintiles %>% 
    union_all(adi_char)
  
  adi_final %>% 
    mutate(batch = row_number()%%100) %>%
    output_tbl("adi_census_block_group_us_2022_final", chunk.fields = c('batch')) 
  
  adi_tbl <- cohort_tbl %>% 
    left_join(results_tbl("adi_census_block_group_us_2022_final") %>%
                select(fips, adi_natrank, adi_quintiles), by = c('census_block_group' = 'fips')) 
  
  return(adi_tbl)
  
}

#' Function to get SVI
#' 
#' @param geocode patient geocode data
#' @param svi svi mapping file
get_svi <- function(geocode,
                    svi) {
  
  svi_themes <- svi %>% 
    select(FIPS, RPL_THEME1, RPL_THEME2, RPL_THEME3, RPL_THEME4, RPL_THEMES) %>% 
    mutate(svi_quartiles = case_when(
             RPL_THEMES == -999 ~ "Not Available",
             RPL_THEMES <= 0.25 ~ "SVI Q1",
             RPL_THEMES <= 0.50 ~ "SVI Q2",
             RPL_THEMES <= 0.75 ~ "SVI Q3",
             RPL_THEMES <= 1 ~ "SVI Q4"
           ))
  
  svi_themes <- copy_to_new(df = svi_themes, name = 'svi_themes')
  
  geocode %>% 
    left_join(svi_themes, by = c('census_tract' = 'FIPS'))
}

#' Function to get COI
#' 
#' @param geocode patient geocode data
#' @param coi coi mapping file
get_coi <- function(geocode,
                    first_address,
                    coi_map) {
  
  coi <- coi_map %>% 
    select(geoid20, year, c5_COI_nat, r_COI_nat, z_COI_nat, c5_ED_nat, r_ED_nat, c5_HE_nat, r_HE_nat, c5_SE_nat, r_SE_nat) %>% 
    mutate(c5_COI_nat = ifelse(is.na(c5_COI_nat), "Not Available", c5_COI_nat),
           c5_ED_nat = ifelse(is.na(c5_ED_nat), "Not Available", c5_ED_nat),
           c5_HE_nat = ifelse(is.na(c5_HE_nat), "Not Available", c5_HE_nat),
           c5_SE_nat = ifelse(is.na(c5_COI_nat), "Not Available", c5_SE_nat))
  
  coi <- copy_to_new(df = coi, name = 'coi')
  
  geo <- geocode %>% 
    inner_join(select(first_address, address_id), by = 'address_id') %>%
    mutate(year = year(start_date)) %>% 
    mutate(year_coi = case_when(
      year <= 2012 ~ 2012,
      year >= 2021 ~ 2021,
      TRUE ~ year
    )) %>% 
    select(person_id, census_tract, year_coi, address_id) %>% 
    compute_new()
  
  geo %>% 
    left_join(coi, by = c('census_tract' = 'geoid20', 'year_coi' = 'year'))
  
}