library(readxl)

# Clean up the infectious infection codesets

sheets_to_read <- c("infectious_diseases", "bacterial_infections", "invasive_bacterial_infections", "localised_bacterial_infections",
                        "bacterial_infections_with_seps", "bacterial_infections_without_se", "extracellular_bacterial_infecti", 
                        "intracellular_bacterial_infecti", "gram_positive_bacterial", "gram_negative_bacterial", 
                        "mycobacterial_infections", "mycoplasma_infections", "acute_bacterial_infections",
                        "chronic_bacterial_infections", "viral_infections", "acute_viral_infections", 
                        "herpes_viral_infections", "persistent_viral_infections", "parasitic_infections", 
                        "fungal_infections", "acute_infections", "chronic_infections")

available_sheets <- excel_sheets("specs/Severe-Infection-ICD10-Codeset.xlsx")
missing_sheets   <- setdiff(sheets_to_read, available_sheets)

if (length(missing_sheets) > 0) {
  warning("These sheets were not found: ", paste(missing_sheets, collapse = ", "))
}

infection_dx <- intersect(sheets_to_read, available_sheets) %>%
  setNames(., .) %>%
  lapply(read_excel, path = "specs/Severe-Infection-ICD10-Codeset.xlsx") %>%
  bind_rows(.id = "sheet_name")

# all infetious dieases 925 codes, there are some duplicates here
# only 921 unique records
# COVID-19 was missing
all_infection <- infection_dx %>% 
    filter(sheet_name %in% c("infectious_diseases")) %>% 
    # group_by(concept_code, concept_name) %>% summarise(n = n()) %>% ungroup() %>% filter(n>1)
    distinct(concept_code, concept_name, .keep_all = TRUE) %>%
    mutate(concept_code = if_else(nchar(concept_code) > 3 & (!grepl("\\*", concept_code)),
                                paste0(substr(concept_code, 1, 3), ".", substr(concept_code, 4, nchar(concept_code))),
                                concept_code)) #%>% view()

# infection type, 4 types: bacterial, viral, parasitic, fungal
infection_type <- infection_dx %>% 
    filter(sheet_name %in% c("bacterial_infections", "viral_infections", "parasitic_infections", "fungal_infections")) %>%
    mutate(concept_code = if_else(nchar(concept_code) > 3 & (!grepl("\\*", concept_code)),
                                paste0(substr(concept_code, 1, 3), ".", substr(concept_code, 4, nchar(concept_code))),
                                concept_code)) %>% 
    mutate(type = case_when(sheet_name == "bacterial_infections" ~ "Bacterial infections", 
                            sheet_name == "viral_infections" ~ "Viral infections",
                            sheet_name == "parasitic_infections" ~ "Parasitic infections",
                            sheet_name == "fungal_infections" ~ "Fungal infections")) %>%
    distinct(concept_code, concept_name, type, .keep_all = TRUE) %>%
    group_by(concept_code) %>%       
    mutate(type = paste(type, collapse = "|")) %>% ungroup() %>%
    distinct(concept_code, concept_name, .keep_all = TRUE)

# infection chronicity, 2 types: acute, chronic
infection_chronicity <- infection_dx %>%
    filter(sheet_name %in% c("acute_infections", "chronic_infections")) %>%
    mutate(chronicity = case_when(sheet_name == "acute_infections" ~ "Acute infections", 
                            sheet_name == "chronic_infections" ~ "Chronic infections")) %>%
    distinct(concept_code, concept_name, chronicity, .keep_all = TRUE) %>%
    group_by(concept_code) %>%       
    mutate(chronicity = paste(chronicity, collapse = "|")) %>% ungroup() %>%
    distinct(concept_code, concept_name, .keep_all = TRUE) %>%
    mutate(concept_code = if_else(nchar(concept_code) > 3 & (!grepl("\\*", concept_code)),
                                paste0(substr(concept_code, 1, 3), ".", substr(concept_code, 4, nchar(concept_code))),
                                concept_code)) #%>% view()

# bacteria infections
infection_bacteria <- infection_dx %>%
    filter(sheet_name %in% c("mycoplasma_infections", "gram_positive_bacterial", "gram_negative_bacterial", 
                            "bacterial_infections_with_seps", "bacterial_infections_without_se", "localised_bacterial_infections",
                            "extracellular_bacterial_infecti", "acute_bacterial_infections", "chronic_bacterial_infections", 
                            "invasive_bacterial_infections",  "intracellular_bacterial_infecti", "mycobacterial_infections")) %>%
    mutate(bac_type = case_when(sheet_name == "mycoplasma_infections" ~ "Mycoplasma infections",
                                sheet_name == "gram_positive_bacterial" ~ "Gram-positive bacterial infections",
                                sheet_name == "gram_negative_bacterial" ~ "Gram-negative bacterial infections",
                                sheet_name == "bacterial_infections_with_seps" ~ "Bacterial infections with sepsis",
                                sheet_name == "bacterial_infections_without_se" ~ "Bacterial infections without sepsis",
                                sheet_name == "localised_bacterial_infections" ~ "Localised bacterial infections",
                                sheet_name == "extracellular_bacterial_infecti" ~ "Extracellular bacterial infections",
                                sheet_name == "acute_bacterial_infections" ~ "Acute bacterial infections",
                                sheet_name == "chronic_bacterial_infections" ~ "Chronic bacterial infections",
                                sheet_name == "invasive_bacterial_infections" ~ "Invasive bacterial infections",
                                sheet_name == "intracellular_bacterial_infecti" ~ "Intracellular bacterial infections",
                                sheet_name == "mycobacterial_infections" ~ "Mycobacterial infections",
                                TRUE ~ NA)) %>%
   distinct(concept_code, concept_name, bac_type, .keep_all = TRUE) %>%
   group_by(concept_code) %>%
   mutate(bac_type = paste(bac_type, collapse = "|")) %>% ungroup() %>%
   distinct(concept_code, concept_name, .keep_all = TRUE) %>%
   mutate(concept_code = if_else(nchar(concept_code) > 3 & (!grepl("\\*", concept_code)),
                                paste0(substr(concept_code, 1, 3), ".", substr(concept_code, 4, nchar(concept_code))),
                                concept_code)) #%>% view()

# viral infections
infection_viral <- infection_dx %>%
    filter(sheet_name %in% c("acute_viral_infections", "herpes_viral_infections", "persistent_viral_infections")) %>%
    mutate(viral_type = case_when(sheet_name == "acute_viral_infections" ~ "Acute viral infections",
                                sheet_name == "herpes_viral_infections" ~ "Herpesvirus (persistent infections)",
                                sheet_name == "persistent_viral_infections" ~ "Persistent infections (other than herpesvirus)")) %>%
   distinct(concept_code, concept_name, viral_type, .keep_all = TRUE) %>%
   group_by(concept_code) %>%
   mutate(viral_type = paste(viral_type, collapse = "|")) %>% ungroup() %>%
   distinct(concept_code, concept_name, .keep_all = TRUE) %>%
   mutate(concept_code = if_else(nchar(concept_code) > 3 & (!grepl("\\*", concept_code)),
                                paste0(substr(concept_code, 1, 3), ".", substr(concept_code, 4, nchar(concept_code))),
                                concept_code)) #%>% view()

# other common infectious diseases
infection_common_1 <- vocabulary_tbl("concept") %>%
        filter(concept_code %in% c("J09", "J10", "J11")) %>%
        filter(vocabulary_id == "ICD10CM") %>% 
        mutate(common_infectious_diseases = "Influenza") %>%
        union(vocabulary_tbl("concept") %>%
                filter(sql("REGEXP_LIKE(concept_code, '(?i)J02|J03')")) %>% # i is for case-insensitive match
                filter(vocabulary_id == "ICD10CM") %>% 
                mutate(common_infectious_diseases = "Acute pharyngitis or tonsillitis")) %>%
        union(vocabulary_tbl("concept") %>%
                filter(concept_code %in% c("J12", "J13", "J14", "J15", "J16", "J17", "J18")) %>%
                filter(vocabulary_id == "ICD10CM") %>% 
                mutate(common_infectious_diseases = "Pneumonia (excluding pneumonia from influenza)")) %>%
        union(vocabulary_tbl("concept") %>%
                filter(concept_code %in% c("N10", "N13.6", "N15.1", "N30.0", "N34.0", "N39.0")) %>%
                filter(vocabulary_id == "ICD10CM") %>% 
                mutate(common_infectious_diseases = "Urinary tract infections")) %>%
        union(vocabulary_tbl("concept") %>%
                filter(concept_code %in% c("A00", "A01", "A02", "A03", "A04", "A05", "A06", "A07", "A08", "A09")) %>%
                filter(vocabulary_id == "ICD10CM") %>% 
                mutate(common_infectious_diseases = "Gastrointestinal infections")) %>%
        union(vocabulary_tbl("concept") %>%
                filter(concept_code %in% c("A46", "L00", "L01", "L02", "L03", "L04", "L05", "L06", "L07", "L08")) %>% #L07 is missing
                filter(vocabulary_id == "ICD10CM") %>% 
                mutate(common_infectious_diseases = "Skin and soft tissue infections")) %>%
        union(vocabulary_tbl("concept") %>%
                filter(concept_code %in% c("B20", "B21", "B22", "B23", "B24")) %>% #B21-24 are missing 
                filter(vocabulary_id == "ICD10CM") %>% 
                mutate(common_infectious_diseases = "HIV")) %>%
        union(vocabulary_tbl("concept") %>%
                filter(concept_code %in% c("A15", "A16", "A17", "A18", "A19", "K23.0", "K67.3", "M01.1", "M49.0", "N74.0", "N74.1")) %>%
                filter(vocabulary_id == "ICD10CM") %>% #A16, K23.0-N74.1 are missing
                mutate(common_infectious_diseases = "Tuberculosis")) %>%
        union(vocabulary_tbl("concept") %>%
                filter(concept_code %in% c("U07.1")|
                        sql("REGEXP_LIKE(concept_code, '(?i)U10')")) %>%
                filter(vocabulary_id == "ICD10CM") %>% 
                mutate(common_infectious_diseases = "COVID-19")) %>% 
        select(concept_code, concept_name, common_infectious_diseases) %>% collect()
infection_common_1 %>% distinct(common_infectious_diseases)

# this is the only group with overlapping codes
infection_common_2 <- vocabulary_tbl("concept") %>%
                filter(concept_code %in% c("J09", "J10", "J11", "J12", "J13", "J14", "J15", "J16", "J17", "J18", "J19", "J20", "J21", "J22")) %>%
                filter(vocabulary_id == "ICD10CM") %>% #J19 is missing
                mutate(common_infectious_diseases_1 = "Lower respiratory tract infections") %>%
                select(concept_code, concept_name, common_infectious_diseases_1) %>% collect()
infection_common_2 %>% view()

# some infectious disease does not have an infection type or chronicity
all_infection_dx <- all_infection %>% select(-sheet_name) %>% 
    left_join(infection_type %>% select(-sheet_name), by = c("concept_code", "concept_name")) %>%
    left_join(infection_chronicity %>% select(-sheet_name), by = c("concept_code", "concept_name")) %>%
    left_join(infection_bacteria %>% select(-sheet_name), by = c("concept_code", "concept_name")) %>%
    left_join(infection_viral %>% select(-sheet_name), by = c("concept_code", "concept_name")) 

# now expand all the *codes 
# t <- all_infection_dx %>% 
#     filter(grepl("\\*", concept_code)) %>% 
#     mutate(concept_code = gsub("\\*", "", concept_code)) %>%
#     select(concept_code) %>% pull() 
# # run this statement to generate the sql string, copy and paste it below
# paste(t, collapse = "|")

# filter(sql(paste0("REGEXP_LIKE(concept_code, '(?i)", t, "')"))) %>%
infection_dx_expanded <- vocabulary_tbl("concept") %>%
    filter(sql("REGEXP_LIKE(concept_code, '(?i)A00|A
    01|A07|A09|A15|A16|A18|A19|A27|A30|A31|A33|A34|A35|A36|A37|A38|A46|A53|A54|A55|A57|A58|A59|A60|A64|A65|A66|A67|A68|A70|A71|A78|A80|A83|A84|A85|A86|A87|A88|A89|A90|A91|A94|A95|A96|A97|A99|B04|B07|B09|B17|B18|B20|B21|B23|B24|B25|B30|B35|B36|B44|B49|B50|B51|B52|B54|B56|B57|B59|B64|B67|B72|B73|B74|B75|B76|B77|B78|B79|B80|B85|B86|B87|B89|B95|B99|G01|G03|G06|G07|H00|J04|J09|J10|J11|J12|J13|J14|J18|J21|J22|J36|J86|K02|K35|K61|L00|L01|L02|L03|L04|L05|L08|M86|N10|N45|N61|O85|O86|P38')")) %>%
    filter(vocabulary_id == "ICD10CM") %>% 
#     filter(concept_class_id != "ICD10 SubChapter") %>%
    arrange(concept_code) %>%
    select(concept_code, concept_name) %>% collect() %>%
    separate(concept_code, into = c("concept_code_prefix", "concept_code_suffix"), sep = "\\.", extra = "merge", fill = "right", remove = FALSE)

all_infection_dx <- all_infection_dx %>% 
    # mutate(replace_concept_name = case_when(grepl("\\*", concept_code) ~ TRUE, TRUE ~ FALSE)) %>%
    mutate(concept_code = gsub("\\*", "", concept_code)) %>%
    left_join(infection_dx_expanded, by = c("concept_code" = "concept_code_prefix")) %>% 
    mutate(concept_name = ifelse(!is.na(concept_name.y), concept_name.y, concept_name.x)) %>%
    mutate(concept_code = ifelse(!is.na(concept_name.y), concept_code.y, concept_code)) %>%
    select(-concept_name.x, -concept_name.y, -concept_code.y, -concept_code_suffix) 

# there are some duplicate codes from Bacterial infections without sepsis and Localised bacterial infections
duplicate_codes <- all_infection_dx %>%
        group_by(concept_code, concept_name) %>%
        summarise(n = n()) %>% ungroup() %>% filter(n>1)

duplicate_codes <- all_infection_dx %>%
        inner_join(duplicate_codes %>% select(-n), by = c("concept_code", "concept_name")) %>% 
        group_by(concept_code, concept_name) %>%
        summarise(viral_type = paste(viral_type, collapse = "|"),
                bac_type = paste(bac_type, collapse = "|"),
                chronicity = paste(chronicity, collapse = "|"),
                type = paste(type, collapse = "|")) %>% ungroup() 

all_infection_dx <- all_infection_dx %>%
                        anti_join(duplicate_codes, by = c("concept_code")) %>% 
                        union(duplicate_codes)

# add common infectious disease groups
all_infection_dx_final <- all_infection_dx %>% 
    left_join(infection_common_1 %>%
                mutate(concept_name = if_else(concept_code == "U07.1", "COVID-19", concept_name)), by = c("concept_code", "concept_name")) %>%
    left_join(infection_common_2, by = c("concept_code", "concept_name")) 

all_infection_dx_final %>%
        mutate(common_infectious_diseases = case_when(!is.na(common_infectious_diseases) & !is.na(common_infectious_diseases_1) ~ paste0(common_infectious_diseases,"|", common_infectious_diseases_1), 
                                                        !is.na(common_infectious_diseases) & is.na(common_infectious_diseases_1) ~ common_infectious_diseases, 
                                                        is.na(common_infectious_diseases) & !is.na(common_infectious_diseases_1) ~ common_infectious_diseases_1,
                                                        TRUE ~ NA)) %>% #distinct(common_infectious_diseases)
        select(-common_infectious_diseases_1) %>% 
        output_tbl("temp_all_infection_dx")

# get concept_id
all_infection_dx_final <- vocabulary_tbl("concept") %>% 
                        select(concept_id, concept_code, vocabulary_id) %>% #results_tbl("all_infection_dx_final") %>%
                        inner_join(results_tbl("temp_all_infection_dx"), copy = TRUE, by = "concept_code") %>%
                        filter(vocabulary_id == "ICD10CM") 

all_infection_dx_final %>% view()
all_infection_dx_final %>% filter(concept_code == "U07.1")
all_infection_dx_final %>% 
        mutate(vocabulary_id == "ICD10CM") %>%
        output_tbl("all_infection_dx_final")

all_infection_dx_final %>% 
        collect() %>%
        write.csv("specs/infectious_infections_dx_final.csv", row.names = FALSE)

# read.csv("specs/infectious_infections_dx_final.csv") %>%
#         mutate(vocabulary_id == "ICD10CM") %>%
#         output_tbl("all_infection_dx_final")

########## diabetes codeset #########################################
# Type 2 diabetes 
read.csv("specs/dx_diabetes.csv") %>% view()
    filter(grepl("Type 2|type II", concept_name, ignore.case = TRUE)) %>%
    write.csv("specs/dx_type_2_diabetes.csv", row.names = FALSE)

read.csv("specs/dx_type_2_diabetes.csv") %>% output_tbl("dx_type_2_diabetes")
dx_type_2_diabetes <- results_tbl("dx_type_2_diabetes") %>%
    select(-concept_id) %>%
    inner_join(vocabulary_tbl("concept") %>%
                select(concept_code, concept_id, vocabulary_id), by = c("concept_code", "vocabulary_id")) 
    
dx_type_2_diabetes %>% output_tbl("dx_type_2_diabetes_final")
dx_type_2_diabetes %>% 
        collect() %>%
        write.csv("specs/dx_type_2_diabetes_final.csv", row.names = FALSE)

# Type 1 diabetes
read.csv("specs/dx_diabetes.csv") %>% 
    filter(!grepl("type II", concept_name, ignore.case = TRUE)) %>%
    filter(grepl("Type 1|type I", concept_name, ignore.case = TRUE)) %>% 
    output_tbl("dx_type_1_diabetes")

dx_type_1_diabetes <- results_tbl("dx_type_1_diabetes") %>%
    select(-concept_id) %>%
    inner_join(vocabulary_tbl("concept") %>%
                select(concept_code, concept_id, vocabulary_id), by = c("concept_code", "vocabulary_id")) 
    
dx_type_1_diabetes %>% output_tbl("dx_type_1_diabetes_final")
dx_type_1_diabetes %>% 
        collect() %>%
        write.csv("specs/dx_type_1_diabetes_final.csv", row.names = FALSE)

########## eczema codeset #########################################
vocabulary_tbl("concept") %>%
        filter(sql("REGEXP_LIKE(concept_name, '(?i)atopic dermatitis|eczema|pompholyx')")) %>% # i is for case-insensitive match
        filter(vocabulary_id %in% c("ICD10CM")) %>% view()

########## solid-organ codeset #########################################
load_codeset("px_heart_transplant") %>% 
    mutate(type = "heart transplant") %>%
    union(load_codeset("px_kidney_transplant") %>%
        mutate(type = "kidney transplant")) %>%
    union(load_codeset("px_liver_transplant") %>%
        mutate(type = "liver transplant")) %>%
    union(load_codeset("px_lung_transplant") %>%
        mutate(type = "lung transplant")) %>%
    output_tbl("px_solid_organ_transplant")


####### malformant codeset #############################################
vocabulary_tbl("concept") %>%
        filter(sql("REGEXP_LIKE(concept_name, '(?i)metformin')")) %>% 
        filter(sql("REGEXP_LIKE(vocabulary_id, '(?i)RxNorm')")) %>% 
        write.csv("specs/rx_metformin.csv", row.names = FALSE)
