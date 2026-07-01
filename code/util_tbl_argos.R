# add an additional function to query data from a different schema
result_tbl_in_schema <- function(table_name, 
                                 schema_name = config("results_schema"), 
                                 session = get_argos_default(),
                                 results_tag = TRUE) {
  if (is.logical(results_tag)) {
    if (results_tag) {#use default results tag if TRUE
      table_name <- paste0(table_name, config("results_name_tag"))
    } else { # dont use any results tag
      table_name <- table_name
    }
  } else if (!is.null(results_tag)) { # use prespeficied results tag
    table_name <- paste0(table_name, results_tag)
  } 

  argos:::qual_tbl(dbplyr::in_schema(schema_name, table_name))
}


# Function to list our all tables exist in the specified schema
get_tables_in_schema <- function(con = trino_session$config("db_src"), 
                                schema = config('results_schema'),
                                catalog = config("catalog")) {
  query <- sprintf("
    SELECT table_schema, table_name
    FROM %s.information_schema.tables
    WHERE table_schema = '%s'
  ", catalog, schema)
  
  dbGetQuery(con, query) %>% return()
}

# Function to remove all temporary tables in the specified schema
# By convention, temp_table must start with "temp_"

remove_temp_tables <- function(con = config("db_src"), 
                                schema = config('results_schema'),
                                catalog = config("catalog")) {

  temp_tables <- get_tables_in_schema()
  temp_tables_names <- temp_tables %>%
                        collect() %>%
                        filter(grepl("^temp_", table_name, ignore.case = TRUE)) %>%
                        select(table_name)

  for (table in temp_tables_names$table_name){
    drop_query <- sprintf("DROP TABLE IF EXISTS %s.%s.%s", catalog, schema, table)
    dbExecute(con, drop_query)
    message(sprintf("Dropped temporary table: %s", table))
  }
}

compute_new <- function(tbl, 
                        table_name = paste0("temp_", paste(sample(letters, 12, replace = TRUE), collapse = ""))){

 # compute temporary tables with names starting with "temp_"
 tbl %>%
    argos::compute_new(table_name) %>%
    return()
                        }
