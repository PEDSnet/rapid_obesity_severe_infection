library(dplyr)
library(RPostgres)
library(dbplyr)
library(DBI)
library(RPresto)
library(lubridate)
library(tidyverse)
library(srcr)
library(argos)
library(rjson)
## Recent updates to srcr: https://atlassian.chop.edu/confluence/spaces/IN/pages/212829257/Connecting+to+trino+with+srcr+dev+version
###' This is now the prod version, which means you: 
###' a) can include the HTTR information in the same config file
###' b) need to swap allow_post_connect for allow_config_code

# source the httr configuration file for Trino
source(file.path(Sys.getenv("HOME"), "Projects", "srcr_credentials", "set_httr_config.R"))

## Start your argos session
trino_session <- argos$new('trino_session')$init_session(db_src = srcr(paths = file.path(Sys.getenv("HOME"), "Projects", "srcr_credentials", Sys.getenv("PEDSNET_TRINO_CONFIG"))),
                                                         base_dir = getwd(),
                                                         cdm_schema = 'pedsnet_dcc_v62',
                                                         vocabulary_schema = 'v62_vocabulary',
                                                         results_schema = "rapid_obesity_v62", # 'usdhub_chop_pilot_dq',
                                                         cdm = 'pedsnet',
                                                         table_case = 'lower',
                                                         results_name_tag = "", 
                                                         retain_intermediates = TRUE)

## Source your cohort files (will eventually be an argos feature)
if(Sys.getenv("RUNNING_REPORT")){
  file_list <- list.files(file.path(getwd(), "..", "code"), '^cohorts|^cohort_.+\\.R', full.names = TRUE)
  source(file.path(getwd(), "..", "code", "util_tbl_argos.R"))
} else{
  file_list <- list.files(file.path(getwd(), "code"), '^cohorts|^cohort_.+\\.R', full.names = TRUE)
  source(file.path(getwd(), "code", "util_tbl_argos.R"))
}

for (fn in file_list){
  source(fn)
}
rm(fn)

config("catalog", "iceberg") 

# set default sesstion
set_argos_default(trino_session)

## RPresto Namespace edits 
## https://atlassian.chop.edu/confluence/spaces/IN/pages/218695013/Use+New+Version+RPresto+1.4.7
.sqlCreateTableAs <-  function(con, name, sql, with = NULL, ...) {
  name <- DBI::dbQuoteIdentifier(con, name)
  DBI::SQL(paste0(
    "CREATE TABLE ", name, "\n",
    if (!is.null(with)) paste0(with, "\n"),
    "AS\n",
    sql
  ))
}

setMethod("sqlCreateTableAs", signature("PrestoConnection"), .sqlCreateTableAs)

assignInNamespace(
  ".compute_tbl_presto",
  function(x, name, temporary = FALSE, ..., cte = FALSE) {
    if (rlang::is_bare_character(x) || dbplyr::is.ident(x) || dbplyr::is.sql(x)) {
      name <- unname(name)
    }
    if (identical(cte, TRUE)) {
      if (inherits(x$lazy_query, "lazy_base_remote_query")) {
        stop(
          "No operations need to be computed. Aborting compute.",
          call. = FALSE
        )
      }
      con <- dbplyr::remote_con(x)
      # We need to speicify sql_options here so that use_presto_cte is passed to
      # db_sql_render correctly
      # (see https://github.com/tidyverse/dbplyr/issues/1394)
      sql <- dbplyr::db_sql_render(
        con = dbplyr::remote_con(x), sql = x,
        sql_options = dbplyr::sql_options(), use_presto_cte = FALSE
      )
      con@session$addCTE(name, sql, replace = TRUE)
    } else {
      sql <- dbplyr::db_sql_render(
        dbplyr::remote_con(x), x, use_presto_cte = TRUE
      )
      name <- dbplyr::db_compute(
        dbplyr::remote_con(x), name, sql, temporary = temporary, ...
      )
    }
    name
  }, ns='RPresto'
)

# connect to REDCAP API
#' Connect to REDCap databases via API tokens
# config('redcap_uri', {
#   require(rjson);
#   fromJSON(file = file.path(Sys.getenv("HOME"), "Projects", "srcr_credentials", "redcap", Sys.getenv("REDCAP_CONFIG")))$uri
# })

# config('redcap_token', {
#   require(rjson);
#   fromJSON(file = file.path(Sys.getenv("HOME"), "Projects", "srcr_credentials", "redcap", Sys.getenv("REDCAP_CONFIG")))$api_token
# })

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


  