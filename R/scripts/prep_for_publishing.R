### Script to download and store data ------------------------------------------

### params
is_internal <- TRUE
as_of_date <- lubridate::as_date("2023-03-27")  # if publishing RETROSPECTIVELY, change this
download_new_data <- TRUE 
time_zone <- "Europe/Berlin" # complete list here: OlsonNames()
adm_level <- "adm1" #adm0, adm1
zoom_maps <- FALSE
download_button <- FALSE

### load packages 
if (!require(here)) install.packages("here")
source(here::here("R/placeholder_whotools/helpers.R")) ### TEMP - to be replaced by {whotools} package
source(here::here("R/scripts/install_internal_pkgs.R")) # will not run if already installed - go into script to update packages!
load_pkg(tidyverse, here, janitor, lubridate, phifunc, magrittr, gt, rmarkdown, knitr, whomapper, glue, shiny,
         shinyjs, shinydashboard, shinydashboardPlus, rsconnect, htmltools, downloadthis, gtsummary, gsheet)

# load BIOCONDUCTOR packages (install if not already)
if (!require(BiocManager)) install.packages("BiocManager")
load_pkg(tidytree, phytools, ggtree, bioc = T)

# set repos options
library(BiocManager)
options(repos = BiocManager::repositories())

# load functions from repo
walk(list.files(here("R/funcs"), full.names = TRUE, pattern = ".R$"), source)
walk(list.files(here("R/placeholder_whotools"), full.names = TRUE, pattern = ".R$"), source) ### TEMP - to be replaced by {whotools} package

### download data
all_data <- download_all_data(as_of = as_of_date, agg = "V_DAY_AGG") 

# save data locally
write_path <- here::here("data", ifelse(is_internal, "internal", "external"), "report_data.rds")

# create file path, if doesn't already exist
if (!dir.exists(dirname(write_path))) {
  dir.create(dirname(write_path), recursive = TRUE)
}

# write data
write_rds(
  all_data,
  write_path
)

### run reports and publish
if (is_internal) {
  
  # render report 
  rmarkdown::render(
    here::here("outbreak_global.Rmd"), 
    params = list(
      "as_of_date" = as_of_date,
      "is_internal" = is_internal, 
      "download_new_data" = download_new_data,
      "time_zone" = time_zone,
      "adm_level" = adm_level,
      "zoom_maps" = zoom_maps,
      "download_button" = download_button
      )
    )
  
  } else {
    
  # # clear the pre-rendered cache
  # rmarkdown::shiny_prerendered_clean(here::here("outbreak_global.Rmd"))
  # 
  # # render the report
  # rmarkdown::render(
  #   here::here("outbreak_global.Rmd"), 
  #   params = list(
  #     "as_of_date" = as_of_date,
  #     "is_internal" = is_internal, 
  #     "download_new_data" = download_new_data,
  #     "time_zone" = time_zone,
  #     "adm_level" = adm_level,
  #     "zoom_maps" = zoom_maps,
  #     "download_button" = download_button
  #   )
  # )
  #
  # # define files and directories not to publish
  # files_to_ignore <- c(...)
  #
  # # if not set up, connect to who server
  # rsconnect::setAccountInfo(name = "worldhealthorg",
  #                           token = "...", ### UPDATE 
  #                           secret = "...") ### UPDATE 
}