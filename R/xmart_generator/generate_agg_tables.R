
require(tidyr)
require(dplyr)
require(stringr)
require(purrr)

generate_agg_tables <- function(x, 
                                table_name = "DAY_AGG",
                                geo_reference_name = "REF_PLACES",
                                geo_level = 0,
                                measures = c("cases", "deaths", "prob", "susp", "hosp"), 
                                internal_mode = TRUE, 
                                disaggregate_regions = TRUE) {
  
  
  
  regions <- c("EURO", "EMRO", "PAHO", "SEARO", "WPRO", "AFRO")
  
  if (disaggregate_regions) {
    agg_tables <- paste0(regions, "_", table_name)
  } else {
    agg_tables <- table_name
  }
  
  tables <- c(agg_tables, geo_reference_name, paste0(table_name, "_VALIDATED"))
  
  
  tables <- tibble(
    "code" = tables,
    "title" = tables,
    "description" = NA_character_
  )
  
  
  if (geo_level >= 1) {
    geo_levels <- c(paste0("adm", 0:geo_level)) %>% 
      str_replace("adm0", "country") 
  } else {
    geo_levels <- "country"
  }
  
  geo_levels_v <- append(geo_levels, c("iso3", "who_region"), after = 1)
  
  
  geo_level <- tibble(
    "code" = c("place", geo_levels),
    "title" = c("place", geo_levels),
    "description" = NA_character_,
    "field_type_code" = c("FOREIGN_KEY", rep("TEXT_450", length(geo_levels))),
    "fk_table_code" = c(geo_reference_name, rep(NA_character_, length(geo_levels))),
    "is_required" = c("Y", rep("N", length(geo_levels))),
    "is_primary_key" = c("Y", rep("N", length(geo_levels))),
    "is_row_title" = "N"
  )
  
  geo_level_v <- tibble(
    "code" = geo_levels_v,
    "title" = geo_levels_v,
    "description" = NA_character_,
    "field_type_code" = rep("TEXT_450", length(geo_levels_v)),
    "fk_table_code" = NA_character_,
    "is_required" = c("Y", rep("N", length(geo_levels_v) - 1)),
    "is_primary_key" = append(rep("Y", length(geo_levels)), 
                              c("N", "N"), after = 1),
    "is_row_title" = "N"
  )
  
  measures_v <- expand_grid(c("total_", "new_"), measures) %>% 
    apply(1, paste0, collapse = "")
  
  measures <- paste0("total_", measures)
  
  measures <- tibble(
    "code" = c("date_report", measures),
    "title" = c("date_report", measures),
    "description" = NA_character_,
    "field_type_code" = c("DATE_TIME", rep("INTEGER", length(measures))),
    "fk_table_code" = NA_character_,
    "is_required" = c("Y", rep("N", length(measures))),
    "is_primary_key" = c("Y", rep("N", length(measures))),
    "is_row_title" = "N"
  )
  
  measures_v <- tibble(
    "code" = c("date_report", measures_v),
    "title" = c("date_report", measures_v),
    "description" = NA_character_,
    "field_type_code" = c("DATE", rep("INTEGER", length(measures_v))),
    "fk_table_code" = NA_character_,
    "is_required" = c("Y", rep("N", length(measures_v))),
    "is_primary_key" = c("Y", rep("N", length(measures_v))),
    "is_row_title" = "N"
  )
  
  
  if (internal_mode) {
    
    internal <- tibble(
      "code" = "internal",
      "title" = "internal",
      "description" = NA_character_,
      "field_type_code" = "BOOLEAN",
      "fk_table_code" = NA_character_,
      "is_required" = "N",
      "is_primary_key" = "N",
      "is_row_title" = "N"
    )
    
  } else {
    
    internal <- NULL
    
  }
  
  fields <- bind_rows(list(geo_level, measures, internal)) %>% 
    mutate(sequence = seq(10, n() * 10, by = 10))
  
  fields_v <- bind_rows(list(geo_level_v, measures_v)) %>% 
    mutate(sequence = seq(10, n() * 10, by = 10),
           "table_code" = paste0(table_name, "_VALIDATED"))
  
  fields <- tibble("table_code" = agg_tables,
                   "base" = list(fields)) %>% 
    unnest(base) %>% 
    bind_rows(fields_v)
  
  return(list(
    "Tables" = tables,
    "Fields" = fields
  )) %>% 
    map(~rename_all(.x, str_to_upper))
  
}



# writexl::write_xlsx(generate_agg_tables(), "test.xlsx")
