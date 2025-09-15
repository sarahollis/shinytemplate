agg_table <- function(
    x, 
    level = "who_region", # "country"
    reg_style = "long"
    ) {
  
  
  if (level == "who_region") {
    
    x %>% 
      group_by(country, iso3, who_region) %>% 
      filter(date == max(date, na.rm = TRUE)) %>% 
      ungroup() %>% 
      {
        if (reg_style == "long") {
          {.} %>% 
            mutate(who_region = whotools::relabel_who(who_region))
        } else {
          {.}
        }
        
      } %>% 
      select(
        country,
        who_region,
        starts_with("total"),
        last_updated = date
      )
    
  } else if (level == "country") {
    
    x %>% 
      group_by(country, iso3, adm1) %>% 
      filter(date == max(date, na.rm = TRUE)) %>% 
      ungroup() %>% 
      {
        if (reg_style == "long") {
          {.} %>% 
            mutate(who_region = whotools::relabel_who(who_region))
        } else {
          {.}
        }
        
      } %>% 
      select(
        adm1,
        country,
        starts_with("total"),
        last_updated = date
      )
  }
  
}


agg_table_gt <- function(
    x, 
    level = "who_region" # "country
    ) {
  
  if (level == "who_region") {
  
    out <- x %>% 
      arrange(desc(total_conf)) %>% 
      adorn_totals(name = "Total") %>% 
      transmute(
        Country = country,
        `WHO Region` = who_region,
        `Total Confirmed Cases` = total_conf,
        `Total Probable Cases` = total_prob,
        `Total Deaths` = total_death
      ) %>% 
      gt(groupname_col = "WHO Region", rowname_col = "Country") %>% 
      tab_header(title = "Total DISEASE X cases, by WHO region",
                 glue::glue("From 1 Jan 2022. Data as of {format(max(x$last_updated), '%d %b %Y')}")) %>% 
      whotools::theme_who_gt() %>% 
      data_color(
        columns = `Total Confirmed Cases`,
        colors = scales::col_numeric(
          palette = c("#ffeda0", "#fc4e2a"),
          domain = c(0, max(x$total_conf, na.rm = TRUE)), na.color = "white"
        )
      ) %>% 
      fmt_number(
        columns = c(contains("Cases"), contains("Deaths")),
        decimals = 0,
        use_seps = TRUE
      )
  }

  if (level == "country") {
    
    out <- x %>% 
      arrange(desc(total_conf)) %>% 
      adorn_totals(name = "Total") %>% 
      transmute(
        `Sub-national region` = adm1,
        Country = country,
        `Total Confirmed Cases` = total_conf,
        `Total Probable Cases` = total_prob,
        `Total Deaths` = total_death
      ) %>% 
      gt(groupname_col = "Country", rowname_col = "Sub-national region") %>% 
      tab_header(title = "Total DISEASE X cases, by WHO region",
                 glue::glue("From 1 Jan 2022. Data as of {format(max(x$last_updated), '%d %b %Y')}")) %>% 
      whotools::theme_who_gt() %>% 
      data_color(
        columns = `Total Confirmed Cases`,
        colors = scales::col_numeric(
          palette = c("#ffeda0", "#fc4e2a"),
          domain = c(0, max(x$total_conf, na.rm = TRUE)), na.color = "white"
        )
      ) %>% 
      fmt_number(
        columns = c(contains("Cases"), contains("Deaths")),
        decimals = 0,
        use_seps = TRUE
      )
  }
  
  return(out)
  
}

