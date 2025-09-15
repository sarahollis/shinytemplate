compliance_table_internal <- function(
    agg, 
    ll,
    agg_var = total_cases, ### UPDATE, as needed
    agg_date_var = date_reported ### UPDATE, as needed
    ) {
  
    ll_agg <- ll %>%
      group_by(iso3) %>% 
      summarise(total_detailed = n(),
                ll_updated = as_date(max(date_last_updated)))
    
    
  agg %>% 
    group_by(iso3) %>% 
    filter({{ agg_date_var }} == max({{ agg_date_var }}, na.rm = TRUE)) %>% 
    ungroup() %>% 
    transmute(
      country, 
      iso3,
      who_region = relabel_who(who_region),
      {{ agg_var }},
      agg_updated = max({{ agg_date_var }}, na.rm = TRUE)
      ) %>% 
    left_join(ll_agg, by = "iso3") %>% 
    select(-iso3) %>% 
    mutate(total_detailed = replace_na(total_detailed, 0),
           perc_rep = total_detailed / {{ agg_var }}) %>% 
    arrange(desc(perc_rep), desc({{ agg_var }}))
  
  
}


compliance_table_internal_gt <- function(x, agg_var = total_cases){ ### UPDATE, as needed
  
  x %>% 
    transmute(
      Country = country,
      `WHO Region` = relabel_who(who_region),
      `Total Confirmed Cases` = {{ agg_var }},
      `Total Detailed Confirmed Cases` = total_detailed,
      `% Detailed Cases reported` = perc_rep,
      `Date of detailed data update` = replace_na(format(ll_updated, "%d %b %Y"), "-")
    ) %>% 
    gt(groupname_col = "WHO Region", rowname_col = "Country") %>% 
    tab_header(title = "DISEASE X reporting completeness", glue::glue("As of {format(x$agg_updated[1], '%d %b %Y')}")) %>% ### UPDATE, as needed
    theme_who_gt() %>% 
    fmt_percent(
      columns = `% Detailed Cases reported`,
      decimals = 1
    ) %>% 
    data_color(
      columns = `% Detailed Cases reported`,
      colors = scales::col_numeric(
        palette = rev(c("#91cf60", "#ffffbf" ,"#fc8d59")),
        domain = c(0, 1), na.color = "#91cf60"
      )
    )  %>% 
    fmt_number(
      columns = c(contains("Total")),
      decimals = 0,
      use_seps = TRUE
    ) %>% 
    tab_footnote(
      footnote = "Note that in rare cases total detailed cases may exceed total confirmed cases due to ongoing data cleaning issues", ### UPDATE, as needed
      locations = cells_column_labels(columns = `Total Detailed Confirmed Cases`)
    )
  
}
