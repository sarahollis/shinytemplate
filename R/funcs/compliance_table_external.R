compliance_table_external <- function(
    agg,
    ll,
    agg_var = total_cases, ### UPDATE, as needed
    agg_date_var = date_reported ### UPDATE, as needed
    ) {
  
  ll_agg <- ll %>%
    group_by(who_region) %>% 
    summarise(total_detailed = n(),
              ll_updated = as_date(max(date_last_updated)))
  
  
  agg %>% 
    group_by(iso3) %>% 
    filter({{ agg_date_var }} == max({{ agg_date_var }}, na.rm = TRUE)) %>% 
    ungroup() %>% 
    group_by(who_region) %>% 
    summarise({{ agg_var }} := sum({{ agg_var }}, na.rm = TRUE), agg_updated = max({{ agg_date_var }}, na.rm = TRUE)) %>% 
    ungroup() %>% 
    left_join(ll_agg, by = "who_region") %>% 
    transmute(who_region,
              {{ agg_var }},
              agg_updated,
              total_detailed = replace_na(total_detailed, 0),
              perc_rep = total_detailed / {{ agg_var }}) %>% 
    arrange(desc({{ agg_var }}), desc(perc_rep))
  
}



compliance_table_external_gt <- function(x, agg_var = total_cases) { ### UPDATE, as needed
  
  x %>% 
    transmute(
      `WHO Region` = relabel_who(who_region),
      `Total Confirmed Cases` = {{ agg_var }},
      `Total Detailed Confirmed Cases` = total_detailed,
      `% Detailed Cases reported` = perc_rep
    ) %>%
    gt(rowname_col = "WHO Region") %>% 
    tab_header(title = "DISEASE X reporting completeness", glue::glue("As of {format(max(x$agg_updated, na.rm = TRUE), '%d %b %Y')}")) %>% ### UPDATE, as needed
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
