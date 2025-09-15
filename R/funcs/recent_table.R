

recent_table <- function(x, 
                         start_date = ymd("2023-01-01"), 
                         top_x = 10) {
  
  
  recent_week <- floor_date(max(x$date), "week", week_start = 1)
  
  
  
  x %>% 
    group_by(country,
             week = floor_date(date, "week", week_start = 1)) %>% 
    summarise(cases = sum(new_conf, na.rm = TRUE)) %>% 
    ungroup() %>% 
    group_by(country) %>% 
    summarise(
      case_last_week = sum(cases[week >= recent_week], na.rm = TRUE),
      case_period = sum(cases[week >= start_date], na.rm = TRUE),
      perc_change = signif(perc_change_na(case_last_week,
                                          sum(cases[week >= recent_week - days(7) & week < recent_week], na.rm = TRUE)), 2),
      case_total = sum(cases),
      peak = max(cases),
      peak_date = week[cases == max(cases)][1],
      date = max(week)
    ) %>% 
    ungroup() %>% 
    mutate(pct_peak = case_last_week / peak,
           peak_lab = glue::glue("{scales::comma(peak)} ({format(peak_date, '%d %b %Y')})")) %>% 
    arrange(desc(case_period)) %>% 
    slice(1:top_x) %>% 
    left_join(
      x %>% 
        group_by(country) %>% 
        summarise(last_reported = max(date)),
      by = "country"
    ) %>% 
    mutate(last_reported = format(last_reported, "%d %b %Y"))
  
}


recent_table_gt <- function(x) {
  x %>% 
    select(country,
           case_period,
           case_last_week,
           perc_change,
           peak_lab,
           pct_peak,
           last_reported) %>% 
    gt() %>% 
    cols_label(country = "Country",
               case_period = "Cases in past twelve weeks",
               case_last_week = "Cases in past week",
               perc_change = "Weekly % change in cases",
               peak_lab = "Peak weekly cases",
               pct_peak = "Past weekly cases as % of peak",
               last_reported = "Date case last reported") %>% 
    outbreak_theme_gt() %>% 
    fmt_percent(
      columns = c(pct_peak, perc_change), week, decimals = 1, 
    ) %>% 
    fmt_number(
      columns = c(case_period, case_last_week),
      decimals = 0, sep_mark = ","
    ) %>% 
    data_color(
      columns = case_period,
      colors = scales::col_numeric(
        palette = c("#ffeda0", "#fc4e2a"),
        domain = c(0, max(x$case_period)),
        na.color = "#fc8d59"
      )
    ) %>% 
    data_color(
      columns = perc_change,
      colors = scales::col_numeric(
        palette = c("#91cf60", "#ffffbf" ,"#fc8d59"),
        domain = c(-1, 1),
        na.color = "#fc8d59"
      )
    ) %>% 
    tab_style(
      style = cell_fill(color = "#eeeeee"),
      locations = cells_body(
        columns = perc_change,
        rows = is.na(perc_change)
      )
    ) %>% 
    data_color(
      columns = pct_peak,
      colors = scales::col_numeric(
        palette = c("#91cf60", "#ffffbf" ,"#fc8d59"),
        domain = c(0, 1),
        na.color = "#fc8d59"
      )
    ) %>% 
    sub_missing(
      columns = perc_change,
      missing_text = "--"
    ) %>%
    tab_footnote(
      footnote = "Using international standard weeks (Monday - Sunday)",
      locations = cells_column_labels(c(case_last_week, peak_lab))
    ) %>% 
    tab_footnote(
      footnote = glue::glue("{format(max(x$date) - weeks(12), '%d %b %Y')} to {format(max(x$date + days(6)), '%d %b %Y')}"),
      locations = cells_column_labels(c(case_period))
    ) %>% 
    tab_footnote(
      footnote = glue::glue("{format(max(x$date), '%d %b %Y')} to {format(max(x$date + days(6)), '%d %b %Y')}"),
      locations = cells_column_labels(c(case_last_week))
    )
    
}