

peak_table <- function(x, n_weeks = 1, top_x = 10) {
  
  
  recent_week <- floor_date(max(x$date), "week", week_start = 1)
  
  
  
  x <- x %>% 
    group_by(country,
             week = floor_date(date, "week", week_start = 1)) %>% 
    summarise(cases = sum(new_conf, na.rm = TRUE)) %>% 
    ungroup() %>% 
    group_by(country)
  
  if (n_weeks > 1) {
    
    days <- (n_weeks - 1) * 7
    # 
    # before <- ceiling(days / 2)
    # after <- floor(days / 2)
    
    x <- x %>% 
      arrange(week) %>% 
      mutate(
        peaks = slider::slide_index_dbl(
        .x = cases,
        .i = week,
        .before = days,
        .after = 0,
        .f = ~sum(., na.rm = T)
      ))
  } else {
    x <- x %>% 
      mutate(peaks = cases)
  }
  
  x %>% 
    summarise(
      case_last_week = sum(cases[week >= recent_week - weeks(n_weeks - 1)], na.rm = TRUE),
      case_total = sum(cases),
      peak = max(peaks),
      peak_date = week[peaks == max(peaks)][1],
      date = max(week),
      n_weeks = n_weeks
    ) %>% 
    ungroup() %>% 
    mutate(pct_peak = case_last_week / peak,
           peak_lab = glue::glue("{scales::comma(peak)} \\
                                 ({format(peak_date - weeks(n_weeks -1), '%d %b %Y')} - {format(peak_date + days(6), '%d %b %Y')})")) %>% 
    arrange(desc(case_last_week)) %>% 
    filter(case_last_week > 0)
  
}


peak_table_gt <- function(x) {
  
  if (x$n_weeks[1] > 1) {
    lab_last_week <- glue::glue("Cases in past {x$n_weeks[1]} weeks")
    lab_peak <- glue::glue("Peak {x$n_weeks[1]}-week cases")
    lab_pct_peak <- glue::glue("Cases in past {x$n_weeks[1]} weeks as % of peak")
  } else {
    lab_last_week <- "Cases in past week"
    lab_peak <- "Peak weekly cases"
    lab_pct_peak <- "Cases in past week cases as % of peak"
  }
  
  
  x %>%
    select(country,
           case_last_week,
           case_total,
           peak_lab,
           pct_peak) %>%
    gt() %>%
    cols_label(country = "Country",
               case_last_week = lab_last_week,
               case_total = "Total number of cases",
               peak_lab = lab_peak,
               pct_peak = lab_pct_peak) %>%
    mpx_theme_gt() %>%
    fmt_percent(
      columns = c(pct_peak), decimals = 1,
    ) %>%
    fmt_number(
      columns = c(case_total, case_last_week),
      decimals = 0, sep_mark = ","
    ) %>%
    data_color(
      columns = case_last_week,
      colors = scales::col_numeric(
        palette = c("#ffeda0", "#fc4e2a"),
        domain = c(0, max(x$case_last_week)),
        na.color = "#fc8d59"
      )
    ) %>%
    data_color(
      columns = pct_peak,
      colors = scales::col_numeric(
        palette = c("#91cf60", "#ffffbf" ,"#fc8d59"),
        domain = c(0, max(1, max(x$pct_peak))),
        na.color = "#fc8d59"
      )
    ) %>%
    tab_footnote(
      footnote = "Using international standard weeks (Monday - Sunday)",
      locations = cells_column_labels(c(case_last_week, peak_lab))
    ) %>%
    # tab_footnote(
    #   footnote = glue::glue("{format(max(x$date) - weeks(12), '%d %b %Y')} to {format(max(x$date + days(6)), '%d %b %Y')}"),
    #   locations = cells_column_labels(c(case_period))
    # ) %>%
    tab_footnote(
      footnote = glue::glue("{format(max(x$date) - weeks(max(x$n_weeks) - 1), '%d %b %Y')} to {format(max(x$date + days(6)), '%d %b %Y')}"),
      locations = cells_column_labels(case_last_week)
    )

}