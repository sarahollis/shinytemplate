recent_perc_change <- function(x, 
                               as_of_date = NULL,
                               top_x = 10) {
  
  if (is.null(as_of_date)) {
    as_of_date <- max(x$date)
  }
  
  recent_week <- floor_date(as_of_date, "week", week_start = 1)
  
  if (!wday(max(x$date), week_start = 1) %in% c(6, 7)) {
    recent_week <- recent_week - weeks(1)
  }

  start_pc <- recent_week - weeks(5)
  mid_pc <- recent_week - weeks(2)
  start_period <- recent_week - weeks(11)
  
  x %>% 
    rename(cases = new_conf) %>% 
    # mutate(date = floor_date(date, "week", 1)) %>% 
    group_by(country, iso3) %>% 
    summarise(
      case_period = sum(cases[date >= start_period], na.rm = TRUE),
      cases_recent = sum(cases[date >= mid_pc & date < recent_week + weeks(1)], na.rm = TRUE),
      cases_previous = sum(cases[date < mid_pc & date >= start_pc], na.rm = TRUE),
      perc_change = signif(perc_change_na(cases_recent, cases_previous), 2),
      case_total = sum(cases),
      change_date = recent_week,
      date = as_of_date
    ) %>% 
    ungroup() %>% 
    left_join(
      phifunc::pull_pop_data() %>% 
        select(iso3, population),
    ) %>% 
    mutate(total_inc = round(case_total / population * 1e6, 1)) %>% 
    arrange(desc(case_period)) %>% 
    slice(1:top_x) %>% 
    left_join(
      x %>% 
        group_by(country) %>%
        filter(new_conf > 0) %>% 
        summarise(last_reported = max(date)),
      by = "country"
    ) %>% 
    mutate(last_reported = format(last_reported, "%d %b %Y"))
  
}


recent_perc_change_gt <- function(x) {
  x %>% 
    select(country,
           case_period,
           case_total,
           total_inc,
           cases_recent,
           cases_previous,
           perc_change,
           last_reported) %>% 
    gt() %>% 
    cols_label(country = "Country",
               case_period = "Cases in past twelve weeks",
               case_total = "Total number of cases",
               total_inc = "Total cases per 1M inhabitants",
               cases_recent = "Cases in past 3 weeks",
               cases_previous = "Cases in preceding 3 weeks",
               perc_change = "3 week % change in cases",
               last_reported = "Date case last reported") %>% 
    theme_who_gt() %>% 
    fmt_percent(
      columns = perc_change, decimals = 1
    ) %>% 
    fmt_number(
      columns = c(case_period, case_total, cases_recent, cases_previous),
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
    sub_missing(
      columns = perc_change,
      missing_text = "--"
    ) %>%
    tab_footnote(
      footnote = "Using international standard weeks (Monday - Sunday). Weeks are only included when complete.",
      locations = cells_column_labels(c(cases_recent, case_period, cases_previous))
    ) %>% 
    tab_footnote(
      footnote = glue::glue("{format(max(x$change_date) - weeks(11), '%d %b %Y')} to {format(max(x$change_date + days(6)), '%d %b %Y')}"),
      locations = cells_column_labels(c(case_period))
    ) %>% 
    tab_footnote(
      footnote = glue::glue("{format(max(x$change_date) - weeks(2), '%d %b %Y')} to {format(max(x$change_date) + days(6), '%d %b %Y')}"),
      locations = cells_column_labels(c(cases_recent))
    ) %>% 
    tab_footnote(
      footnote = glue::glue("{format(max(x$change_date) - weeks(5), '%d %b %Y')} to {format(max(x$change_date) - weeks(3) + days(6), '%d %b %Y')}"),
      locations = cells_column_labels(c(cases_previous))
    )
  
  
}