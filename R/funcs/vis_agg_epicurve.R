vis_agg_epicurve <- function(
    dat,
    start_date = NULL, 
    end_date = Sys.Date(), 
    var = new_cases, ### UPDATE, as needed
    date_var = date_reported, ### UPDATE, as needed
    by_week = FALSE,
    plot_title = NULL,
    fill_by = "who_region_long", 
    facet_by = NULL,
    free_y = TRUE,
    col_pal = whotools::who_palette("qual1"),
    facet_cols = 2,
    return_data = FALSE) 
{
  
  if (is.null(dat)) return(NULL)
  if (!is.null(facet_by)) {
    if (facet_by == "none") facet_by <- NULL
  }
  
  
  if (is.null(start_date)) {
    start_date <- min(dat %>% filter({{ var }} != 0) %>%  pull({{ date_var }}))
  }
  
  
  dat <- dat %>%
    mutate(who_region_long = whotools::relabel_who(who_region)) %>%
    filter(between({{ date_var }}, start_date, end_date)) %>%
    ungroup()


  if (nrow(dat) == 0) return(NULL)
  
  
  dat <- dat %>% 
    group_by(who_region, {{ date_var }}, who_region_long, across(any_of(fill_by)), across(any_of(facet_by))) %>% 
    summarise(across(contains("new"), \(x) sum(x, na.rm = TRUE)),
              across(contains("total"), \(x) max(x, na.rm = TRUE))) %>% 
    ungroup()
  
  
  if (by_week) {
    dat <- dat %>%
      mutate({{ date_var }} := floor_date({{ date_var }}, "week", week_start = 1)) %>% 
      group_by(who_region, {{ date_var }}, who_region_long, across(any_of(fill_by)), across(any_of(facet_by))) %>% 
      summarise(across(contains("new"), \(x) sum(x, na.rm = TRUE)),
                across(contains("total"), \(x) max(x, na.rm = TRUE))) %>% 
      ungroup()
  }
  
  
  if (return_data) return(dat)
  
  
  var_type <- dat %>% select({{ var }}) %>% names()
  
  
  dat <- dat %>%
    rename(var = {{ var }}, date = {{ date_var }})

  
  xmin <- max(start_date, min(dat$date))
  
  
  lower_exp <- 0.05
  if (start_date > xmin) {
    xmin <- start_date - 1
    lower_exp <- c(0, 0.05)
  }
  
  
  date_range = max(dat$date) - xmin
  
  
  if (date_range >= 6) {
    dbs <- paste0(floor(date_range / 6), " days")
  } else {
    dbs <- "1 day"
  }
  
  
  ylims <- c(0, NA)
  
  
  max_n <- max(dat$var, na.rm = TRUE)
  if (max_n < 5) {
    ylims = c(0, 5)
  }
  
  
  out <- ggplot(dat, aes(x = date, y = var, fill = .data[[fill_by]])) +
    geom_col(
      col = ifelse(by_week, "black", NA),
      linewidth = 0.5,
      width = ifelse(by_week, 7, 1)
      ) + 
    scale_x_date(
      date_labels = "%d %b\n%Y",
      date_breaks = dbs,
      limits = c(xmin, NA), expand = expansion(mult = lower_exp)) +
    scale_y_continuous(
      expand = expansion(mult = c(0.02, NA)),
      labels = scales::comma_format(),
      limits = ylims
      ) +
    scale_fill_manual(values = col_pal) +
    expand_limits(y = 5) +
    labs(
      x = ifelse(by_week, "Week of reporting", "Date of reporting"),
      y = glue::glue("Number of {ifelse(str_detect(var_type, 'death'), 'deaths', 'cases')}"), ### UPDATE, as needed
      fill = NULL,
      title = plot_title,
      subtitle = str_glue("data as of {format(max(dat$date), '%d %b %Y')}"),
      caption = "Source: WHO"
    ) +
    whotools::theme_who() +
    theme(legend.position = "bottom", plot.margin = unit(c(0.2, 1, 0.2, 0.2), units = "cm"))
  
  
  if (!is.null(facet_by)) {
    out <- out +
      facet_wrap(
        as.formula(paste0("~", facet_by)),
        scales = ifelse(free_y, "free_y", "fixed"),
        ncol = facet_cols
        )
  }
  
  
  if (fill_by == "who_region_long") {
    out <- out +
      guides(fill = guide_legend(nrow = 2, byrow = TRUE))
  }
  
  out 

}
