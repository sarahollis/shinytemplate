vis_ll_epicurve <- function(
    dat,
    start_date = NULL, ### UPDATE, as needed
    end_date = Sys.Date(),
    date_vars = c("date_onset", "date_diagnosis", "date_report", "report_date"), ### UPDATE, as needed (MUST order sequentially)
    by_week = FALSE,
    plot_title = NULL, 
    fill_by = "who_region_long", 
    facet_by = NULL,
    free_y = TRUE,
    proportions = FALSE,
    clustered = FALSE,
    col_pal = whotools::who_palette("qual1"),
    facet_cols = 2,
    return_data = FALSE)
{
  
  if (is.null(dat)) return(NULL)
  if (!is.null(facet_by)) {
    if (facet_by == "none") facet_by <- NULL
  }
  
  
  if (length(date_vars) == 0) {
    return("At least one 'date' type variable must be passed to the 'date_vars' argument")
  } else {
    dat <- dat %>% 
      select(any_of(date_vars)) %>% 
      mutate(date = coalesce(!!!.), date_type = NA) %>% 
      select(date,date_type) %>% 
      cbind(dat, .)
    
    for (i in 1:length(date_vars)) {
      if (!date_vars[i] %in% colnames(dat)) next
      dat <- dat %>% 
        mutate(date_type = ifelse(is.na(date_type) & dat$date == .data[[date_vars[i]]], date_vars[i], date_type))
    }
    
    dat <- dat %>% 
      mutate(
        date_type = str_replace(date_type, "date", ""),
        date_type = str_replace(date_type, "_", ""),
        date_type = str_to_title(date_type)
        )
  }
  

  if (is.null(start_date)) {
    start_date <- min(dat$date)
  }
  
  
  dat <- dat %>%
    mutate(who_region_long = relabel_who(who_region)) %>%
    filter(between(date, start_date, end_date)) %>%
    ungroup()
  
  
  if (nrow(dat) == 0) return(NULL)
  
  
  dat <- dat %>% 
    filter_for_epicurve(fill_by) %>% 
    filter_for_epicurve(facet_by) %>% 
    mutate(gender = str_to_title(str_trim(gender)),
           age_years = cut(age_years, 
                           breaks = c(0, 18, 45, 65, Inf), ### UPDATE, as needed
                           labels = c("0-17", "18-44", "45-64", "65+"), ### UPDATE, as needed
                           include.lowest = TRUE),
           age_years = factor(age_years, levels = c("0-17", "18-44", "45-64", "65+")), ### UPDATE, as needed
           who_region_long = relabel_who(who_region)) %>% 
    mutate(date_type = fct_relevel(date_type, "Onset", after = Inf))
  
  
  if (by_week) {
    dat <- dat %>%
      mutate(date = floor_date(date, "week", week_start = 1))
  }
  

  if (return_data) return(dat)
  
  
  xmin <- min(start_date, min(dat$date))
  
  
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
  
  
  if (!proportions) {
    max_n <- max(table(dat$date))
    if (max_n < 5) {
      ylims = c(0, 5)
    }
  }
  
  
  out <- ggplot(dat, aes(x = date, fill = .data[[fill_by]])) +
    geom_bar(
      col = "black", 
      linewidth = 0.1, 
      width = ifelse(by_week, 7, 1), 
      position = case_when(
        clustered == TRUE ~ "dodge", 
        proportions == TRUE ~ "fill", 
        TRUE ~ "stack"
        )
      ) +
    scale_x_date(
      expand = expansion(mult = c(0.02, 0.02)),
      date_labels = "%d %b\n%Y", 
      date_breaks = dbs, 
      limits = c(xmin, NA)
      ) +
    scale_y_continuous(
      expand = expansion(mult = c(0.02, NA)), 
      limits = ylims, 
      labels = ifelse(proportions == TRUE, scales::percent_format(), scales::label_comma())) +
    scale_fill_manual(values = col_pal) + 
    expand_limits(y = 5) +
    labs(
      x = ifelse(
        by_week, 
        "Week of symptom onset (or reporting, if missing)", ### UPDATE, as needed
        "Date of symptom onset (or reporting, if missing)" ### UPDATE, as needed
        ),
      y = ifelse(proportions, "Percentage of cases", "Number of cases"),
      fill = NULL,
      title = plot_title,
      subtitle = str_glue("data as of {format(max(dat$date_last_updated), '%d %b %Y')}"),
      caption = "Source: WHO"
    ) +
    theme_who() +
    theme(legend.position = "bottom", plot.margin = unit(c(0.2, 1, 0.2, 0.2), units = "cm"))
  
  
  if (!is.null(facet_by)) {
    out <- out +
      facet_wrap(as.formula(paste0("~", facet_by)), 
                 scales = ifelse(free_y, "free_y", "fixed"),
                 ncol = facet_cols) 
    
  }
  
  out 
  
}


filter_for_epicurve <- function(x, filter_str = NULL, include_unk = FALSE) {
  if (!is.null(filter_str)) {
    if (filter_str %in% colnames(x)) {
      x <- x %>% 
        filter(!is.na(.data[[filter_str]]))
      if (!include_unk) {
        x <- x %>% 
          filter(!grepl("^UNK", .data[[filter_str]], ignore.case = TRUE))
      }
    }
  }
  x
}
