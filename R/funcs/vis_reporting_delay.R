vis_reporting_delay <- function(x, return_data = FALSE) {
  
  to_plot <- x %>% 
    transmute(
      recordid, ### UPDATE, as needed
      country,
      iso3, ### UPDATE, as needed
      who_region,
      delay_or = as.numeric(report_date - date_onset)
    ) %>% 
    filter(between(delay_or, -5, 40)) %>% ### UPDATE, as needed
    group_by(country) %>% 
    filter(sum(delay_or, na.rm = TRUE) > 0) %>% 
    ungroup()
  
  if (return_data) return(to_plot)
  
  ggplot(to_plot, aes(x = delay_or)) +
    geom_histogram(col = NA, fill = "#ccebc5", binwidth = 1) +
    theme_who() +
    geom_vline(data = tibble("median" = median(to_plot$delay_or, na.rm = TRUE)), 
               aes(xintercept = median, linetype = "median", col = "median"), size = 1) +
    geom_vline(data = tibble("IQR" = as.double(quantile(to_plot$delay_or, na.rm = TRUE, probs = c(0.25, 0.75)))), 
               aes(xintercept = IQR, linetype = "IQR", col = "IQR"), size = 1) +
    scale_x_continuous(breaks = seq(-5, 40, by = 5)) +
    scale_linetype_manual(values = c("solid", "solid"), name = NULL) +
    scale_colour_manual(values = c("median" = "#fc8d62", "IQR" = "#8da0cb"), name = NULL) +
    labs(
      x = "Delay between date of onset and\n date of report",
      y = "Number of cases",
      title = "Reporting delays - date of onset to report",
      caption = "source: WHO"
    ) +
    guides(linetype = "none") +
    theme(legend.position = "bottom") +
    scale_y_continuous(expand = expansion(mult = c(0, NA)))
  
}
