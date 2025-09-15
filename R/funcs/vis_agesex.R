vis_agesex <- function(
    ll, 
    age_breaks = c(0, 10, 18, 30, seq(40, 80, 10)), ### UPDATE, as needed
    facet_by = NULL, 
    plot_title = NULL, 
    base_size = 12, 
    return_data = FALSE, 
    col_pal = c("#f1a340", "#998ec3"), 
    censor = TRUE) {

  df <- ll %>%
    mutate(gender = str_to_title(str_trim(gender)),
           who_region_long = who_reg_longnames(who_region)) %>%
    filter(gender %in% c("Male", "Female")) %>%
    drop_na(gender, age_years) %>%
    group_by(
      gender,
      age_group = bin_numbers(age_years, breaks = age_breaks),
      across(one_of(facet_by)),
      .drop = FALSE
    ) %>%
    summarise(n = n()) %>%
    mutate(n = ifelse(gender == "Male", n * -1, n)) %>%
    ungroup()
  
  
  if (!is.null(facet_by)) {
    df <- df %>% 
      group_by(across(one_of(facet_by))) %>% 
      filter(abs(sum(n, na.rm = TRUE)) >= ifelse(censor, 50, 1)) 
  } 
  
  if (return_data) return(df)
  
  df <- df %>% 
    mutate(scale_factor = max(abs(n), na.rm = TRUE) * 0.07)
  
  out <- df %>%
    mutate(n_lab = ifelse(gender == "Male", n - scale_factor, n + scale_factor)) %>% 
    ggplot(aes(y = n, x = age_group, fill = gender)) +
    geom_col(col = 'black') +
    coord_flip() +
    geom_text(aes(y = n_lab, label = scales::comma(abs(n), accuracy = 1))) + 
    scale_y_continuous(labels = function(x) scales::comma(abs(x))) +
    scale_fill_manual(values = col_pal) +
    labs(
      x = "Age",
      y = "Number of cases",
      fill = NULL,
      title = plot_title,
      caption = glue(
        "Source: WHO\n",
        "{scales::comma(sum(abs(df$n), na.rm = TRUE))} cases with age-sex data"
      )
    ) +
    theme_who(base_size) +
    theme(legend.position = 'bottom', panel.grid.major = element_blank(),
          panel.grid.minor = element_line(colour = "darkgrey", linetype = "dotted"))
  
  if (!is.null(facet_by)) {
    out <- out +
      facet_wrap(as.formula(paste0("~", facet_by)), scales = "free_x", ncol = 1)
  } 
  
  out
  
}
