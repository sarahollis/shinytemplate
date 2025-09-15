vis_categoricals <- function(
    x, 
    var = "exposuresetting",
    pal_range = c("#f1eef6", "#045a8d"),
    plot_title = "DISEASE X cases, by exposure type", ### UPDATE, as needed
    x_label = "Number of events",
    facet_by = NULL,
    return_data = FALSE) 
{
  
  parse_vars <- function(x) { ### UPDATE, as needed
    case_when(
      x == "HOUSE" ~ "Household",
      x == "WORK" ~ "Workplace",
      x == "SCHOOL" ~ "School/nursery",
      x == "HEALTH" ~ "Healthcare",
      x == "PARTY" ~ "Party setting with sexual contact",
      x == "BAR" ~ "Party setting, no sexual contact",
      x == "LARGE" ~ "Large event, no sexual contact",
      x == "LARGECONTACT" ~ "Large event with sexual contact",
      x == "FOMITE" ~ "Contact with contaiminated material",
      x == "HAI" ~ "Healthcare-associated",
      x == "LAB" ~ "Occupational exposure (lab)",
      x == "MTCT" ~ "Mother-to-child at pregnancy or birth",
      x == "TRANSFU" ~ "Parenteral transmission (transfusion, IV drug use)",
      x == "PTP" ~ "Person-to-person",
      x == "SEX" ~ "Sexual encounter",
      x == "BISEXUAL" ~ "Bisexual",
      x == "HETERO" ~ "Heterosexual",
      x == "MSM" ~ "Men who have sex with men",
      x == "ANIMAL" ~ "Animal to human",
      x == "MSM" ~ "Men who have sex with men",
      x == "LESBIAN" ~ "Lesbian",
      x == "HETERO" ~ "Heterosexual",
      x == "BISEXUAL" ~ "Bisexual",
      grepl("^O$|OTHER", x)  ~ "Other"
    )
  }
  
  to_plot <- x %>% 
    mutate(plot_var = .data[[var]],
           who_region_long = relabel_who(who_region)) %>% 
    filter(!is.na(plot_var)) %>% 
    mutate(plot_var = ifelse(plot_var == "O", "OTHER", plot_var)) %>% 
    rowwise() %>% 
    mutate(value = list(str_split(plot_var, ";|\\s+"))) %>% 
    ungroup() %>% 
    unnest_longer(value) %>% 
    group_by(across(one_of(facet_by))) %>% 
    count(value) %>% 
    filter(!value %in% c("UNK")) %>% 
    mutate(
      val_label = parse_vars(value),
      NULL
    ) %>% 
    ungroup() %>% 
    mutate(val_label = fct_reorder(val_label, n, sum)) %>% 
    filter(!is.na(val_label))
  
  if (return_data) return(to_plot)
  
  to_plot <- to_plot %>% 
    group_by(across(one_of(facet_by))) %>% 
    filter(sum(n) >= 25) %>% 
    mutate(scale_factor = max(abs(n), na.rm = TRUE) * 0.05) %>% 
    ungroup()
  
  out <- ggplot(to_plot, aes(x = val_label, y = n, fill = n)) +
    geom_col(col = "black") +
    geom_text(aes(y = n + scale_factor, label = scales::comma(n))) +
    scale_fill_gradient(low = pal_range[1], high = pal_range[2]) +
    theme_who() + 
    theme(legend.position = "none", panel.grid.major.y = element_blank()) +
    coord_flip() +
    labs(y = x_label,
         x = NULL,
         subtitle = str_glue("Total number: {scales::comma(sum(to_plot$n, na.rm = TRUE))}"),
         title = plot_title,
         caption = "Source: WHO")
  
  if (!is.null(facet_by)) {
    out <- out +
      facet_wrap(as.formula(paste0("~", facet_by)), scales = "free_x", ncol = 1)
  } 
  
  out
  
}
