vis_symptoms <- function(ll, plot_title = NULL, base_size = 12, return_data = FALSE) {

  labels <- c( ### UPDATE, as needed
    asy = "Asymptomatic",
    chills = "Chills",
    conj = "Conjunctivitis",
    cough = "Cough",
    diarr = "Diarrhea",
    fatigue = "Fatigue",
    fever = "Fever",
    genital = "Genital rash",
    genitedem = "Genital oedema",
    headache = "Headache",
    locallymph = "Local lymphadenopathy",
    lymph = "General lymphadenopathy",
    lymph_all = "Any lymphadenopathy",
    musc = "Muscle ache",
    oral = "Oral rash",
    other = "Other",
    proct = "Anogenital pain and/or bleeding",
    rash = "Systemic rash",
    rashlocunk = "Rash, unknown location",
    rash_all = "Any rash",
    throat = "Sore throat",
    vomit = "Vomiting"
  )

  ll %<>% 
    mutate(symp_rash_all = coalesce(!!! select(., contains("rash"))),
           symp_lymph_all = coalesce(!!! select(., contains("lymph")))) %>% 
    filter(if_any(contains("symp"), ~ .x == "YES")) %>% 
    mutate(ns = sum(!is.na(c_across(contains("symp"))))) %>% 
    group_by(country) %>% 
    filter(max(ns, na.rm = TRUE) > 1) %>% 
    ungroup()
  
  df <- ll %>%
    summarise(
      across(contains("symp"), ~ mean(replace_na(as.character(.x), "NO") == "YES"))
    ) %>% 
    pivot_longer(everything()) %>%
    transmute(
      name = str_remove(name, "symp_"),
      name = fct_reorder(labels[name], value),
      n = value * nrow(ll),
      value
    )

  if (return_data) return(df)

  n_add <- max(df$value, na.rm = TRUE) * 0.07
  
  df %>%
    ggplot(aes(name, value)) +
    geom_col(col = 'black') +
    geom_text(aes(y = value + n_add, label = scales::percent(value, 0.1))) +
    scale_x_discrete() +
    coord_flip() +
    scale_y_continuous(
      expand = expansion(mult = c(0, 0.1)),
      labels = scales::percent
    ) +
    labs(
      x = "Symptom",
      y = "Proportion of cases with reported symptom*",
      title = plot_title,
      caption = glue(
        "Source: WHO\n",
        "*{nrow(ll)} cases with at least one reported symptom from a country where at least\ntwo unique symptoms reported ",
        "used as denominator"
      )
    ) +
    theme_who(
      base_size
    ) +
    theme(legend.position = 'bottom', panel.grid.major.y = element_blank())

}
