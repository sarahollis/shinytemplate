process_case_profile <- function(x) {
  
  x %>% 
    mutate(across(everything(), ~str_replace_all(., "Unk", "UNK"))) %>% # standardize "unknowns"
    mutate(across(everything(), ~str_replace_na(., "UNK"))) # convert NAs to "unkowns"
  
  # create frequency table 
  count_df <- x %>% 
    reframe( ### UPDATE, as needed
      Yes = c(sum(stringr::str_detect(health_worker, "^Y"), na.rm = TRUE),
              sum(stringr::str_detect(travel_history, "^Y"), na.rm = TRUE),
              sum(stringr::str_detect(hospitalised, "^Y"), na.rm = TRUE),
              sum(stringr::str_detect(icu, "^Y"), na.rm = TRUE),
              sum(stringr::str_detect(outcome, "^D"), na.rm = TRUE)),
      No = c(sum(!health_worker %in% c("YES", "UNK")),
             sum(!travel_history %in% c("YES", "UNK")),
             sum(!hospitalised %in% c("YES", "UNK")),
             sum(!icu %in% c("YES", "UNK")),
             sum(!outcome %in% c("DEATH", "DEAD", "D", "UNK"))),
      `Unknown or\nMissing Value` = c(sum(health_worker == "UNK", na.rm = TRUE),
                                      sum(travel_history == "UNK", na.rm = TRUE),
                                      sum(hospitalised == "UNK", na.rm = TRUE),
                                      sum(icu == "UNK", na.rm = TRUE),
                                      sum(outcome == "UNK", na.rm = TRUE))
    )
  
  # create pct table
  pct_df <- round(prop.table(as.matrix(count_df %>% select(-`Unknown or\nMissing Value`)), margin = 1), 3)
  colnames(pct_df) <- paste(colnames(pct_df), "pct", sep = "_")
  
  ` ` <- c("Health worker",
           "Travel History",
           "Hospitalised",
           "ICU",
           "Died")
  
  # combine to create case profile table
  bind_cols(" " = ` `, count_df, pct_df)
  
}
