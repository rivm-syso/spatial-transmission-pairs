

tabularize_transmission_pairs_per_strata <- function(parms_regression) {
  df_tidy <- parameters_regression %>% 
    filter(analysis == "main") %>% 
    filter(model_number == 1) %>% 
    select(measure_change_date, starts_with("n_tp_after_"), starts_with("n_tp_before_")) %>% 
    # 1. Pivot all n_tp_* columns long
    pivot_longer(
      cols = starts_with("n_tp_"),
      names_to = "var",
      values_to = "value"
    ) %>%
    
    # 2. Extract before/after and the rest of the pattern
    # pattern: n_tp_(before|after)_(rest)
    mutate(
      before_after = str_extract(var, "(?<=n_tp_)(before|after)"),
      rest         = str_replace(var, "^n_tp_(before|after)_", "")
    ) %>%
    
    # 3. Split `rest` further into "dimension" (age/urb) and role (infectee/infector/absdiff) and level
    # examples:
    #   age_infectee_0_18     -> dimension = age, role = infectee, level = 0_18
    #   urb_absdiff_1234      -> dimension = urb, role = absdiff, level = 1234
    #   urb_infector_345      -> dimension = urb, role = infector, level = 345
    separate(
      rest,
      into = c("dimension", "role", "level"),
      sep = "_",
      extra = "merge",  # keep remaining pieces merged in level (e.g. 60_inf)
      fill  = "right"
    ) %>%
    
    # 4. Make a single "stratum" label if you like
    mutate(
      stratum = case_when(
        dimension == "age" & role == "infectee" ~ paste0("age_infectee_", level),
        dimension == "age" & role == "infector" ~ paste0("age_infector_", level),
        dimension == "urb" & role == "infectee" ~ paste0("urb_infectee_", level),
        dimension == "urb" & role == "infector" ~ paste0("urb_infector_", level),
        dimension == "urb" & role == "absdiff"  ~ paste0("urb_absdiff_", level),
        TRUE ~ paste(dimension, role, level, sep = "_")
      )
    ) %>%
    
    # 5. Pivot wider: we want columns for before and after
    select(measure_change_date, before_after, stratum, value) %>%
    pivot_wider(
      names_from = before_after,
      values_from = value,
      names_prefix = "n_tp_"
    ) %>%
    
    arrange(measure_change_date, stratum)
  
    return(df_tidy)
}

# write_csv2(tabularize_transmission_pairs_per_strata(parameters_regression), file = "./manuscript/tables/transmission_pairs_per_strata.csv")
