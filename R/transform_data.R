transform_data <- function(df1) {
  
  df1_raw <- df1
  
  df1[is.na(df1)] <- ""
  
  df1 <- df1 %>%
    mutate(across(
      c(Scientific_name, Prev_scientific_name,
        Family_name, Prev_family_name),
      ~ .x %>%
        str_replace_all("\u00C2\u00A0", " ") %>%
        str_replace_all("\u00A0", " ") %>%
        str_replace_all("\u200B", "") %>%
        str_squish()
    ))
  
  # Date weirdness
  df1 <- df1 %>%
    mutate(across(
      c(Coll_date, Coll_date_to, Det_date, Prev_det_date),
      ~ normalize_dates(.x, date_order = "mdy",
                        allow_serial = TRUE)
    ))
  
  # Apply tribble-based field mappings
  df2 <- mapping %>%
    mutate(
      fun = purrr::map(fun, as_mapper),
      result = purrr::map2(df1_col, fun, ~ .y(df1[[.x]]))
    ) %>%
    select(df2_col, result) %>%
    deframe() %>%
    as_tibble() %>%
    mutate(.row_id = row_number())
  
  list(
    df1_raw = df1_raw,
    df1 = df1,
    df2 = df2
  )
}