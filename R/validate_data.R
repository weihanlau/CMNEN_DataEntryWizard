validate_data <- function(df, expected_cols) {
  
  # Check for missing columns
  missing_cols <- setdiff(expected_cols, names(df))
  
  # Check for additional columns
  additional_cols <- setdiff(names(df), expected_cols)
  
  # Check for duplicate catalogue IDs
  duplicate_ids <- data.frame(
    Row = integer(),
    Catalogue_ID = character()
  )
  
  if ("Catalogue_ID" %in% names(df)) {
    
    ids <- trimws(as.character(df$Catalogue_ID))
    
    duplicate_rows <- which(
      !is.na(ids) &
        ids != "" &
        (duplicated(ids) | duplicated(ids, fromLast = TRUE))
    )
    
    duplicate_ids <- data.frame(
      Row = duplicate_rows,
      Catalogue_ID = ids[duplicate_rows]
    )
  }

  # Return validation results
  list(
    record_count = nrow(df),
    missing_cols = missing_cols,
    additional_cols = additional_cols,
    duplicate_ids = duplicate_ids,
    valid = length(missing_cols) == 0 &&
      length(additional_cols) == 0 &&
      nrow(duplicate_ids) == 0
  )
}
