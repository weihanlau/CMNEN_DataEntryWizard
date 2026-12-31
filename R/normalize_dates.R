#function for dealing with messy dates and derivatives that are often encountered 
normalize_dates <- function(x, date_order = "ymd",
                            excel_origin = "1899-12-30",
                            allow_serial = FALSE) {
  
  stopifnot(date_order %in% c("ymd", "ydm", "mdy", "dmy"))
  
  x <- trimws(as.character(x))
  x[x %in% c("", "NA")] <- NA_character_
  
  parse_one <- function(v) {
    if (is.na(v)) return(NA_character_)
    
    # Remove trailing hyphen from partial dates
    # e.g. 1997-08- becomes 1997-08
    v <- sub("^(\\d{4}-\\d{1,2})-$", "\\1", v)
    
    # Year only
    if (grepl("^\\d{4}$", v)) return(v)
    
    # Year and month only
    if (grepl("^\\d{4}-\\d{1,2}$", v)) {
      p <- as.integer(strsplit(v, "-")[[1]])
      if (p[2] %in% 1:12) return(sprintf("%04d-%02d", p[1], p[2]))
      return(NA_character_)}
    
    # Excel serial numbers
    if (grepl("^\\d{5}$", v)) {
      if (!allow_serial) return(NA_character_)
      return(format(as.Date(as.numeric(v), origin = excel_origin), "%Y-%m-%d"))}
    
    # Remove midnight timestamps and standardize separators
    v <- sub("[ T]00:00:00(\\.0+)?$", "", v)
    v <- gsub("/", "-", v, fixed = TRUE)
    
    # D-MMM-YY or D-MMM-YYYY
    if (grepl("^\\d{1,2}-[A-Za-z]{3}-\\d{2,4}$", v)) {
      parsed <- lubridate::dmy(v, quiet = TRUE)
      if (is.na(parsed)) return(NA_character_)
      return(format(parsed, "%Y-%m-%d"))
    }
    
    # MMM-YY or MMM-YYYY (partial dates)
    if (grepl("^[A-Za-z]{3}-\\d{2,4}$", v)) {
      parsed <- lubridate::my(v, quiet = TRUE)
      if (is.na(parsed)) return(NA_character_)
      return(format(parsed, "%Y-%m"))
    }
    
    
    # Complete dates
    if (grepl("^\\d{1,4}-\\d{1,2}-\\d{1,4}$", v)) {
      p <- strsplit(v, "-")[[1]]
      # Recognize ISO dates in otherwise MDY datasets
      order <- if (
        date_order == "mdy" &&
        grepl("^\\d{4}-\\d{1,2}-\\d{1,2}$", v)
      ) "ymd" else date_order
      
      names(p) <- strsplit(order, "")[[1]]
      
      if (nchar(p["y"]) != 4) return(NA_character_)
      
      iso <- sprintf("%04d-%02d-%02d",
                     as.integer(p["y"]),
                     as.integer(p["m"]),
                     as.integer(p["d"]))
      
      parsed <- suppressWarnings(as.Date(iso, format = "%Y-%m-%d"))
      
      # Reject impossible dates
      if (is.na(parsed)) return(NA_character_)
      if (format(parsed, "%Y-%m-%d") != iso) return(NA_character_)
      
      return(iso)}
    
    # Unrecognized format
    NA_character_}
  
  out <- vapply(x, parse_one, character(1), USE.NAMES = FALSE)
  
  # Stop if any non-empty dates could not be interpreted
  bad <- !is.na(x) & is.na(out)
  
  if (any(bad)) {
    print(data.frame(row = which(bad), original_date = x[bad]))
    stop("Invalid or unrecognized dates. Review before proceeding.")}
  
  out}
