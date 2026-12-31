match_taxonomy <- function(df2, df1, EMuTaxonomy) {
  
  #normalize
  EMuTaxonomy <- EMuTaxonomy %>%
    mutate(ScientificName = tolower(trimws(ScientificName))) %>% 
    distinct(ScientificName, .keep_all = TRUE)
  
  df2 <- df2 %>%
    select(-any_of(c(
      "DetTaxonRef_tab(1).irn",
      "DetTaxonRef_tab(2).irn",
      "ClaFamily")))
  
  #get EMu IRN for current taxonomic name
  df2 <- df2 %>%
    left_join(
      EMuTaxonomy %>% select(
        ScientificName, ClaFamily,
        `DetTaxonRef_tab(1).irn` = irn),
      by = c(
        "Scientific_name" = "ScientificName"))
  
  #get EMu IRN for previous taxonomic name
  df2 <- df2 %>%
    left_join(
      EMuTaxonomy %>% select(
        ScientificName, ClaFamily,
        `DetTaxonRef_tab(2).irn` = irn),
      by = c(
        "Prev_scientific_name" = "ScientificName"))
  
  #clean unwanted columns
  df2 <- df2 %>%
    dplyr::select(-dplyr::ends_with(".y")) %>%   
    dplyr::rename_with(
      ~ gsub("\\.x$", "", .x),                  
      dplyr::ends_with(".x"))
  
  ################################################################################
  
  #create an EMu eTaxonomy import sheet for new taxa not represented in the database
  
  #get missing values (Scientific, Family pairs) for current and previous names and put them in columns ClaScientificName and ClaFamily 
  missing_pairs <- bind_rows(
    df2 %>% filter(is.na(`DetTaxonRef_tab(1).irn`), !is.na(Scientific_name)) %>%
      transmute(ClaScientificName = Scientific_name, 
                ClaFamily = Family_name),
    df2 %>% filter(is.na(`DetTaxonRef_tab(2).irn`), !is.na(Prev_scientific_name)) %>%
      transmute(ClaScientificName = Prev_scientific_name, 
                ClaFamily = Prev_family_name)
  ) %>% distinct()
  
  #add helper is_Genus column to indentify genera to be imported
  missing_pairs <- missing_pairs %>%
    mutate(Genus = word(ClaScientificName, 1),
           is_genus = !str_detect(ClaScientificName, "\\s+"))
  
  ##at this point the data frame missing_pairs looks like this: 
  #| #ClaScientificName      | ClaFamily    | Genus        | is_genus |
  #| #---------------------- | ------------ | ------------ | -------- |
  #| #cicindela formosa      | cicindelidae | cicindela    | FALSE    |
  #| #cicindela              | cicindelidae | cicindela    | TRUE     |
  #| #cicindela repanda      | cicindelidae | cicindela    | FALSE    |
  #| #ellipsoptera marginata | cicindelidae | ellipsoptera | FALSE    |
  
  #build two look-up dataframes
  
  #match family name to EMuTaxonomy$Scientific_name
  fam_lookup <- EMuTaxonomy %>%
    filter(str_detect(ScientificName, "dae$")) %>%   # keep only families
    transmute(
      ClaFamily  = ScientificName,
      Family_irn = irn) %>%
    distinct()
  
  #match genus name to EMuTaxonomy$Scientific_name
  gen_lookup <- EMuTaxonomy %>%
    transmute(Genus = ScientificName, Genus_irn = irn) %>%
    distinct()
  
  missing_pairs2 <- missing_pairs %>%
    left_join(fam_lookup, by = "ClaFamily") %>%
    left_join(gen_lookup, by = c("Genus"))
  
  ##at this point the data frame missing_pairs2 looks like this (in a Scenario where the genus Ellisoptera is a new genus and is not in EMu): 
  #| #ClaScientificName      | ClaFamily    | Genus        | is_genus | Family_irn | Genus_irn |
  #| #---------------------- | ------------ | ------------ | -------- | ---------- | --------- |
  #| #cicindela formosa      | cicindelidae | cicindela    | FALSE    | 100123     | 200456    |
  #| #cicindela              | cicindelidae | cicindela    | TRUE     | 100123     | 200456    |
  #| #cicindela repanda      | cicindelidae | cicindela    | FALSE    | 100123     | 200456    |
  #| #ellipsoptera marginata | cicindelidae | ellipsoptera | FALSE    | 100123     | NA        |
  
  #build missing genus rows for species records whose parent genus is not already present in EMu
  #this ensures RanParentRef.irn can be populated for new species records,  since genera embedded within species names are not otherwise accounted for
  
  genus_needed <- missing_pairs2 %>%
    filter(!is_genus, is.na(Genus_irn)) %>%
    distinct(Genus, .keep_all = TRUE) %>%
    transmute(
      ClaScientificName              = Genus,
      ClaScientificNameAuto          = NA_character_,
      `RanParentRef.ClaScientificName` = ClaFamily,
      `RanParentRef.irn`             = as.character(Family_irn),
      AutAuthorString = NA_character_,
      AutAuthorStringAutomatic = NA_character_, 
      NotNotes = NA_character_,
      ClaFamily = ClaFamily,
      is_genus = TRUE,
      Genus = Genus)
  
  ##at this point the data frame genus_needed looks like this:
  #| #ClaScientificName | ClaScientificNameAuto | RanParentRef.ClaScientificName | RanParentRef.irn | AutAuthorString | AutAuthorStringAutomatic | NotNotes |
  #| #----------------- | --------------------- | ------------------------------ | ---------------- | --------------- | ------------------------ | -------- |
  #| #ellipsoptera      | NA                    | cicindelidae                   | 100123           | NA              | NA                       | NA       |
  
  
  #build rows for the missing taxa themselves with RanParentRef rules
  #If name is genus-only: parent = family (use family IRN, RanParentRef.irn = Family_irn)
  #If name is species (2+ words):
  #If genus exists: parent = genus (use genus IRN, RanParentRef.irn = Genus_irn)
  #If genus missing: parent name = genus
  
  taxa_rows <- missing_pairs2 %>%
    transmute(
      ClaScientificName = ClaScientificName,
      ClaScientificNameAuto = NA_character_,
      `RanParentRef.ClaScientificName` = if_else(is_genus, ClaFamily, Genus),
      `RanParentRef.irn` = case_when(
        is_genus ~ as.character(Family_irn),
        !is_genus & !is.na(Genus_irn) ~ as.character(Genus_irn),
        TRUE ~ NA_character_),
      AutAuthorString = NA_character_,
      AutAuthorStringAutomatic = NA_character_,
      NotNotes = NA_character_,
      Genus = Genus,
      is_genus = is_genus)
  
  #at this point the data frame taxa_rows looks like this:
  #| #ClaScientificName      | ClaScientificNameAuto | RanParentRef.ClaScientificName | RanParentRef.irn | AutAuthorString | AutAuthorStringAutomatic | NotNotes | Genus        | is_genus |
  #| #---------------------- | --------------------- | ------------------------------ | ---------------- | --------------- | ------------------------ | -------- | ------------ | -------- |
  #| #cicindela formosa      | NA                    | cicindela                      | 200456           | NA              | NA                       | NA       | cicindela    | FALSE    |
  #| #cicindela              | NA                    | cicindelidae                   | 100123           | NA              | NA                       | NA       | cicindela    | TRUE     |
  #| #cicindela generosa     | NA                    | cicindela                      | 200456           | NA              | NA                       | NA       | cicindela    | FALSE    |
  #| #ellipsoptera marginata | NA                    | ellipsoptera                   | NA               | NA              | NA                       | NA       | ellipsoptera | FALSE    |
  
  
  #final table: insert genus rows "above" their species rows (within family/genus) to facilitate EMu batc import
  emu_taxonomy_import <- bind_rows(genus_needed, taxa_rows) %>%
    distinct(ClaScientificName, .keep_all = TRUE) %>%
    arrange(Genus, desc(is_genus), ClaScientificName) %>% 
    #this sorts the dataframe by Family -> Genus -> Genus first, then species -> ClaScientificName. This ensures that no species row ever references a genus not created yet
    mutate(
      name_squish = stringr::str_squish(ClaScientificName),
      n_words     = stringr::str_count(name_squish, "\\S+"),
      has_parens  = stringr::str_detect(name_squish, "[()]"),
      is_clean_trinomial = (n_words == 3) & !has_parens,
      ClaGenus = dplyr::if_else(is_genus, ClaScientificName, NA_character_),
      
      ClaSubspecies = dplyr::if_else(
        !is_genus & is_clean_trinomial,
        stringr::word(name_squish, 3),
        NA_character_),
      
      ClaSpecies = dplyr::if_else(
        !is_genus & !is_clean_trinomial,
        stringr::word(name_squish, 2),
        NA_character_),
      
      ClaScientificNameAuto = "No",
      AutAuthorStringAutomatic = "No",
      across(c(ClaScientificName, ClaGenus, `RanParentRef.ClaScientificName`),
             ~ str_replace(.x, "^([a-z])", str_to_upper))) %>% #makes the genus capitalized now that all matching-related tasks are complete in relevant columns
    
    select(ClaScientificName, 
           ClaScientificNameAuto, 
           ClaGenus, 
           ClaSpecies, 
           ClaSubspecies, 
           `RanParentRef.ClaScientificName`, 
           `RanParentRef.irn`, 
           AutAuthorString, 
           AutAuthorStringAutomatic, 
           NotNotes)
  
  
  #at this point the data frame emu_taxonomy_import looks like this:
  #| #ClaScientificName        | ClaScientificNameAuto | ClaGenus     | ClaSpecies             | ClaSubspecies | RanParentRef.ClaScientificName | RanParentRef.irn | AutAuthorString | AutAuthorStringAutomatic | NotNotes |
  #| #------------------------ |---------------------- |------------- |----------------------- |-------------- |--------------------------------|------------------|-----------------|--------------------------|----------|
  #| #cicindela                | NA                    | cicindela    | NA                     | NA            | cicindelidae                   | 100123           | NA              | NA                       | NA       |
  #| #cicindela formosa        | NA                    | NA           | cicindela formosa      | NA            | cicindela                      | 200456           | NA              | NA                       | NA       |
  #| #cicindela generosa       | NA                    | NA           | cicindela generosa     | NA            | cicindela                      | 200456           | NA              | NA                       | NA       |
  #| #llipsoptera              | NA                    | ellipsoptera | NA                     | NA            | cicindelidae                   | 100123           | NA              | NA                       | NA       |
  #| #llipsoptera marginata    | NA                    | NA           | ellipsoptera marginata | NA            | ellipsoptera                   | NA               | NA              | NA                       | NA       |
  
  
  emu_taxonomy_import <- emu_taxonomy_import %>%
    mutate(ClaCurrentlyAccepted = "Yes")
  
  ################################################################################
  
  # Check that no records were added or lost
  stopifnot(nrow(df2) == nrow(df1))
  
  # Check that each original row occurs only once
  stopifnot(!anyDuplicated(df2$.row_id))
  
  # Check that catalogue IDs remain unique
  stopifnot(!anyDuplicated(df2$CatId))
  
  return(list(
    df2 = df2,
    emu_taxonomy_import = emu_taxonomy_import
  ))
  
}