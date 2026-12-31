#mapping tribble
mapping <- tibble::tribble(
  
  ~df1_col, ~df2_col, ~fun,
  
  ##### Catalogue-related fields   #####
  "Catalogue_ID", "CatId", ~(trimws(.x)),
  "Other_catNumber", "CatOtherNumberValue_tab", ~(trimws(.x)), 
  "Other_catNumber_type", "CatOtherNumberType_tab", ~(trimws(.x)), 
  "Acquisition_number", "AccAccessionLotRef.AcqAcquisitionIdentifier", ~(trimws(.x)),
  "Collection_code", "CatPrefix", ~(trimws(.x)), 
  "Collection_code", "CatCollection", ~(dplyr::case_when(.x=="CMNA"~"Annelid", 
                                                         .x=="CMNC"~"Crustacea", 
                                                         .x=="CMNFA"~"Faunal Assemblage", 
                                                         .x=="CMNI"~"General Invertebrate", 
                                                         .x=="CMNML"~"Mollusc", 
                                                         .x=="CMNPA"~"Parasite",
                                                         .x=="CMNEN"~"Insect",
                                                         TRUE~NA_character_)), 
  "Specimen_notes", "Catalogue_notes", ~(trimws(.x)), 
  "Determiner", "DetDeterminerRef_nesttab(1:1)", ~(tolower(trimws(.x))),
  "Determiner2", "DetDeterminerRef_nesttab(1:2)", ~(tolower(trimws(.x))),
  "Prev_determiner", "DetDeterminerRef_nesttab(2:1)", ~(tolower(trimws(.x))),
  "Prev_determiner2", "DetDeterminerRef_nesttab(2:2)", ~(tolower(trimws(.x))),
  "Type_status", "DetTypeStatus_tab", ~(trimws(.x)), 
  "Family_name", "Family_name", ~(tolower(trimws(.x))), 
  "Scientific_name", "Scientific_name", ~(tolower(trimws(.x))), 
  "Verbatim_name", "DetVerbatim_tab.1",  ~(trimws(.x)),
  "Prev_family_name", "Prev_family_name", ~(tolower(trimws(.x))), 
  "Prev_scientific_name", "Prev_scientific_name", ~(tolower(trimws(.x))), 
  "Name_notes", "DetNameNotes_tab(1)", ~(trimws(.x)),
  "Prev_name_notes", "DetNameNotes_tab(2)", ~(trimws(.x)),
  "Det_date", "DetDate0(1)", ~(trimws(.x)),
  "Prev_det_date", "DetDate0(2)", ~(trimws(.x)),
  "Count", "PreTotalSpecimenCount", ~(ifelse(.x == 0 | is.na(.x), NA, .x)),
  "Sex", "PreSex_tab", ~(trimws(.x)), 
  "Specimen_nature", "PreSpecimenNature_tab", ~(trimws(.x)), #~(trimws(dplyr::case_when(.x=="dry"~"dry", 
  #.x=="ethanol"~"fluid", 
  #.x=="formalin"~"fluid", 
  #.x=="slide"~"slide", 
  #.x=="pinned"~"pinned",
  #.x==""~"", 
  #TRUE~NA_character_))),
  
  
  ##### Site-related fields   #####
  "Country", "LocLocalityValue_tab(1)", ~(trimws(.x)),
  "Province_State", "Province__State", ~(trimws(.x)),
  "County_Region", "County__Region", ~(trimws(.x)),
  "Location", "LocPreciseLocation", ~(trimws(.x)),
  
  # DMS-ish (° ' " or NSEW)
  "Lat",  "LatLatitude_nesttab(1:1)",  ~{x<-trimws(as.character(.x)); ifelse(stringr::str_detect(x,"[°'\"]|[NSWE]") & x!="", x, "")},
  "Lon",  "LatLongitude_nesttab(1:1)",  ~{x<-trimws(as.character(.x)); ifelse(stringr::str_detect(x,"[°'\"]|[NSWE]") & x!="", x, "")},
  "Lat2", "LatLatitude_nesttab(1:2)",  ~{x<-trimws(as.character(.x)); ifelse(stringr::str_detect(x,"[°'\"]|[NSWE]") & x!="", x, "")},
  "Lon2", "LatLongitude_nesttab(1:2)",  ~{x<-trimws(as.character(.x)); ifelse(stringr::str_detect(x,"[°'\"]|[NSWE]") & x!="", x, "")},
  
  # Decimal-ish (numeric, no ° ' " or NSEW)
  "Lat",  "LatLatitudeDecimal_nesttab(1:1)", ~{x<-trimws(as.character(.x)); ifelse(!stringr::str_detect(x,"[°'\"]|[NSWE]") & stringr::str_detect(x,"^[-+]?\\d+(\\.\\d+)?$") & x!="", x, "")},
  "Lon",  "LatLongitudeDecimal_nesttab(1:1)", ~{x<-trimws(as.character(.x)); ifelse(!stringr::str_detect(x,"[°'\"]|[NSWE]") & stringr::str_detect(x,"^[-+]?\\d+(\\.\\d+)?$") & x!="", x, "")},
  "Lat2", "LatLatitudeDecimal_nesttab(1:2)", ~{x<-trimws(as.character(.x)); ifelse(!stringr::str_detect(x,"[°'\"]|[NSWE]") & stringr::str_detect(x,"^[-+]?\\d+(\\.\\d+)?$") & x!="", x, "")},
  "Lon2", "LatLongitudeDecimal_nesttab(1:2)", ~{x<-trimws(as.character(.x)); ifelse(!stringr::str_detect(x,"[°'\"]|[NSWE]") &  stringr::str_detect(x,"^[-+]?\\d+(\\.\\d+)?$") & x!="", x, "")},
  
  "Habitat", "HabTerrestrialHabitat", ~(trimws(.x)),
  "Elevation_m", "LocElevationFromMt", ~(trimws(.x)),
  "Elevation_ft", "LocElevationFromFt", ~(trimws(.x)),
  "Locality_notes", "Site_NotNotes", ~(trimws(.x)), #this needs to be changed back into NotNotes in the Sites module
  
  
  ##### Events-related fields #####
  "Collector", "ColParticipantRef_tab(1)", ~(tolower(trimws(.x))),
  "Collector2", "ColParticipantRef_tab(2)", ~(tolower(trimws(.x))),
  "Collector3", "ColParticipantRef_tab(3)", ~(tolower(trimws(.x))),
  "Collector4", "ColParticipantRef_tab(4)", ~(tolower(trimws(.x))),
  "Coll_date", "ColDateVisitedFrom", ~(trimws(.x)),
  "Coll_date_to", "ColDateVisitedTo", ~(trimws(.x)),
  "Coll_date_verbatim", "ColVerbatimDate", ~(trimws(.x)),
  "Coll_time", "ColTimeVisitedFrom", ~(trimws(.x)),
  "Coll_time_to","ColTimeVisitedTo", ~(trimws(.x)),
  "Coll_method", "SamSampleMethod", ~(trimws(.x)),
  "Event_notes", "Event_NotNotes", ~(trimws(.x)), #this needs to be changed back into NotNotes in the Events module
)

