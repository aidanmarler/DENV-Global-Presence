
pullDenominator <- function(path){
  df <- read.csv(file=path)
  df <- df %>%
    mutate(
      Start_Year = as.integer(Sampling_start),
      End_Year = as.integer(Sampling_end),
      Loc = normName(Location_in_your_sheet),
      countryraw = normName(Country),
      iso = countrycode(
        sourcevar = Country,
        origin = "country.name",
        destination = "iso3c"
      ),
      country = countrycode(
        sourcevar = iso,
        origin = "iso3c",
        destination = "country.name"
      ),
      Admin = as.integer(Admin),
      case_1 = as.integer(DENV1),
      case_2 = as.integer(DENV2),
      case_3 = as.integer(DENV3),
      case_4 = as.integer(DENV4),
      cases = case_1 + case_2 + case_3 + case_4
    ) 
  df <- df %>% filter(!is.na(Admin))
  return(df)
}

#test_bins <- head(bins_df, 5)
# Given a dataframe of years and areas to bin data, create those bins
#   and apply metadata to track infomation about bins
# , config = list()
binWithMetadata <- function(presence_df, bins_df, adminData) {
  metadataCols <- c("case_1", "case_2", "case_3", "case_4", "cases", "Admin", "Loc","Start_Year", "End_Year", "PMID")
  adminCols <- c("AD0, AD1, AD2, AD3, point_lon, point_lat")
  
  # For bin in bins_df, create bin from presence_df
  # - set to correct location, admin level, and year range
  bins <- lapply(seq_len(nrow(bins_df)), function(i) {
    bin_info <- bins_df[i, ]
    # get rows in country and time frame
    presence_filtered <- presence_df %>% 
      filter(iso == bin_info$iso, year >= bin_info$Start_Year, year <= bin_info$End_Year)
    
    # if binning subnationally with admin data...
    if (adminData)
      presence_filtered <- presence_filtered[checkLocation(bin_info, presence_filtered), ]
    
    if (nrow(presence_filtered) == 0) return(NULL)
    
    # add rows to bin
    bin <- binPresence(presence_filtered, list(binAllTime = TRUE))
    # add metadata cols
    #bin[metadataCols] <- bin_info[metadataCols]
    bin[metadataCols] <- sf::st_drop_geometry(bin_info)[metadataCols]
    bin
  })
  
  df <- bind_rows(bins)
  
  return(df)
}

clean_name <- function(x) {
  x <- tolower(trimws(as.character(x)))
  x[x %in% ""] <- NA          # "" means GADM found nothing
  x
}

checkLocation <- function(bin_info, rows, tol_km = 5) {
  level <- bin_info$Admin
  if (level == 0) return(rep(TRUE, nrow(rows)))   # country already matched on iso
  
  # -999 (exact point) is the most specific level
  depth <- function(a) ifelse(a == -999, 4, a)
  fine_enough <- depth(rows$Admin) >= depth(level)
  
  # Same name: only at the same admin level, with no conflicting parent areas
  parents <- if (level == -999) 1:3 else seq_len(level - 1)
  parents_ok <- rep(TRUE, nrow(rows))
  for (col in sprintf("AD%d", parents)) {
    b <- clean_name(bin_info[[col]])
    r <- clean_name(rows[[col]])
    parents_ok <- parents_ok & (is.na(b) | is.na(r) | r == b)
  }
  bin_loc <- clean_name(bin_info$Loc)
  same_name <- rows$Admin == level & !is.na(bin_loc) &
    clean_name(rows$Loc) %in% bin_loc & parents_ok
  
  if (level == -999) {
    # Same point: great-circle distance in km
    rad <- pi / 180
    h <- sin((rows$point_lat - bin_info$point_lat) * rad / 2)^2 +
      cos(rows$point_lat * rad) * cos(bin_info$point_lat * rad) *
      sin((rows$point_lon - bin_info$point_lon) * rad / 2)^2
    area_match <- 2 * 6371 * asin(pmin(1, sqrt(h))) <= tol_km
  } else {
    # Same area: every level from AD1 down to the bin's level must agree
    area_match <- rep(TRUE, nrow(rows))
    for (col in sprintf("AD%d", seq_len(level))) {
      area_match <- area_match &
        (clean_name(rows[[col]]) == clean_name(bin_info[[col]]))
    }
  }
  
  # NA (missing data) counts as no match
  fine_enough & (same_name %in% TRUE | area_match %in% TRUE)
}
