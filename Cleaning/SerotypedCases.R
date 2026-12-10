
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
    presence_filtered <- presence_df %>% 
      filter(iso == bin_info$iso, year >= bin_info$Start_Year, year <= bin_info$End_Year)
    if (nrow(presence_filtered) == 0) return(NULL)
    bin <- binPresence(presence_filtered, list(binAllTime = TRUE))
    bin[metadataCols] <- bin_info[metadataCols]
    bin
  })
  
  df <- bind_rows(bins)
  
  return(df)
}
