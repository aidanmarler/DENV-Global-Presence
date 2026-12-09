# library(dplyr) 


# Make name matching tolerant of case, whitespace and accents
normName <- function(x) {
  tolower(trimws(iconv(as.character(x), from = "UTF-8", to = "ASCII//TRANSLIT")))
}

# Pull Shaila's new data, and transform it to Raw data that can be input to
#   the GlobalPresence function.
pullNew <- function(path) {
  df <- read.csv(file=path)
  df <- df %>% filter(Admin != "-", Admin != "- ", Admin != "")
  df <- df %>% mutate(
    DEN1 = (DEN1 == 1),
    DEN2 = (DEN2 == 1),
    DEN3 = (DEN3 == 1),
    DEN4 = (DEN4 == 1),
    Loc = as.character(normName(Location..city)),
    Start_Year = as.integer(Start_Year),
    End_Year = as.integer(End_Year),
    countryraw = as.character(Country),
    Latitude  = as.numeric(Latitude),
    Longitude = as.numeric(Longitude),
    Admin     = as.integer(Admin),
    SourceId = as.character(PMID),
    Origin = "2026"
  )
  df <- df %>% filter(!is.na(Start_Year), !is.na(End_Year))
  return(df)
}

# Pull Janey's original data, and transform it to Raw data that can be input to
#   the GlobalPresence function.
pullOld <- function(path) {
  df <- read.csv(file=path)
  df <- df %>% filter(Admin != "-", Admin != "- ", Admin != "")
  df <- df %>% filter((DEN1 + DEN2 + DEN3 + DEN4) != 0)
  df <- df %>% mutate(
    DEN1 = (DEN1 == 1),
    DEN2 = (DEN2 == 1),
    DEN3 = (DEN3 == 1),
    DEN4 = (DEN4 == 1),
    Loc = as.character(normName(PLACE)),
    Start_Year = as.integer(Year),
    End_Year = as.integer(Year),
    countryraw = as.character(COUNTRY),
    Latitude  = as.numeric(Latitude),
    Longitude = as.numeric(Longitude),
    Admin     = as.integer(Admin),
    SourceId = as.character(FILE_LINK),
    Origin = "2013"
  )
  
  df <- df %>% filter(!is.na(Start_Year), !is.na(End_Year))
  return(df)
}


pullDenominator <- function(path){
  df <- read.csv(file=path)
  df <- df %>%
    mutate(
      Start_Year = as.integer(Sampling_start),
      End_Year = as.integer(Sampling_end),
      Loc = normName(Location_in_your_sheet),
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
      case_4 = as.integer(DENV4)
    ) 
  df <- df %>% filter(!is.na(Admin))
  return(df)
}
