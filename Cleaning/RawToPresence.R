library(dplyr) 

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
    Loc = as.character(Location..city),
    Start_Year = as.integer(Start_Year),
    End_Year = as.integer(End_Year),
    countryraw = as.character(Country),
    Latitude  = as.numeric(Latitude),
    Longitude = as.numeric(Longitude),
    Admin     = as.numeric(Admin)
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
    Loc = as.character(Location..city),
    Start_Year = as.integer(Start_Year),
    End_Year = as.integer(End_Year),
    countryraw = as.character(Country),
    Latitude  = as.numeric(Latitude),
    Longitude = as.numeric(Longitude),
    Admin     = as.numeric(Admin)
  )
  df <- df %>% filter(!is.na(Start_Year), !is.na(End_Year))
  return(df)
}
