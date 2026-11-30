# 1: get regions 
regions <- read.csv(file="../Data/regions.csv")
regions_super <- read.csv(file="../Data/regions_super.csv")

# 2: get region's standardized country name
library(countrycode)
regions <- regions %>% 
  mutate(
    CountryName = countrycode(
      sourcevar   = country,
      origin      = "country.name",
      destination = "country.name"
    )) %>% 
  mutate(
    iso = countrycode(
      sourcevar   = CountryName,
      origin      = "country.name",
      destination = "iso3c"
    ))

regions_super <- regions_super %>% 
  mutate(
    CountryName = countrycode(
      sourcevar   = country,
      origin      = "country.name",
      destination = "country.name"
    )) %>% 
  mutate(
    iso = countrycode(
      sourcevar   = CountryName,
      origin      = "country.name",
      destination = "iso3c"
    ))

getRegionByISO <- function(df){
  # 1. using ISO, map each row to its region
  df <- df %>% mutate(
    Region = regions$val[match(iso, regions$iso)]
  )
  
  # 2: using ISO, map each row to its super_region
  df <- df %>% mutate(
    SuperRegion = regions_super$val[match(iso, regions_super$iso)]
  )
  
  return(df)
}