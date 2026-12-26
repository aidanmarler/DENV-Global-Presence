source("../Help/InstallPackages.R")

source("../Cleaning/RawToPresence.R")
source("../Cleaning/GlobalPresence.R")
source("../Cleaning/LoadRegions.R")
source("../Cleaning/BinPresence.R")
source("../Cleaning/SerotypedCases.R")

source("../Dominance/Heuristics.R")
source("../Dominance/Models.R")
source("../Dominance/colorscale.R")

source("../Visualization/Theme.R")
source("../Visualization/Plotting.R")
source("../Visualization/Mapping.R")


setup <- function(){
  
  set.seed(123)
  geodata_path("user_data_dir")

  # Now load and process the raw data into presence data
  raw_2013 <- pullOld("../Data/DENV_oc_Bhatt.csv")
  raw_2026 <- pullNew("../Data/DENV_2026.csv")
  raw_deno <<- pullDenominator("../Data/denominators.csv")
  raw_deno <<- getRegionByISO(raw_deno)
  
  # join the columns of the new dataset and the case data
  #   ! for now, this is on keys_loc, but soon keys_loc can just be presence_id
  keys_loc  <- c("PMID", "countryraw", "Admin", "Loc", "Start_Year", "End_Year")
  case_cols <- c("cases", "case_1", "case_2", "case_3", "case_4")
  
  raw_joined <- raw_2026 %>%
    left_join(
      raw_deno %>% select(all_of(c(keys_loc, case_cols))),
      by = keys_loc
    ) #%>% filter(cases > 0) # ! Note: Remove this! Just for testing
  
  
  raw_df <<- bind_rows(raw_joined, raw_2013)
  #raw_df <<- raw_joined
  #raw_df <<- head(raw_joined, 50)
  
  ### - PRESENCE DATA - ###
  pullAdminData <- TRUE
  
  # Calculate presence data from the lit-search results
  presence_df <<- globalPresence(raw_df, list(findAdminCodes = pullAdminData))
  presence_df <<- getRegionByISO(presence_df)
  
  
  ### - BINNED DATA - ###
  bins <- list()
  
  
  ## Bin by row with Case Data
  # These bins are specifically for building and testing our models
  #  and dominance heuristics and measures
  
  # 1.  Get case rows, use GlobalPresence cleaning functions to prepare it
  #     with full location, loc_key,  and admin codes.
  case_df <<- raw_df %>% filter(cases > 0)
  case_df <<- gp_clean$collectCountryNames(case_df)
  case_df <<- getRegionByISO(case_df)
  case_df <<- gp_clean$calcLocationKeys(case_df, 5)
  if (pullAdminData) case_df <<- gp_clean$applyAdminCodes(case_df, locations)
  
  # 2.  Bin presence_df into case_df
  bins[['cases']] <- binWithMetadata(presence_df, case_df, pullAdminData)
  
  ## Per Year =>
  
  # Bin by Country and Year
  config <- list(spaceCol = "country", preserveCols = c("iso", "Region", "SuperRegion"))
  bins[['country_year']] <- (binPresence(presence_df, config)) #calcDominanceHeuristics
  # Bin by Region and Year
  config <- list(spaceCol = "Region", preserveCols = c("SuperRegion"))
  bins[['region_year']] <- (binPresence(presence_df, config))#calcDominanceHeuristics
  # Bin by Super Region and Year 
  config <- list(spaceCol = "SuperRegion", preserveCols = c())
  bins[['superRegion_year']] <- (binPresence(presence_df, config))#calcDominanceHeuristics
  
  
  ## All Time =>
  
  # Bin by Location and All Time
  config <- list(
    spaceCol = "location_key", 
    preserveCols = c("Admin","country","iso", "Region", "SuperRegion"), 
    binAllTime = TRUE)
  bins[['location_allTime']] <- binPresence(presence_df, config)
  # Bin by Country and All Time
  config <- list(spaceCol = "country", preserveCols = c("iso", "Region", "SuperRegion"), binAllTime = TRUE)
  bins[['country_allTime']] <- binPresence(presence_df, config)
  # Bin by Region and All Time
  config <- list(spaceCol = "Region", preserveCols = c ("SuperRegion"), binAllTime = TRUE)
  bins[['region_allTime']] <- binPresence(presence_df, config)
  # Bin by Super Region and All Time
  config <- list(spaceCol = "SuperRegion", preserveCols = c(), binAllTime = TRUE)
  bins[['superRegion_allTime']] <- binPresence(presence_df, config)
  
  ## All Space =>
  # Bin by Country and All Time
  config <- list(binAllSpace = TRUE)
  bins[['allSpace']] <- binPresence(presence_df, config)
  
  bins <<- bins
}

setup()

