# This function will set up our environment by running all the necessary scripts
# Always run this first, and when we make changes to data being imported or
# cleaned, it is important to apply those changes here so that our project 
# can remain clean and organized.

source("../Help/InstallPackages.R")
source("../Cleaning/RawToPresence.R")
source("../Cleaning/GlobalPresence.R")
source("../Cleaning/LoadRegions.R")
source("../Cleaning/BinPresence.R")
source("../Dominance/Heuristics.R")
source("../Dominance/colorscale.R")

setup <- function(){
  # Now load and process the raw data into presence data
  raw_2026 <- pullNew("../Data/DENV_2026.csv")
  raw_2013 <- pullOld("../Data/DENV_oc_Bhatt.csv")
  raw_df <- bind_rows(raw_2026, raw_2013)
  
  ### - PRESENCE DATA - ###
  # Calculate presence data from the lit-search results
  presence_df <<- globalPresence(raw_df, list(findAdminCodes = FALSE, caseData = TRUE))
  presence_df <<- getRegionByISO(presence_df)
  
  
  ### - BINNED DATA - ###
  bins <- list()
  
  
  ## Per Year =>
  
  # Bin by Country and Year
  config <- list(spaceCol = "country", preserveCols = c("iso", "Region", "SuperRegion"))
  bins[['country_year']] <- calcDominanceHeuristics(binPresence(presence_df, config))
  # Bin by Region and Year
  config <- list(spaceCol = "Region", preserveCols = c("SuperRegion"))
  bins[['region_year']] <- calcDominanceHeuristics(binPresence(presence_df, config))
  # Bin by Super Region and Year 
  config <- list(spaceCol = "SuperRegion", preserveCols = c())
  bins[['superRegion_year']] <- calcDominanceHeuristics(binPresence(presence_df, config))
  
  
  ## All Time =>
  
  # Bin by Location and All Time
  config <- list(
    spaceCol = "location_key", 
    preserveCols = c("admin","country","iso", "Region", "SuperRegion"), 
    binAllTime = TRUE)
  #bins[['location_allTime']] <- calcDominanceHeuristics(binPresence(presence_df, config))
  # Bin by Country and All Time
  config <- list(spaceCol = "country", preserveCols = c("iso", "Region", "SuperRegion"), binAllTime = TRUE)
  bins[['country_allTime']] <- calcDominanceHeuristics(binPresence(presence_df, config))
  # Bin by Region and All Time
  config <- list(spaceCol = "Region", preserveCols = c ("SuperRegion"), binAllTime = TRUE)
  bins[['region_allTime']] <- calcDominanceHeuristics(binPresence(presence_df, config))
  # Bin by Super Region and All Time
  config <- list(spaceCol = "SuperRegion", preserveCols = c(), binAllTime = TRUE)
  bins[['superRegion_allTime']] <- calcDominanceHeuristics(binPresence(presence_df, config))
  
  ## All Space =>
  # Bin by Country and All Time
  config <- list(binAllSpace = TRUE)
  #bins[['allSpace']] <- calcDominanceHeuristics(binPresence(presence_df, config))
  
  bins <<- bins
}

setup()