source("../Help/InstallPackages.R")
source("../Cleaning/RawToPresence.R")
source("../Cleaning/GlobalPresence.R")
source("../Cleaning/LoadRegions.R")
source("../Cleaning/BinPresence.R")
source("../Cleaning/SerotypedCases.R")
source("../Dominance/Heuristics.R")
source("../Dominance/colorscale.R")

geodata_path("user_data_dir")

setup <- function(){
  # Now load and process the raw data into presence data
  raw_2013 <- pullOld("../Data/DENV_oc_Bhatt.csv")
  raw_2026 <- pullNew("../Data/DENV_2026.csv")
  raw_deno <- pullDenominator("../Data/denominators.csv")
  
  # join the columns of 2026 and deno where:
  keys_loc      <- c("PMID", "countryraw", "Admin", "Loc", "Start_Year", "End_Year")
  case_cols <- c("cases", "case_1", "case_2", "case_3", "case_4")
  
  raw_joined <- raw_2026 %>%
    left_join(
      raw_deno %>% select(all_of(c(keys_loc, case_cols))),
      by = keys_loc
    )
  
  raw_df <- bind_rows(raw_joined, raw_2013)
  
  ### - PRESENCE DATA - ###
  # Calculate presence data from the lit-search results
  presence_df <<- globalPresence(raw_df, list(findAdminCodes = FALSE))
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
