# This function will set up our environment by running all the necessary scripts
# Always run this first, and when we make changes to data being imported or
# cleaned, it is important to apply those changes here so that our project 
# can remain clean and organized.

source("../Help/InstallPackages.R")
source("../Cleaning/RawToPresence.R")
source("../Cleaning/GlobalPresence.R")
source("../Cleaning/LoadRegions.R")
source("../Cleaning/BinPresence.R")
source("../Dominance/DominanceHeuristics.R")


# Now load and process the raw data into presence data
raw_2026 <- pullNew("../Data/DENV_2026.csv")
raw_2013 <- pullOld("../Data/DENV_oc_Bhatt.csv")
raw_df <- bind_rows(raw_2026, raw_2013)

# Calculate presence data from the lit-search results
presence_df <- globalPresence(raw_df, list(findAdminCodes = FALSE))
presence_df <- getRegionByISO(presence_df)

# Bin by Country
country_config <- list(spaceCol = "country", preserveCols = c("iso", "Region", "SuperRegion"))
country_binned <- binPresence(presence_df, country_config)
country_binned <- calcDominanceHeuristics(country_binned)

# Bin by Region
region_config <- list(spaceCol = "Region", preserveCols = c("SuperRegion"))
region_binned <- binPresence(presence_df, region_config)
region_binned <- calcDominanceHeuristics(region_binned)

# Bin by Super Region
superRegion_config <- list(spaceCol = "SuperRegion", preserveCols = c())
superRegion_binned <- binPresence(presence_df, superRegion_config)
superRegion_binned <- calcDominanceHeuristics(superRegion_binned)
