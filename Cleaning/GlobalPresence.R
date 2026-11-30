# This is a script to generate an incidence dataset where
# each given time, space, and attribute will be classified
# as present or not.

library(dplyr)
library(tidyr)
library(purrr)
library(sf)
library(rnaturalearth)
library(countrycode)
library(maps)
library(terra)
library(geodata)

# => Calculate Incidence Data from a dataframe with 
#     (1) a set of boolean attributes, to be coelesed into "incidence"
#     (2) each row stores the Start_Year and End_Year of data collection
#     (3) each row stores the Location with a Name, Admin Level, and Coordinates
globalIncidence <- function(df, config = list()) {
  
  ### - Initialize Methods - ###
  
  # + Clean and flag values that are quite strange, likely input errors
  cleanFunnyValues <- function (df, attributes) {
    # Add flag col for year or if all attributes are negative  
    df <- df %>%
      mutate(
        yearFlag     = coalesce(Start_Year < 1900 | End_Year > 2026, FALSE),
        negativeFlag = if_all(all_of(attributes), ~ !coalesce(.x, FALSE)),
        coordinateFlag = coalesce(is.na(Latitude) | is.na(Longitude)),
        flagged      = yearFlag | negativeFlag | coordinateFlag,
      )
    
    # Write the rows for review, keeping the flag columns so you can see why
    flagged_values <<- df %>%
      filter(flagged) %>%
      select(-flagged)
    
    # Return the clean rows without the helper columns
    df %>%
      filter(!flagged) %>%
      select(-yearFlag, -negativeFlag, -coordinateFlag, -flagged)
  }
  
  # + Use geopoint to collect country names and iso codes
  collectCountryNames <- function(df){
    # get latitude and longitide as sf points
    pts <- df %>% filter(!is.na(Latitude), !is.na(Longitude)) %>%
      st_as_sf(coords = c("Longitude", "Latitude"), crs = 4326, remove = FALSE)
    
    # make a world map with r natural earth
    world <- ne_countries(scale = "medium", returnclass = "sf") %>%
      select(country = name_long, iso = iso_a3_eh)
    
    # point inside a country polygon
    joined <- st_join(pts, world, join = st_within)
    
    # Snap the misses to the nearest country
    miss <- is.na(joined$iso)
    
    if (any(miss)) {
      nearest <- st_nearest_feature(pts[miss, ], world)   # index of closest country per point
      
      joined$country[miss] <- world$country[nearest]
      joined$iso[miss]  <- world$iso[nearest]
      
      # How far each point had to move, in km
      joined$snap_km <- NA_real_
      joined$snap_km[miss] <- as.numeric(
        st_distance(pts[miss, ], world[nearest, ], by_element = TRUE)
      ) / 1000
    }
    
    # Store the raw country code
    joined <- joined %>%
      mutate(iso_raw = countrycode(
        sourcevar   = countryraw,
        origin      = "country.name",
        destination = "iso3c"
      )) 
    
    # Flag different countries for review
    flagged_iso <<- joined %>% filter(iso_raw != iso)
    
    # Remove flagged rows
    joined <- joined %>% filter(iso_raw == iso)
    
    return(joined)
  }
  
  # + 
  calcLocationKeys <- function(df, gridSize) {
    cell_m <- gridSize * 1000
    
    # Project lon/lat -> equal-area meters. NAs replaced with 0 so sf doesn't choke;
    # those rows never use the grid values anyway.
    xy <- sf_project(
      from = "EPSG:4326",
      to   = "EPSG:6933",
      pts  = cbind(coalesce(df$Longitude, 0), coalesce(df$Latitude, 0))
    )
    
    df <- df %>%
      mutate(
        grid_x = as.integer(floor(xy[, 1] / cell_m)),
        grid_y = as.integer(floor(xy[, 2] / cell_m)),
        location_key = case_when(
          Admin == -999 ~ paste(iso, Admin, Loc, grid_x, grid_y, sep = "_"),
          Admin > 0     ~ paste(iso, Admin, Loc, sep = "_"),
          TRUE          ~ paste(iso, Admin, sep = "_")
        )
      )# %>%
    #select(-grid_x, -grid_y)   # drop this line if you want to keep the cell indices
    
    return(df)
  }
  
  # + For a geopoint, get all available admin codes up from it
  getAdminCodes <- function(df) {
    sf_use_s2(FALSE)
    on.exit(sf_use_s2(TRUE), add = TRUE)
    admin_names <- c(AD0 = "COUNTRY", AD1 = "NAME_1", AD2 = "NAME_2", AD3 = "NAME_3")
    
    # Load the finest GADM level that exists locally; only try downloading
    # if nothing is cached for this country.
    load_gadm <- function(iso) {
      files <- basename(list.files(
        geodata_path(), recursive = TRUE,
        pattern = sprintf("^gadm41_%s_[0-9]_pk(_low)?\\.rds$", iso)
      ))
      
      levels_to_try <- if (length(files)) {
        max(as.integer(sub(".*_([0-9])_pk.*", "\\1", files)))
      } else 3:1
      
      for (lvl in levels_to_try) {
        has_low <- any(grepl(sprintf("_%d_pk_low", lvl), files))
        for (res in if (has_low || !length(files)) c(2, 1) else 1) {
          poly <- tryCatch(
            gadm(iso, level = lvl, resolution = res, path = geodata_path()) %>%
              st_as_sf() %>% st_make_valid(),
            error = function(e) NULL
          )
          if (!is.null(poly)) return(poly)
        }
      }
      NULL
    }
    
    df <- df %>%
      select(-any_of(names(admin_names))) %>%   # avoid .x/.y clashes on re-runs
      mutate(row_id = row_number())
    
    lookup <- lapply(split(df, df$iso), function(sub) {
      iso <- unique(sub$iso)
      message("Processing: ", iso)
      
      poly <- load_gadm(iso)
      if (is.null(poly)) {
        message("  NO POLYGON FOUND for ", iso)
        return(NULL)
      }
      
      poly <- poly %>%
        select(any_of(unname(admin_names))) %>%
        rename(any_of(admin_names))
      
      sub %>%
        select(row_id) %>%                      # only the key + geometry
        st_join(poly, join = st_within, left = TRUE) %>%
        st_drop_geometry()
    }) %>%
      bind_rows() %>%
      distinct(row_id, .keep_all = TRUE)        # a point on a border can match twice
    
    df %>%
      left_join(lookup, by = "row_id") %>%
      mutate(across(c(AD0, AD1, AD2, AD3), ~ replace_na(.x, ""))) %>%
      select(-row_id)
  }
  
  # + Add calculated admin codes back onto the original dataset
  applyAdminCodes <- function(df, points) {
    
    admin_cols <- c("AD0", "AD1", "AD2", "AD3")
    
    # 1. Join the df and points
    lookup <- points %>%
      st_drop_geometry() %>%
      select(Longitude, Latitude, any_of(admin_cols)) %>%
      distinct(Longitude, Latitude, .keep_all = TRUE)
    
    joined_df <- df %>%
      left_join(lookup, by = c("Longitude", "Latitude"))
    
    # 2. Mask the ones that cannot be found with NA
    muffled_df <-  joined_df %>%
      mutate(
        AD1 = if_else(Admin >= 1 | Admin == -999, AD1, NA_character_),
        AD2 = if_else(Admin >= 2 | Admin == -999, AD2, NA_character_),
        AD3 = if_else(Admin >= 3 | Admin == -999, AD3, NA_character_),
        point_lon = if_else(Admin == -999, Longitude, NA_real_),
        point_lat = if_else(Admin == -999, Latitude,  NA_real_)
      )
    
    # 3. Flag anything that still has NA
    flagged_admin <<- muffled_df %>%
      filter(if_any(any_of(admin_cols), ~ .x == ""))
    
    return(muffled_df)
  }
  
  # + 
  deDuplicateIncidence <- function(df, attributes) {
    # We want to combine all rows based on the columns: location_key and year,
    #   preserving all 'True' values in the selected attributes
    
    cols <- c("country", "Loc", "Admin", "iso", "countryraw")
    if (config$findAdminCodes){
      cols <- c(cols, c("AD0", "AD1", "AD2", "AD3", "point_lon", "point_lat"))
    }
    
    
    df <- df %>%
      sf::st_drop_geometry() %>%       # remove this line if df is not an sf object
      group_by(location_key, year) %>%
      summarise(
        across(all_of(attributes), ~ any(.x, na.rm = TRUE)),
        across(cols, first),
        .groups = "drop"
      )
  }
  
  
  ### - Configuration - ###
  
  # Provide your own config in this structure to replace these values.
  defaultConfig <- list(
    gridSize = 5, # . grid-size to align points for de-duplication
    attributes =  # . list of attributes that will be calculated into incidence
      c("DEN1", "DEN2", "DEN3", "DEN4"),
    findAdminCodes = FALSE # . if we should find and get all the admin codes for each location
  )
  unknown <- setdiff(names(config), names(defaultConfig))
  if (length(unknown) > 0) {
    stop("Unknown config option(s): ", paste(unknown, collapse = ", "))
  }
  config <- modifyList(defaultConfig, config)
  
  
  ### - Clean - ###
  
  # . flag funny values
  df <- cleanFunnyValues(df, config$attributes)
    
    
  ### - Spatial Data - ###
  
  # 1. Use coordinates to get country codes
    # errors: see 'flagged_iso' to see where calculated and original names don't align.
  df <- collectCountryNames(df)
  
  # 2. Add location keys for later de-duplication
  df <- calcLocationKeys(df, config$gridSize)
  
  
  ## Spatial - Admin Codes ##
    # note: not required, added to clean spatial data for 
    #       visualization and analysis.
  
  if (config$findAdminCodes) {
    
    # 1. Store each unique location
    points <- df %>% 
      select(Location..city, Country, Latitude, Longitude, Loc, countryraw, country, iso, snap_km, iso_raw) %>% 
      distinct(Longitude, Latitude, .keep_all = TRUE)
    
    # 2. Calculate admin codes for each point
    points <- getAdminCodes(points)
  
    # 3. Add calculated codes to original data
      # errors: see 'flagged_admin' for rows were calculated codes and required codes mis-align
    df <- applyAdminCodes(df, points)

  }
  
  ### - Temporal Data - ###    
  
  # . Expand each row so that each year from Start_Year through End_Year get a row.
  df <- df %>%
    mutate(year = map2(Start_Year, End_Year, seq)) %>%
    unnest(year)
  

  ### - De-Duplicate - ###
  
  # . Finally, de-duplicate by spatial key and year, storing which of our 
  #   serotypes were reported as present in a given year and area.
  df <- deDuplicateIncidence(df, config$attributes)
  
  # remove location_key -- keeping it for binning...
  # df <- df %>% select(-location_key)
  
  #   This gives us the fabled "Incidence Data"!
  
  return(df)
}


# attributes <- c("DEN1", "DEN2", "DEN3", "DEN4")
# test_df <- head(incidence_df, 20)
# deduped_df <- deDuplicateIncidence(test_df, attributes)
# 
# ##### Testing #####
# 
# 
# incidence_df <- globalIncidence(raw_df)
# test_df <- raw_df
# cleaned_df <- cleanFunnyValues(test_df,  c("DEN1", "DEN2", "DEN3", "DEN4"))
# test_df <- collectCountryNames(test_df)
# test_df <- head(test_df, 5)
# test_df <- calcLocationKeys(test_df, 5)
# points <- test_df %>%
#   select(Location..city, Country, Latitude, Longitude, Loc, countryraw, country, iso, snap_km, iso_raw) %>%
#   distinct(Longitude, Latitude, .keep_all = TRUE)
# 
# #point_snap <-
# points_admin <- getAdminCodes(points)
# final_df <- applyAdminCodes(df, points_admin)
