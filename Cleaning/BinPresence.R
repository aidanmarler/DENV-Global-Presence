# for each row, get area, get year, and make a data point: [year, area] map.
# then, for each year and each area, let's pull out:
# serotype 1, serotype 2, serotype 3, serotype 4, and total events

#library(dplyr)

# Core function: bin presence into a df
binPresence <- function(df, config = list()){
  ### - Configuration - ###
  
  # Provide your own config in this structure to replace these values.
  defaultConfig <- list(
    yearCol = "year",
    spaceCol =  "country",
    preserveCols = c("iso", "Region", "SuperRegion"),
    attributes = c("DEN1", "DEN2", "DEN3", "DEN4"),
    binAllTime = FALSE,
    binAllSpace = FALSE
  )
  unknown <- setdiff(names(config), names(defaultConfig))
  if (length(unknown) > 0) {
    stop("Unknown config option(s): ", paste(unknown, collapse = ", "))
  }
  config <- modifyList(defaultConfig, config)
  
  
  ### - Require Columns - ###
  preserveCols <- setdiff(config$preserveCols, c(config$spaceCol, config$yearCol))
  required <- c(config$spaceCol, config$yearCol, config$attributes)
  missingCols <- setdiff(required, names(df))
  if (length(missingCols) > 0) {
    stop("Column(s) not found in df: ", paste(missingCols, collapse = ", "))
  }
  
  
  ### - Define the bins - ###
    
  n <- nrow(df)
  space <- if (config$binAllSpace) rep("all", n) else df[[config$spaceCol]]
  time  <- if (config$binAllTime)  rep("all", n) else df[[config$yearCol]]
  
  # Name the grouping variables after the input columns
  keys <- setNames(list(space, time), c(config$spaceCol, config$yearCol))
  
  
  ### - Count - ###
  
  # Presence/absence (0/1) per row for each attribute
  presence <- as.data.frame(
    lapply(df[config$attributes], function(x) as.integer(as.logical(x)))
  )
  
  values <- data.frame(
    areas = rep(1L, n),
    positives = as.integer(rowSums(presence)),
    presence
  )
  
  bins <- aggregate(values, by = keys, FUN = sum)
  
  
  ### - Preserve columns - ###
  
  # Keep the value if it's the same throughout the bin, otherwise NA
  preserved <- lapply(setNames(nm = preserveCols), function(col) {
    x <- df[[col]]
    index <- aggregate(
      list(row = seq_len(n)), by = keys,
      FUN = function(rows) {
        if (length(unique(x[rows])) == 1) rows[1] else NA_integer_
      }
    )$row
    x[index]  # indexing the original column keeps its type (e.g. factor)
  })
  
  if (length(preserveCols) > 0) {
    bins <- cbind(bins, as.data.frame(preserved, check.names = FALSE))
  }
  return(bins)
}

binTargets <- function(presence_df, bins_df, config = list()) {
  
  # Each call is a single bin: everything left after filtering
  config <- modifyList(
    list(preserveCols = c("country", "iso", "Region", "SuperRegion")),
    config
  )
  config <- modifyList(config, list(spaceCol = "location_key", yearCol = "year",
                                    binAllSpace = TRUE, binAllTime = TRUE))
  attrs <- if (is.null(config$attributes)) paste0("DEN", 1:4) else config$attributes
  countCols <- c("areas", "positives", attrs)
  preserve <- setdiff(config$preserveCols, c("location_key", "year"))
  pcountry <- presence_df$country
  pLoc <- presence_df$Loc
  results <- lapply(seq_len(nrow(bins_df)), function(i) {
    target <- bins_df[i, ]
    
    incountry <- pcountry == normName(target$country)
    
    inPlace <- if (target$Admin == 0) {
      if (adminMatch == "exact") incountry & presence_df$Admin == 0 else incountry
    } else {
      incountry & presence_df$Admin == target$Admin &
        pLoc == normName(target$Loc)
    }
    
    inYears <- presence_df$year >= target$Start_Year &
      presence_df$year <= target$End_Year
    
    sub <- presence_df[which(inPlace & inYears), ]
    
    status <- if (!any(incountry, na.rm = TRUE)) "country_not_found"
    else if (!any(inPlace, na.rm = TRUE)) "location_not_found"
    else if (nrow(sub) == 0) "no_data_in_years"
    else "matched"
    
    stats <- if (nrow(sub) > 0) {
      binPresence(sub, config)[c(countCols, preserve)]
    } else {
      # NA rather than 0: "no data" is different from "not detected"
      empty <- presence_df[NA_integer_, preserve, drop = FALSE]
      empty[countCols] <- NA_integer_
      empty[c(countCols, preserve)]
    }
    
    diagnostics <- data.frame(
      status = status,
      yearsRequested = target$End_Year - target$Start_Year + 1,
      yearsFound = length(unique(sub$year)),
      locationsFound = length(unique(sub$location_key))
    )
    
    cbind(target, diagnostics, stats)
  })
  
  out <- do.call(rbind, results)
  rownames(out) <- NULL
  out
}



#test_bins <- head(bins_df, 5)
# Given a dataframe of years and areas to bin data, create those bins
#   and apply metadata to track infomation about bins
binWithMetadata <- function(presence_df, bins_df, config = list()) {
  metadataCols <- c("case_1", "case_2", "case_3", "case_4", "Start_Year", "End_Year", "PMID", "Denominator_basis", "Typing_method", "Counts_basis")
  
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
  
  df$cases <- df$case_1 + df$case_2 + df$case_3 + df$case_4
  return(df)
}

#binned <- binWithMetadata(presence_df, test_bins)
