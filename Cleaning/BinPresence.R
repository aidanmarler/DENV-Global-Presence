# for each row, get area, get year, and make a data point: [year, area] map.
# then, for each year and each area, let's pull out:
# serotype 1, serotype 2, serotype 3, serotype 4, and total events

# spatialRes = "s" || 0 || 1 || 2 || 3
# temporalRes = "all" || "year"

#library(dplyr)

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
    #mairead is adding this line as a small text
