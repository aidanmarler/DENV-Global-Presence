formatAttributes <- function(x) sub("^DEN", "", x)
calcDominanceHeuristics <- function(
  df, minAreas = 4, attributes = c("DEN1", "DEN2", "DEN3", "DEN4")){
  
  formatAttributes <- function(x) sub("^DEN", "", x)
  
  basicHeuristics <- function(
    df, minAreas = 4, attributes = c("DEN1", "DEN2", "DEN3", "DEN4")){
    
    
    ### - Basic Heuristics - ###
    
    # Get CoDominance code (12, 13, 14, 23, 24, 34)
    coDominanceLabel <- function (sA, sB){
      #cat(sA,sB," -> ",sA>sB, "\n")
      if (sA<sB) {return(paste(sA, sB, sep=""))}
      else {return (paste(sB, sA, sep=""))}
      #return("co-dominant")
    }
    
    # counts as dominant if a serotype is >=50% or more of all serotypes reported
    # counts as non-dominant if most is >=33.3% & <50%
    # counts as co-circulation if most is <33.3%
    ratioHeuristic <- function(serotypes){
      totalSerotypes = sum(serotypes)
      if (totalSerotypes == 0) { return(NA) }
      sA = serotypes[1]
      sB = serotypes[2]
      sC = serotypes[3]
      ratioA = sA / totalSerotypes
      ratioB = sB / totalSerotypes
      labA = as.character(names(serotypes)[1])
      labB = as.character(names(serotypes)[2])
      
      isDominant = (ratioA >= 1/2) && (sA > sB)
      if (isDominant) { return(labA) }
      isCoDominant = ((ratioA + ratioB) >= 2/3) && ( sB > sC )
      if (isCoDominant) { return(coDominanceLabel(labA, labB))}
      #if (ratio > 1/3) { return("non-dominant") }
      return("co-circulation")
    }
    
    # counts as dominant only 1 serotype is present in >=50% of reports
    # counts as non-dominant if more than 2 serotypes are present in >=50% of reports
    # counts as co-circulation if 3+ serotypes are present in >=50% of reports
    prevalenceHeuristic <- function(serotypes, totalReports, prevalenceRatio){
      # if a serotype is in at least half of all reports, call it prevalent
      prevalent_serotypes = c()
      for (i in 1:length(serotypes)) {
        if (serotypes[i] >= totalReports * prevalenceRatio) {
          prevalent_serotypes <- c(prevalent_serotypes, names(serotypes)[i])
        }
      }
      if (length(prevalent_serotypes) == 0) return("000")
      if (length(prevalent_serotypes) == 1) return(as.character(prevalent_serotypes[1]))
      if (length(prevalent_serotypes) == 2) return(
        coDominanceLabel(as.character(prevalent_serotypes[1]), as.character(prevalent_serotypes[2])))
      if (length(prevalent_serotypes) >= 3 ) return("co-circulation")
      return("non-dominant") # will never happen ATM
    }
    
    # counts as dominant if a serotype is >=50% or more of all serotypes reported
    # counts as non-dominant if most is >=33.3% & <50%
    # counts as co-circulation if most is <33.3%
    dropoffHeuristic <- function(serotypes, dropoffRatio){
      prevalent_serotypes = c()
      
      # Always include the top serotype
      prevalent_serotypes <- names(serotypes)[1]
      
      # Each subsequent serotype is included if its value > x * the previous one
      x_vector = c(.5, .75, .825)
      # I use just 50% of the previous to include more "co-circulations"
      for (i in 2:length(serotypes)) {
        #x = .5#x_vector[i-1]
        x = dropoffRatio
        if (serotypes[i] >= x * serotypes[i - 1]) {
          prevalent_serotypes <- c(prevalent_serotypes, names(serotypes)[i])
        } 
        else { break }
      }
      if (length(prevalent_serotypes) == 1) { 
        return(as.character(prevalent_serotypes[1])) 
      }
      if (length(prevalent_serotypes) == 2) {
        return(coDominanceLabel(
          as.character(prevalent_serotypes[1]), as.character(prevalent_serotypes[2]))
        )
      }
      if (length(prevalent_serotypes) >= 3 ) { return("co-circulation") }
      return("non-dominant") # will never happen ATM
    }
    
    
    
    # calculate dominance off of arbitrary heuristic
    
    missingCols <- setdiff(c("areas", attributes), names(df))
    if (length(missingCols) > 0) {
      stop("Column(s) not found in df: ", paste(missingCols, collapse = ", "))
    }
    
    n <- nrow(df)
    ratio      <- rep(NA, n)
    dropoff    <- rep(NA, n)
    prevalence <- rep(NA, n)
    
    counts <- as.matrix(df[attributes])
    colnames(counts) <- formatAttributes(colnames(counts))
    
    # which() also skips rows where areas is NA
    for (i in which(df$areas >= minAreas)) {
      # Sort highest to lowest, preserving names
      s_sorted <- sort(counts[i, ], decreasing = TRUE)
      
      ratio[i]      <- ratioHeuristic(s_sorted)
      prevalence[i] <- prevalenceHeuristic(s_sorted, df$areas[i], 0.5)
      dropoff[i]    <- dropoffHeuristic(s_sorted, 0.6)
    }
    
    df$dominant_ratio      <- ratio
    df$dominant_dropoff    <- dropoff
    df$dominant_prevalence <- prevalence
    
    return(df)
    
  }
  
  
  
  # Get Simpson's index, dominance, inverse Simpson, and Simpson's evenness
  calculateSimpsons <- function(df, minAreas,
                                attributes = c("DEN1", "DEN2", "DEN3", "DEN4")) {
    
    n <- nrow(df)
    counts <- as.matrix(df[attributes])
    
    simpsonVals    <- rep(NA_real_, n)
    dominanceVals  <- rep(NA_real_, n)
    invsimpsonVals <- rep(NA_real_, n)
    evennessVals   <- rep(NA_real_, n)
    
    # which() also skips rows where areas is NA
    for (i in which(df$areas >= minAreas)) {
      x <- counts[i, ]
      
      # The indices are left NA if counts are unknown or nothing was detected
      if (anyNA(x) || sum(x) == 0) next
      
      simpsonVals[i]    <- abdiv::simpson(x)
      dominanceVals[i]  <- abdiv::dominance(x)
      invsimpsonVals[i] <- abdiv::invsimpson(x)
      evennessVals[i]   <- abdiv::simpson_e(x)
    }
    
    df$simpson    <- simpsonVals
    df$dominance  <- dominanceVals
    df$invsimpson <- invsimpsonVals
    df$simpson_e  <- evennessVals
    
    df
  }
  
  # Classify each bin by inverse Simpson. Requires calculateSimpsons() to be run first.
  dominantSimpsons <- function(df, minAreas,
                               attributes = c("DEN1", "DEN2", "DEN3", "DEN4")) {
    
    counts <- as.matrix(df[attributes])
    result <- rep(NA_character_, nrow(df))
    
    # which() also skips rows where areas is NA
    for (i in which(df$areas >= minAreas & !is.na(df$invsimpson))) {
      result[i] <- if (df$invsimpson[i] >= 3) {
        "co-circulation"
      } else if (df$invsimpson[i] >= 2) {
        "non-dominant"
      } else {
        formatAttributes(attributes[which.max(counts[i, ])])
      }
    }
    
    df$dominant_invsimpson <- result
    df
  }
  
  ### - Calculate Heuristics - ###
  df <- basicHeuristics(df, minAreas, attributes)
  df <- calculateSimpsons(df, minAreas, attributes)
  df <- dominantSimpsons(df, minAreas, attributes)
  
  return(df)
}



dominance <- list() # store my methods here!


# Get Simpson's index, dominance, inverse Simpson, and Simpson's evenness
dominance$simpsonsIndex <- function(df, attributes, minAreas, D, I) {
  
  n <- nrow(df)
  counts <- as.matrix(df[attributes])
  
  simpsonVals    <- rep(NA_real_, n)
  dominanceVals  <- rep(NA_real_, n)
  invsimpsonVals <- rep(NA_real_, n)
  evennessVals   <- rep(NA_real_, n)
  
  # which() also skips rows where areas is NA
  for (i in which(df$areas >= minAreas)) {
    x <- counts[i, ]
    
    # The indices are left NA if counts are unknown or nothing was detected
    if (anyNA(x) || sum(x) == 0) next
    
    simpsonVals[i]    <- abdiv::simpson(x)
    dominanceVals[i]  <- abdiv::dominance(x)
    invsimpsonVals[i] <- abdiv::invsimpson(x)
    evennessVals[i]   <- abdiv::simpson_e(x)
  }
  
  #df$simpson    <- simpsonVals
  #df$dominance  <- dominanceVals
  df[D] <- dominanceVals
  df[I] <- invsimpsonVals
  #df$simpson_e  <- evennessVals
  
  df
}


# Adjust I to be more realistic
  # !! currently just rounds. We could theorhetically do something different though
dominance$adjustedI <- function(I){
  return(round(I))
}

dominance$assignDominance <- function(df, sourceAttributes, targetAttributes, I_adj) {
  counts <- as.matrix(df[sourceAttributes])
  Ivals  <- df[[I_adj]]   # [[ ]] gives a vector; df[k_adj] would give a data frame
  
  # Rank within each row: 1 = highest count
  ranks <- t(apply(counts, 1, function(x) rank(-x, ties.method = "first")))
  
  # TRUE where rank <= k for that row (and the count is non-zero)
  dom <- (ranks <= Ivals) & (counts > 0)
  
  stopifnot(length(sourceAttributes) == length(targetAttributes))
  
  for (i in seq_along(targetAttributes)) {
    df[[paste0(targetAttributes[i], "_dom")]] <- dom[, i]
  }
  
  return(df)
}

# Use this function when we have an array of attributes we want to calculate simpson's values for
#   and then ascribe dominance to those attributes.
calcSimpsons <- function(
    df, label, attributes = c("DEN1", "DEN2", "DEN3", "DEN4"), minAreas = 0){
  # columns
  # simpson's D == D
  # simpson's inverse == I
  D <- paste0(label, "_D")
  I <- paste0(label, "_I")
  I_adj <- paste0(label, "_I_adjusted")
  
  params = c(df, attributes, minAreas, D, I)
  # Classify each bin by inverse Simpson. Requires calculateSimpsons() to be run first.
  df <- dominance$simpsonsIndex(df, attributes, minAreas, D, I)
  df[I_adj] <- dominance$adjustedI(df[I])
  df <- dominance$assignDominance(df, attributes, attributes, I_adj)
  
  return(df)
}

# Use this function to get 
pullDominantFromD <- function(
    df,
    label,
    sourceAttributes, # Where the data comes from
    targetAttributes  # Where the data should go to
  ){
    D <- paste0(label, "_D")
    I <- paste0(label, "_I")
    I_adj <- paste0(label, "_I_adjusted")
    df[I] <- (1/df[D])
    df[I_adj] <- dominance$adjustedI(df[I])
    df <- dominance$assignDominance(df, sourceAttributes, targetAttributes, I_adj) #287
    
    return(df)
    
  }

dominance$prevalence <- function(df, cuttoff = 0.5, label = "prevalence", attributes = c("DEN1", "DEN2", "DEN3", "DEN4"), minAreas = 0) {
  cols <- paste0(label, "_", seq_along(attributes))
  counts <- as.matrix(df[attributes])
  dom <- counts >= df$areas * cuttoff # Each row of counts is compared with that row's own threshold
  valid <- dom & (df$areas > minAreas)
  for (i in seq_along(cols)) {
    df[[cols[i]]] <- valid[, i]
  }
  return(df)
}

dominance$comargo <- function(df, cuttoff = 0.25, label = "comargo", attributes = c("DEN1", "DEN2", "DEN3", "DEN4"), minAreas = 0) {
  cols <- paste0(label, "_", seq_along(attributes))
  counts <- as.matrix(df[attributes])
  dom <- counts >= rowSums(counts) * cuttoff # Important column
  valid <- dom & (df$areas > minAreas)
  for (i in seq_along(cols)) {
    df[[cols[i]]] <- valid[, i]
  }
  return(df)
}

dominance$ratio <- function(df, cuttoff = 0.25, label = "ratio", attributes = c("DEN1", "DEN2", "DEN3", "DEN4"), minAreas = 0) {
  cols <- paste0(label, "_", seq_along(attributes))
  counts <- as.matrix(df[attributes])
  dom <- counts >= rowSums(counts) * cuttoff # Important column
  valid <- dom & (df$areas > minAreas)
  for (i in seq_along(cols)) {
    df[[cols[i]]] <- valid[, i]
  }
  return(df)
}
  
dominance$dropoff <- function(df, cuttoff = 0.75, label = "dropoff", attributes = c("DEN1", "DEN2", "DEN3", "DEN4"), minAreas = 0) {
  cols <- paste0(label, "_", seq_along(attributes))
  counts <- as.matrix(df[attributes])
  chain <- function(x) {
    o <- order(x, decreasing = TRUE)   # positions from largest to smallest
    s <- x[o]
    previous <- c(s[1], head(s, -1))   # the top one is compared with itself
    keep <- !is.na(s) & s > 0 & s >= cuttoff * previous
    dom <- logical(length(x))
    dom[o] <- cumprod(keep) == 1       # everything after the first failure is FALSE
    dom
  }
  dom <- t(apply(counts, 1, chain))
  valid <- dom & (df$areas > minAreas)
  for (i in seq_along(cols)) {
    df[[cols[i]]] <- valid[, i]
  }
  return(df)
}

dominance$cumulative <- function(df, cuttoff = 0.75, label = "cumulative", attributes = c("DEN1", "DEN2", "DEN3", "DEN4"), minAreas = 0) {
  cols <- paste0(label, "_", seq_along(attributes))
  counts <- as.matrix(df[attributes])
  target <- rowSums(counts) * cuttoff
  above <- t(apply(counts, 1, function(x) sapply(x, function(v) sum(x[x > v]))))
  dom <- above < target & counts > 0 & df$areas > minAreas
  valid <- dom & (df$areas > minAreas)
  for (i in seq_along(cols)) {
    df[[cols[i]]] <- valid[, i]
  }
  return(df)
} 

# Note: Not done yet, to put favorite for a given set of heuristics
dominance$favorite <- function(df, heuristics, label = "fav"){}

# For getting out single column
dominance$condense <- function(df, cols, label = "dominant"){
  ids <- gsub("\\D", "", cols)   # "dropoff_1" -> "1"
  
  verdict <- function(x) {
    hits <- ids[which(x)]
    
    if (length(hits) == 0) "non-dominant"
    else if (length(hits) >= 3) "co-circulation"
    else paste(hits, collapse = "")
  }
  
  df %>%
    mutate("{label}" := unname(apply(pick(all_of(cols)), 1, verdict)))
}

#test <- data.frame(areas = 3, DEN1 = 1, DEN2 = 1, DEN3 = 3, DEN4 = 4)
#dominance$dropoff(test)
