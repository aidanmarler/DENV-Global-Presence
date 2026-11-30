
calcDominanceHeuristics <- function(
  df, minAreas = 4, attributes = c("DEN1", "DEN2", "DEN3", "DEN4")){
  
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
  
  
  
  dominantSimpsons <- function (dps, minEvents){
    for (a in names(dps)){
      for (y in names(dps[[a]])){
        dp <- dps[[a]][[y]]
        
        # init variables
        dp$dominant_invsimpson = NA
        #dp$dominant_e = NULL
        
        # dp$stable_ratio = NULL
        # dp$stable_dominance = NULL
        # dp$stable_simpson_e = NULL
        
        # store serotype values
        s_values <- c(
          "1" = dp$serotype_1,
          "2" = dp$serotype_2,
          "3" = dp$serotype_3,
          "4" = dp$serotype_4
        )
        
        # Sort highest to lowest, preserving names
        s_sorted <- sort(s_values, decreasing = TRUE)
        
        if (!is.null(s_sorted[1])){
          # Store top serotype
          if (s_sorted[1] == s_sorted[2]) {
            dominant_vector <- NA
          } else {
            dominant_vector <- names(s_sorted)[1]
          }
          
          robustEnough = ( dp$events >= minEvents && !is.na(dp$invsimpson) )
          
          if (robustEnough) {
            # Inv Simpson
            if (dp$invsimpson < 2) { 
              dp$dominant_invsimpson = dominant_vector }
            if ((dp$invsimpson >=2 && dp$invsimpson < 3 ) || (is.na(dominant_vector))) {
              dp$dominant_invsimpson = "non-dominant" }
            if (dp$invsimpson >= 3)   { dp$dominant_invsimpson = "co-circulation" }
            
          }
        }
        
        
        
        dps[[a]][[y]] <- dp
      }
    }
    return(dps)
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
        attributes[which.max(counts[i, ])]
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
