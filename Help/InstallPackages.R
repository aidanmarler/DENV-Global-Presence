# This script installs all required packages

installPackages <- function(){
  pkgs <<- c("dplyr", "tidyr", "purrr", "sf", "rnaturalearth",
            "countrycode", "maps", "terra", "geodata", 
            "ggplot2", "patchwork", "RColorBrewer", "MGLM", 
            'rsample', 'scatterpie', 'ggpattern')
  
  missing_pkgs <- pkgs[!pkgs %in% rownames(installed.packages())]
  
  if (length(missing_pkgs) > 0) {
    install.packages(missing_pkgs)
  }
  
  invisible(lapply(pkgs, library, character.only = TRUE))
}

installPackages()