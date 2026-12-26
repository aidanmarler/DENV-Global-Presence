### Maps ###

# get world ISOs
geodata_path("user_data_dir")

project_sf <- function(sf, padding=0.05, global = FALSE) {
  proj <- if (global) "EPSG:8857" else "EPSG:4326"
  bb <<- sf %>% st_transform(proj) %>% st_bbox()
  pad <- padding * max(bb["xmax"] - bb["xmin"], bb["ymax"] - bb["ymin"])
  coord_sf(
    crs = proj,
    xlim = c(bb[["xmin"]] - pad, bb[["xmax"]] + pad),
    ylim = c(bb[["ymin"]] - pad, bb[["ymax"]] + pad),
    expand = FALSE
  ) 
}

world_sf <- world(resolution = 5, level = 0, path = geodata_path()) %>%
  st_as_sf()

get_map_sf <- function(df, AD = 0) {
  codes <- unique(na.omit(as.character(df$iso)))
  
  # format is c("name_in_map" = "name_in_df")
  keys <- c(
    "iso",
    if (AD > 0) setNames(paste0("AD", seq_len(AD)), paste0("NAME_", seq_len(AD)))
  )
  
  Map(function(code) {
    gadm(code,
         level = AD,
         resolution = 2,
         path = geodata_path()
    ) %>%
      st_as_sf() %>%
      mutate(iso = code)
  },
  codes) %>%
    bind_rows() %>%
    left_join(df, by = keys)
}

plot_map <- function(sf, fill, global = FALSE){
  projection <- project_sf(sf, 0.05, global)
  
  p <- ggplot() +
    geom_sf(data = world_sf, fill = "grey96", color = "grey96") +
    geom_sf(data = sf, aes(fill = {{fill}}), color="grey96", linewidth = 0.2) +
    projection +
    theme_map
  
  return(p)
}

plot_reports <- function(df, denominator, bg_sf, config = list()){
  # Provide your own config in this structure to replace these values.
  defaultConfig <- list(
    breaks = NA,
    global = FALSE,
    size = c(1,3),
    cols = paste0("case_", 1:4)
  )
  config <- modifyList(defaultConfig, config)
  breaks <- config$breaks
  
  # Handle global vs local projection
  projection <- project_sf (df, .1, config$global)
  world <- geom_sf(data = world_sf, fill = "grey96", color = "grey96")
  countries <- geom_sf(data = bg_sf, fill="grey90", color="grey96", linewidth = 0.2)
  # Pie chart configuration
  min_radius <- config$size[1]
  max_radius <- config$size[2]
  jitter_amt <- 1.5
  
  # calc max denominator
  max_denom <- df %>%
    st_drop_geometry() %>%
    summarise(m = max({{ denominator }}, na.rm = TRUE)) %>%
    pull(m)
  
  # Create df for pies
  pie_df <<- df %>%
    st_drop_geometry() %>%
    mutate(
      radius = pmax(min_radius, max_radius * sqrt({{ denominator }} / max_denom)), 
      na.rm = TRUE,
      lon_j  = Longitude + runif(n(), -jitter_amt, jitter_amt),
      lat_j  = Latitude  + runif(n(), -jitter_amt, jitter_amt),
      year = (Start_Year + End_Year) / 2
    ) %>%
    arrange(desc({{denominator}}))   
  
  # Facet if breaks are provided
  if (!anyNA(breaks)) {
    n <- length(breaks)
    period_labels <- paste(breaks[-n], c(breaks[-c(1, n)] - 1, breaks[n]), sep = "-")
    # -> "2000-2004" "2005-2007" "2008-2021"
    
    pie_df <- pie_df %>%
      mutate(period = cut(floor(year), breaks = breaks, labels = period_labels,
                          right = FALSE, include.lowest = TRUE)) %>%
      filter(!is.na(period))   # drop rows outside the breaks
  }
  
  # Set the pie-chart order
  pie_layers <- lapply(seq_len(nrow(pie_df)), function(i) {
    geom_scatterpie(
      data = pie_df[i, ],
      aes(x = lon_j, y = lat_j, r = radius),
      cols = config$cols,
      color = "grey95", linewidth = 0.2, alpha = 1
    )
  })
  
  # Make the map!
  p <- ggplot() +
    world +
    countries +
    projection +
    pie_layers +
    cs$denv_fill('case_') +
    theme_map
  
  if (!anyNA(breaks)) p <- p + facet_wrap(~ period, nrow = 1)   # ncol = 3 for side by side
  
  ### legend ###
  # Legend values (in denominator units) and the radii they map to
  leg_vals <- c(10,100)
  leg_r    <- max_radius * sqrt(leg_vals / max_denom)
  
  # Anchor in the lower-left of the background map
  leg_x <- unname(bb["xmin"] + 0.08 * (bb["xmax"] - bb["xmin"]))
  leg_y <- unname(bb["ymin"] + 0.10 * (bb["ymax"] - bb["ymin"]))
  
  p <- p + geom_scatterpie_legend(
    radius  = leg_r,
    x = leg_x, y = leg_y,
    n = length(leg_r),
    labeller = function(r) format(round(max_denom * (r / max_radius)^2), big.mark = ",")
  )
  
  p
}



