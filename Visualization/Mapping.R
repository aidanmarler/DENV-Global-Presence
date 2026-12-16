# get world ISOs
geodata_path("user_data_dir")

world_sf <- world(resolution = 5, level = 0, path = geodata_path()) %>%
  st_as_sf()

get_map_sf <- function(df) {
  codes <- unique(na.omit(as.character(df$iso)))
  
  Map(function(code) {
    gadm(code,
         level = 0,
         resolution = 2,
         path = geodata_path()
    ) %>%
      st_as_sf() %>%
      mutate(iso = code)
  }, 
  codes) %>%
  bind_rows() %>%
  left_join(df, by = "iso")
}


plot_map <- function(sf, fill, global){
  projection <- if (global) "EPSG:8857" else "EPSG:4326"
  
  
  # bounding box inwith padding
  bb <- sf %>%
    st_transform(projection) %>%
    st_bbox()
  pad <- 0.05 * max(bb["xmax"] - bb["xmin"], bb["ymax"] - bb["ymin"])
  
  p <- ggplot() +
    geom_sf(data = world_sf, fill = "grey96", color = "grey96") +
    geom_sf(data = sf, aes(fill = {{fill}}), color="grey96", linewidth = 0.2) +
    coord_sf(
      crs = projection,
      xlim = c(bb[["xmin"]] - pad, bb[["xmax"]] + pad),
      ylim = c(bb[["ymin"]] - pad, bb[["ymax"]] + pad),
      expand = FALSE
    ) +
    theme_minimal() +
    theme(
      axis.text = element_blank(),
      axis.title = element_blank(),
      panel.grid = element_blank(),
      plot.title = element_text(
        family = "serif",
        #face = "bold",
        size = 24,
        hjust = 0.5
      ),
      plot.margin = margin(t = 0, r = 0, b = 0, l = 0)
    )
    
  
  return(p)
}
