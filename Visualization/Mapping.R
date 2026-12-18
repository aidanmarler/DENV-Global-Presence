### Themes ###
theme_clean <- theme_minimal() + 
  theme(
    panel.grid = element_blank(),
    plot.title = title_font,
    axis.ticks = element_line(color = "grey50"),
    axis.ticks.length = unit(5, "pt")
  )

theme_map <- theme_minimal() + 
  theme(
    axis.text = element_blank(),
    axis.title = element_blank(),
    panel.grid = element_blank(),
    plot.title = title_font,
  )




### Color Scales ###

cs <- list()

cs$cont_log <- scale_fill_distiller(
    palette = "YlGnBu",
    direction = 1,
    transform = "log10"
  )

cs$bin_log <- scale_fill_fermenter(
  palette = "YlGnBu",
  direction = 1,
  transform = "log10"
)

cs$cont <- scale_fill_distiller(
  palette = "YlGnBu",
  direction = 1
)

cs$bin <- scale_fill_fermenter(
  palette = "YlGnBu",
  direction = 1,
)

cs$bin_log_skip <- binned_scale(
  aesthetics = "fill",
  palette = function(x) RColorBrewer::brewer.pal(length(x) + 1, "YlGnBu")[-1],
  transform = "log10",
  labels = scales::label_comma(),
  name = "Frequency",
  guide = "coloursteps"
)

cs$denv_color <- scale_color_brewer(palette = "Set2")
cs$denv_fill <- scale_fill_brewer(palette = "Set2")

cs$blue <- RColorBrewer::brewer.pal(9, "Blues")[7]

cs$red <- RColorBrewer::brewer.pal(9, "Reds")[5]



### Maps ###

# get world ISOs
geodata_path("user_data_dir")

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

title_font <- element_text(
  family = "serif",
  #face = "bold",
  size = 20,
  hjust = 0.5
)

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
    theme_map
    
  
  return(p)
}




### Plotting ###

serotype_proportions <- function(df) {
  counts <- paste0("DEN", 1:4)
  ggplot(df, aes(x=year, y=counts)) +
    geom_tile()
}


serotypeHeatmap <- function(df, title, label, denominator = 1, log = TRUE, cols = paste0("DEN", 1:4)){
  
  minY <- min(df$year)
  maxY <- max(df$year)
  
  long <- df %>%
    pivot_longer(cols = all_of(cols),
                 names_to = "serotype",
                 values_to = "count") %>%
    mutate(
      value = count / {{ denominator }},
      serotype = factor(serotype, levels = rev(cols), labels = rev(1:4))
    )
  
  if (log) s <- cs$cont_log
  if (!log) s <- cs$cont
  
  p <- ggplot(long, aes(x = year, y = serotype, fill = value)) +
    geom_tile() +
    s +
    theme_clean +
    labs(x = "Year", y = "DENV serotype", fill = label, title = title)
  
  return(p)
  
}

serotypeTimeline <- function(df, title, label, denominator = 1, log = TRUE, cols = paste0("DEN", 1:4)){
  
  minY <- min(df$year)
  maxY <- max(df$year)
  
  long <- df %>%
    pivot_longer(cols = all_of(cols),
                 names_to = "serotype",
                 values_to = "count") %>%
    mutate(
      value = count / {{ denominator }},
      serotype = factor(serotype, levels = cols, labels = (1:4))
    )
  
  p <- ggplot(long, aes(x = year, y = value, color = serotype, fill = serotype)) +
    #geom_line(linewidth = 1) +
    geom_area()+
    theme_clean +
    cs$denv_fill +
    cs$denv_color +
    labs(x = "Year", y = label, fill = "DENV Serotype", color = "DENV Serotype", title = title)
  
  
  ratio <- (max(long$value) <= 1)
  # 
  # if (log) {p <- p + scale_y_log10()} 
  if (ratio) {p <- p + scale_y_continuous(labels = scales::label_percent())} 
  # else {p <- p + scale_y_continuous()}
  # 
  
  return(p)
  
}

