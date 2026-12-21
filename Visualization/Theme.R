### Themes ###
title_font <- element_text(
  family = "serif",
  #face = "bold",
  size = 20,
  hjust = 0.5
)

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
    plot.title = title_font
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

cs$denv_color <- function(prefix = "DEN") {
  cols <- paste0(prefix, 1:4)
  scale_color_brewer(
    name = "Serotype",
    palette = "Set2",
    limits  = cols,
    labels  = 1:4,
    drop    = FALSE
  )
}

cs$denv_fill <- function(prefix = "DEN") {
  cols <- paste0(prefix, 1:4)
  scale_fill_brewer(
    name = "Serotype",
    palette = "Set2",
    limits  = cols,
    labels  = 1:4,
    drop    = FALSE
  )
}

cs$blue <- RColorBrewer::brewer.pal(9, "Blues")[7]

cs$red <- RColorBrewer::brewer.pal(9, "Reds")[5]

