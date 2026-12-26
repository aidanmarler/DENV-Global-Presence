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


cs$blueScale <- function(type = c(), ...) {
  opts <- list(palette = "YlGnBu", direction = 1)
  scale <- scale_fill_distiller
  if ("bin" %in% type) scale <- scale_fill_fermenter
  if ("percent" %in% type) {opts <- modifyList(opts, list(
    limits = c(0, 1),
    labels = scales::label_percent(),
    oob = scales::squish
  ))}
  if ("log" %in% type) {opts <- modifyList(opts, list(
    transform = "log10"
  ))}
  do.call(scale, modifyList(opts, list(...)))
}

cs$cont_log <- scale_fill_distiller(
  palette = "YlGnBu",
  direction = 1,
  transform = "log10"
)

cs$cont_percent <-  scale_fill_distiller(
  palette = "YlGnBu",
  direction = 1,
  transform = "log10",
  limits = c(0, 1),
  labels = scales::label_percent(),
  oob = scales::squish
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
#works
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

#broken
cs$denv_pattern <- function(name = "Serotype") {
  base  <- RColorBrewer::brewer.pal(4, "Set2")
  pairs <- combn(4, 2)   # 12, 13, 14, 23, 24, 34
  
  keys   <- c(1:4, paste0(pairs[1, ], pairs[2, ]), "co-circulation", "non-dominant")
  labels <- c(1:4, paste0(pairs[1, ], pairs[2, ]), "co-circulation", "non-dominant")
  
  fill    <- setNames(c(base, base[pairs[1, ]], "grey30", "grey80"), keys)
  stripe  <- setNames(c(base, base[pairs[2, ]], "grey30", "grey80"), keys)
  pattern <- setNames(rep(c("none", "stripe", "none"), c(4, 6, 2)), keys)
  
  list(
    scale_fill_manual(name = name, values = fill, limits = keys, labels = labels),
    scale_pattern_manual(name = name, values = pattern, limits = keys, labels = labels),
    scale_pattern_fill_manual(name = name, values = stripe, limits = keys, labels = labels)
  )
}

cs$blue <- RColorBrewer::brewer.pal(9, "Blues")[7]

cs$red <- RColorBrewer::brewer.pal(9, "Reds")[5]

