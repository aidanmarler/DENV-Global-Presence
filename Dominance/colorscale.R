#other_cats <- setdiff(, c())

# Auto-generate colors for the remaining categories
states = c("1", "2", "3", "4", "12", "13", "14", "23", "24", "34")
sero_colors <- scales::hue_pal()(length(states))
names(sero_colors) <- states

states = c("1", "2", "3", "4", "12", "13", "14", "23", "24", "34", "non-dominant", "co-circulation")

# Build the full named color vector
dom_colors <- c(
  "1" = "#ff99aa",
  "2" = "#ffff66",
  "3" = "#66ff77",
  "4" = "#66ccff",
  "12" = "#bb5500",
  "13" = "#772522",
  "14" = "#7722aa",
  "23" = "#88cb11",
  "24" = "#116633",
  "34" = "#008870",
  "non-dominant" = "grey80",
  "co-circulation" = "grey30"
)
