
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
  
  ratio <- (max(long$value) <= 1)
  if (ratio) s <- cs$blueScale(c("percent"))
  
  
  p <- ggplot(long, aes(x = year, y = serotype, fill = value)) +
    geom_tile() +
    s +
    theme_clean +
    labs(x = "Year", y = "DENV serotype", fill = label, title = title)
  
  return(p)
  
}

serotypeTimeline <- function(df, title, label, type, denominator = 1, log = TRUE, cols = paste0("DEN", 1:4)){
  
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
  
  if (type == "line") geom <- geom_line(linewidth = 1) 
  if (type == "area") geom <- geom_area()
  
  p <- ggplot(long, aes(x = year, y = value, color = serotype, fill = serotype)) +
    geom + 
    theme_clean +
    cs$denv_fill("") +
    cs$denv_color("") +
    labs(x = "Year", y = label, fill = "DENV Serotype", color = "DENV Serotype", title = title)
  
  
  ratio <- (max(long$value) <= 1)
  # 
  # if (log) {p <- p + scale_y_log10()} 
  if (ratio) {p <- p + scale_y_continuous(labels = scales::label_percent())} 
  # else {p <- p + scale_y_continuous()}
  # 
  
  return(p)
  
}
