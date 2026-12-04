aspect_mini <- function(df, min_slope = 5, bar_col = "black", label_size = 7) {
  
  compass <- c("N", "NE", "E", "SE", "S", "SW", "W", "NW")
  
  asp <- df %>%
    filter(!is.na(Aspect), Aspect >= 0, Aspect <= 360, SlopeGradient >= min_slope) %>%
    mutate(bin = factor(compass[floor(((Aspect + 22.5) %% 360) / 45) + 1],
                        levels = compass)) %>%
    count(bin, .drop = FALSE)
  
  ggplot(asp, aes(bin, n)) +
    geom_col(fill = bar_col, width = 1, colour = "white", linewidth = 0.2) +
    coord_polar(start = -pi / 8) +
    labs(x = NULL, y = NULL) +
    theme_void(base_size = 8) +
    theme(axis.text.x = element_text(size = label_size),
          panel.grid.major.x = element_line(colour = "grey85", linewidth = 0.2),
          plot.margin = margin(1, 1, 1, 1))
}

make_aspect_plot <- function(alliance,
                             plot.env3,
                             level     = "working_alliance",
                             min_slope = 5,
                             bar_col   = "black",
                             label_size = 7) {
  
  dat <- plot.env3 %>%
    filter(.data[[level]] == alliance) %>%
    distinct(PlotNumber, .keep_all = TRUE)
  
  if (nrow(dat) == 0) stop("No plots found for ", level, " = ", alliance)
  
  aspect_mini(dat, min_slope = min_slope, bar_col = bar_col, label_size = label_size)
}