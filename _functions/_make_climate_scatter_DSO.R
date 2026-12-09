make_climate_scatter <- function(alliance,
                                 data,                                # plot.env3
                                 level       = "working_alliance",
                                 x           = "MAP",
                                 y           = "MAT",
                                 x_lab       = "MAP (mm)",
                                 y_lab       = "MAT (\u00b0C)",
                                 unit_colour = "forestgreen",         # use "black" to match your original
                                 text_size   = 5,
                                 point_size  = 0.7) {
  
  all_plots <- data %>%
    distinct(PlotNumber, .keep_all = TRUE) %>%
    filter(!is.na(.data[[x]]), !is.na(.data[[y]]))
  
  unit <- all_plots %>% filter(.data[[level]] == .env$alliance)
  if (nrow(unit) == 0) stop("No plots with ", x, " and ", y, " for ", level, " = ", alliance)
  
  ggplot(mapping = aes(x = .data[[x]], y = .data[[y]])) +
    geom_point(data = all_plots, colour = "grey50", alpha = 0.08, size = point_size) +
    geom_point(data = unit,      colour = unit_colour, alpha = 0.8, size = point_size * 1.4) +
    scale_x_continuous(n.breaks = 3) +
    scale_y_continuous(n.breaks = 3) +
    labs(x = x_lab, y = y_lab) +
    theme_classic(base_size = text_size) +
    theme(axis.line         = element_blank(),
          panel.border      = element_rect(colour = "grey30", fill = NA, linewidth = 0.3),
          axis.ticks        = element_line(linewidth = 0.2),
          axis.ticks.length = unit(1, "pt"),
          axis.title        = element_text(size = text_size),
          axis.text         = element_text(size = text_size),
          aspect.ratio      = 1,
          plot.margin       = margin(2, 2, 2, 2))
}

make_climate_summary <- function(alliance, plot.env3, su.env, vars,
                                 widths = c(1.25, 1)) {
  radar   <- make_climate_radar(alliance, data = su.env, vars = vars, level = "alliance")
  scatter <- make_climate_scatter(alliance, plot.env3)
  radar + scatter + plot_layout(widths = widths)
}