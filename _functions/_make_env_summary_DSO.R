make_env_violins <- function(alliance,
                             data,
                             level       = "working_alliance",
                             vars        = c(Elevation = "Elevation (m)",
                                             SlopeGradient = "Slope (%)"),
                             text_size   = 5,                # pt, readable but tiny
                             unit_colour = "forestgreen",
                             band_colour = "grey75") {
  
  all_plots <- data %>% distinct(PlotNumber, .keep_all = TRUE)
  unit      <- all_plots %>% filter(.data[[level]] == .env$alliance)
  if (nrow(unit) == 0) stop("No plots found for ", level, " = ", alliance)
  
  panel <- function(v, lab) {
    prov_mean <- mean(all_plots[[v]], na.rm = TRUE)
    q <- quantile(all_plots[[v]], c(0.25, 0.75), na.rm = TRUE)
    
    ggplot(unit, aes(x = 1, y = .data[[v]])) +
      annotate("rect", xmin = 0.3, xmax = 1.7, ymin = q[[1]], ymax = q[[2]],
               fill = band_colour, alpha = 0.5) +
      geom_hline(yintercept = prov_mean, linetype = "dashed",
                 colour = "grey25", linewidth = 0.25) +
      geom_violin(fill = unit_colour, alpha = 0.5, colour = NA,
                  width = 0.8, scale = "width", na.rm = TRUE) +
      stat_summary(fun = median, geom = "point", colour = "grey10", size = 0.5) +
      scale_x_continuous(limits = c(0.3, 1.7), breaks = NULL) +
      scale_y_continuous(n.breaks = 3) +                         # only 3 axis labels
      labs(x = NULL, y = NULL, title = lab) +
      theme_classic(base_size = text_size) +
      theme_classic(base_size = text_size) +
      theme(axis.line        = element_blank(),
            panel.border     = element_rect(colour = "grey30", fill = NA, linewidth = 0.3),
            axis.ticks       = element_line(linewidth = 0.2),
            axis.ticks.length = unit(1, "pt"),
            axis.text.y      = element_text(size = text_size),
            plot.title       = element_text(size = text_size, face = "bold",
                                            hjust = 0.5, margin = margin(b = 1)),
            plot.margin      = margin(0, 2, 0, 0))
  }
  
  mapply(panel, names(vars), unname(vars), SIMPLIFY = FALSE)
}

make_env_summary <- function(alliance, plot.env3, plot.env,
                             heights   = c(1.6, 1),
                             widths    = c(1, 1, 1),
                             text_size = 5.5,
                             meso_text = 1.7)  {
  
  vl   <- make_env_violins(alliance, plot.env3, text_size = text_size)
  asp  <- make_aspect_plot(alliance, plot.env3, bar_col = "grey40", label_size = text_size - 0.5)
  meso <- make_meso_plot(alliance, plot.env3, plot.env, text_size = meso_text)
  
  top <- (vl[[1]] | vl[[2]] | asp) + plot_layout(widths = widths)
  top / meso + plot_layout(heights = heights)
}