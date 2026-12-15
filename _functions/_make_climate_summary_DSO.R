make_climate_scatter <- function(alliance,
                                 data,
                                 level       = "working_alliance",
                                 x           = "MAP",
                                 y           = "MAT",
                                 x_lab       = "MAP (1000 mm)",
                                 y_lab       = "MAT (\u00b0C)",
                                 text_size   = 5,
                                 point_size  = 0.7) {
  
  all_plots <- data %>%
    distinct(PlotNumber, .keep_all = TRUE) %>%
    filter(
      !is.na(.data[[x]]),
      .data[[x]] > 0,
      !is.na(.data[[y]])
    ) %>%
    mutate(x_log = log(.data[[x]]))
  
  unit <- all_plots %>%
    filter(.data[[level]] == .env$alliance)
  
  if (nrow(unit) == 0) {
    stop("No plots with positive ", x, " and ", y,
         " for ", level, " = ", alliance)
  }
  
  ggplot(mapping = aes(x = x_log, y = .data[[y]])) +
    
    geom_point(
      data = all_plots,
      colour = "grey50",
      alpha = 0.08,
      size = point_size
    ) +
    
    geom_point(
      data = unit,
      shape = 21,
      fill = "green4",
      colour = "black",
      stroke = 0.15,
      alpha = 0.8,
      size = point_size * 1.4
    ) +
    
    scale_x_continuous(
      breaks = log(c(500, 1000, 2000, 4000, 8000)),
      labels = c("0.5", "1", "2", "4", "8")
    ) +
    
    scale_y_continuous(n.breaks = 3) +
    
    labs(
      x = x_lab,
      y = y_lab
    ) +
    
    theme_classic(base_size = text_size) +
    
    theme(
      axis.line         = element_blank(),
      panel.border      = element_rect(
        colour = "grey30",
        fill = NA,
        linewidth = 0.3
      ),
      axis.ticks        = element_line(linewidth = 0.2),
      axis.ticks.length = unit(1, "pt"),
      axis.title        = element_text(size = text_size, face = "bold"),
      axis.text         = element_text(size = text_size),
      aspect.ratio      = 1,
      plot.margin       = margin(2, 2, 2, 2)
    )
}
# Row of small violin panels: this alliance's plots vs. all plots
make_climate_violins <- function(alliance,
                                 data,                                # plot.env3
                                 level       = "working_alliance",
                                 vars        = c(CMD.site = "CMD (mm)",
                                                 PAS_an   = "PAS (mm)",
                                                 Tmin_wt  = "Tmin wt (\u00b0C)"),   # column = axis title
                                 text_size   = 6,
                                 unit_colour = "green4",
                                 band_colour = "grey75") {
  
  absent <- setdiff(names(vars), names(data))
  if (length(absent) > 0) stop("Columns not found in data: ", paste(absent, collapse = ", "))
  
  all_plots <- data %>% distinct(PlotNumber, .keep_all = TRUE)
  unit      <- all_plots %>% filter(.data[[level]] == .env$alliance)
  if (nrow(unit) == 0) stop("No plots found for ", level, " = ", alliance)
  
  iqr_fun <- function(x) data.frame(y    = median(x, na.rm = TRUE),
                                    ymin = quantile(x, 0.25, na.rm = TRUE),
                                    ymax = quantile(x, 0.75, na.rm = TRUE))
  
  panel <- function(v, lab) {
    prov_mean <- mean(all_plots[[v]], na.rm = TRUE)
    q <- quantile(all_plots[[v]], c(0.25, 0.75), na.rm = TRUE)
    
    ggplot(unit, aes(x = 1, y = .data[[v]], group = 1)) +
      annotate("rect", xmin = 0.3, xmax = 1.7, ymin = q[[1]], ymax = q[[2]],
               fill = band_colour, alpha = 0.5) +
      geom_hline(yintercept = prov_mean, linetype = "dashed",
                 colour = "grey25", linewidth = 0.25) +
      geom_violin(fill = unit_colour, alpha = 0.5, colour = NA,
                  width = 0.9, scale = "width", na.rm = TRUE) +
      stat_summary(fun.data = iqr_fun, geom = "linerange",
                   colour = "grey10", linewidth = 0.5) +
      stat_summary(fun = median, geom = "point", colour = "grey10", size = 0.8) +
      scale_x_continuous(limits = c(0.3, 1.7), breaks = NULL) +
      scale_y_continuous(n.breaks = 3) +
      labs(x = NULL, y = lab) +
      theme_classic(base_size = text_size) +
      theme(axis.line         = element_blank(),
            panel.border      = element_rect(colour = "grey30", fill = NA, linewidth = 0.3),
            axis.ticks.x      = element_blank(),
            axis.ticks.y      = element_line(linewidth = 0.2),
            axis.ticks.length = unit(1, "pt"),
            axis.text.y       = element_text(size = text_size),
            axis.title.y      = element_text(size = text_size, face = "bold",
                                             margin = margin(r = 2)),
            aspect.ratio      = 1,
            plot.margin       = margin(1, 3, 1, 1))
  }
  
  wrap_plots(mapply(panel, names(vars), unname(vars), SIMPLIFY = FALSE), nrow = 1)
}

# Scatter on top, violins underneath
make_climate_summary <- function(alliance, plot.env3,
                                 vars      = c(CMD.site = "CMD (mm)",
                                               PAS_an   = "PAS (mm)",
                                               Tmin_wt  = "Tmin wt (\u00b0C)"),
                                 heights   = c(1, 0.4),
                                 text_size = 6) {
  
  sc <- make_climate_scatter(alliance, plot.env3, text_size = text_size)
  vl <- make_climate_violins(alliance, plot.env3, vars = vars, text_size = text_size)
  
  sc / vl + plot_layout(heights = heights)
}