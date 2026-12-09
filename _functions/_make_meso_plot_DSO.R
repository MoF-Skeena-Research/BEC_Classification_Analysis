# Need to clean up the data reading step so that "plot.env3" doesn't need to be loaded to run this necessarily. Or needs to be set up properly in other script. 

meso_order <- c("Crest", "Upper", "Middle", "Lower", "Toe", "Level", "Depression")

make_meso_plot <- function(value,
                           plot.env3,
                           plot.env,
                           level          = "working_alliance",
                           max_bar_height = 4,
                           text_size      = 3.2,    # ~9 pt, matches the report body text
                           save_path      = NULL,   # e.g. "DSO_outputs/CWH_HwBa_mesic_meso.png"
                           width          = 7.3,
                           height         = 2.3,
                           show_env_text = FALSE,    # elevation/slope line under the plot
                           show_subtitle = FALSE)    # "alliance | n = ..." line above the plot) 
  {
  
  # ---- 1. Join and clean mesoslope position (does not modify plot.env3 in your session) ----
  dat <- plot.env3 %>%
    left_join(
      plot.env %>%
        select(PlotNumber, MesoSlopePosition) %>%
        distinct(PlotNumber, .keep_all = TRUE),
      by = "PlotNumber"
    ) %>%
    mutate(
      MesoSlopePosition_clean = toupper(trimws(as.character(MesoSlopePosition))),
      MesoSlopePosition_clean = case_when(
        MesoSlopePosition_clean == "CR" ~ "Crest",
        MesoSlopePosition_clean == "UP" ~ "Upper",
        MesoSlopePosition_clean == "MD" ~ "Middle",
        MesoSlopePosition_clean == "LW" ~ "Lower",
        MesoSlopePosition_clean == "TO" ~ "Toe",
        MesoSlopePosition_clean == "LV" ~ "Level",
        MesoSlopePosition_clean == "DP" ~ "Depression",
        TRUE ~ NA_character_
      )
    ) %>%
    filter(.data[[level]] == value)
  
  if (nrow(dat) == 0) stop("No plots found for ", level, " = ", value)
  
  # ---- 2. Elevation and slope summary ----
  rng <- function(x) if (all(is.na(x))) c(NA, NA, NA) else
    c(mean(x, na.rm = TRUE), min(x, na.rm = TRUE), max(x, na.rm = TRUE))
  fmt <- function(v, unit) if (is.na(v[1])) "NA" else
    paste0(round(v[1]), unit, " (", round(v[2]), "\u2013", round(v[3]), unit, ")")
  
  env_label <- paste0(
    "**Elevation** ", fmt(rng(dat$Elevation), " m"), "    ",
    "**Slope** ",     fmt(rng(dat$SlopeDeg),  "\u00b0")
  )
  
  # ---- 3. Percentage of plots in each position ----
  alliance_plots <- dat %>% distinct(PlotNumber, MesoSlopePosition_clean)
  
  meso_labels <- alliance_plots %>%
    filter(!is.na(MesoSlopePosition_clean)) %>%
    count(MesoSlopePosition_clean, name = "n") %>%
    complete(MesoSlopePosition_clean = meso_order, fill = list(n = 0)) %>%
    mutate(
      percentage = 100 * n / sum(n),
      position   = factor(MesoSlopePosition_clean, levels = meso_order)
    ) %>%
    arrange(position) %>%
    mutate(
      position = as.character(position),
      x        = seq(0.5, 6.5, by = 1),
      bar_top  = 0.4 + percentage / 100 * max_bar_height
    )
  
  # ---- 4. Hillslope profile ----
  profile_points <- data.frame(
    x = c(0, 0.35, 0.8, 1, 1.4, 2, 2.7, 3.5, 4.2, 5, 5.5, 6, 6.3, 6.7, 7),
    y = c(6.5, 6.8, 6.7, 6.4, 5.8, 5.0, 4.1, 3.3, 2.7, 2.2, 2.15, 2.15, 1.9, 1.4, 1.5)
  )
  curve <- as.data.frame(spline(profile_points$x, profile_points$y, n = 300))
  names(curve) <- c("x", "y")
  
  boundaries   <- data.frame(x = 1:6)
  n_plots      <- n_distinct(alliance_plots$PlotNumber)
  n_classified <- sum(!is.na(alliance_plots$MesoSlopePosition_clean))
  
  # ---- 5. Plot ----
  p <- ggplot() +
    geom_ribbon(data = curve, aes(x = x, ymin = 0.4, ymax = y), fill = "grey95") +
    geom_rect(data = meso_labels,
              aes(xmin = x - 0.5, xmax = x + 0.5, ymin = 0.4, ymax = bar_top),
              fill = "grey65", colour = "white", linewidth = 0.5) +
    geom_segment(data = boundaries, aes(x = x, xend = x, y = 0.4, yend = 7.8),
                 linetype = "dashed", colour = "grey40", linewidth = 0.4) +
    geom_line(data = curve, aes(x = x, y = y), colour = "grey15", linewidth = 0.6) +
    geom_hline(yintercept = 0.4, colour = "grey15", linewidth = 0.4) +
    geom_text(data = meso_labels,
              aes(x = x, y = bar_top + 0.12, label = paste0(round(percentage), "%")),
              size = text_size) +
    geom_text(data = meso_labels,
              aes(x = x, y = 7.3, label = position),
              size = text_size, fontface = "bold") +
    (if (show_env_text) annotate("richtext", x = 3.5, y = -0.3, label = env_label,
                                 fill = NA, label.color = NA, size = text_size) else NULL) +
    scale_x_continuous(limits = c(0, 7), expand = c(0, 0)) +
    scale_y_continuous(limits = if (show_env_text) c(-0.8, 8) else c(0.2, 7.8), expand = c(0, 0)) +
    labs(subtitle = if (show_subtitle) paste0(value, " | n = ", n_plots, " plots (", n_classified, " classified)") else NULL) +
    theme_void() +
    theme(plot.margin = margin(5, 5, 5, 5),
          plot.subtitle = element_text(size = text_size * .pt, hjust = 0.5))
  
  # ---- 6. Optional save ----
  if (!is.null(save_path)) {
    dir.create(dirname(save_path), recursive = TRUE, showWarnings = FALSE)
    ggsave(save_path, plot = p, width = width, height = height,
           units = "in", dpi = 300, bg = "white")
  }
  
  p
}