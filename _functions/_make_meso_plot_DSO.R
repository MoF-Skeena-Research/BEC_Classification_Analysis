make_meso_plot <- function(value,
                           plot.env3,
                           plot.env,
                           level           = "working_alliance",
                           max_bar_height  = 2,
                           text_size       = 1.9,     # mm, about 5.4 pt
                           short_labels    = FALSE,   # TRUE: "Depression" becomes "Depr."
                           show_boundaries = TRUE,    # dashed dividers, drawn only up to the ground
                           save_path       = NULL,
                           width           = 2.4,
                           height          = 1.2) {
  
  meso_order <- c("Crest", "Upper", "Middle", "Lower", "Toe", "Level", "Depression")
  
  dat <- plot.env3 %>%
    left_join(
      plot.env %>%
        dplyr::select(PlotNumber, MesoSlopePosition) %>%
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
    filter(.data[[level]] == .env$value)
  
  if (nrow(dat) == 0) stop("No plots found for ", level, " = ", value)
  
  alliance_plots <- dat %>% distinct(PlotNumber, MesoSlopePosition_clean)
  
  shown <- c(Crest = "Crest", Upper = "Upper", Middle = "Middle", Lower = "Lower",
             Toe = "Toe", Level = "Level",
             Depression = if (short_labels) "Depr." else "Depression")
  
  meso <- alliance_plots %>%
    filter(!is.na(MesoSlopePosition_clean)) %>%
    count(MesoSlopePosition_clean, name = "n") %>%
    complete(MesoSlopePosition_clean = meso_order, fill = list(n = 0)) %>%
    mutate(percentage = 100 * n / max(sum(n), 1),
           position   = factor(MesoSlopePosition_clean, levels = meso_order)) %>%
    arrange(position) %>%
    mutate(x       = seq(0.5, 6.5, by = 1),
           bar_top = percentage / 100 * max_bar_height,
           pct_txt = ifelse(percentage > 0 & percentage < 1, "<1%", paste0(round(percentage), "%")),
           label   = paste0("<b>", shown[as.character(position)], "</b><br>", pct_txt))
  
  # Hillslope profile, compressed vertically (baseline at y = 0)
  profile_points <- data.frame(
    x = c(0, 0.35, 0.8, 1, 1.4, 2, 2.7, 3.5, 4.2, 5, 5.5, 6, 6.3, 6.7, 7),
    y = c(6.5, 6.8, 6.7, 6.4, 5.8, 5.0, 4.1, 3.3, 2.7, 2.2, 2.15, 2.15, 1.9, 1.4, 1.5)
  )
  profile_points$y <- (profile_points$y - 1.4) * 0.45 + 0.35
  curve <- as.data.frame(spline(profile_points$x, profile_points$y, n = 300))
  names(curve) <- c("x", "y")
  
  boundaries <- data.frame(x = 1:6)
  boundaries$yend <- approx(curve$x, curve$y, xout = boundaries$x)$y
  
  p <- ggplot() +
    geom_ribbon(data = curve, aes(x = x, ymin = 0, ymax = y), fill = "grey95") +
    geom_rect(data = meso,
              aes(xmin = x - 0.5, xmax = x + 0.5, ymin = 0, ymax = bar_top),
              fill = "grey65", colour = "white", linewidth = 0.3) +
    (if (show_boundaries)
      geom_segment(data = boundaries, aes(x = x, xend = x, y = 0, yend = yend),
                   linetype = "dashed", colour = "grey45", linewidth = 0.25)
     else NULL) +
    geom_line(data = curve, aes(x = x, y = y), colour = "grey15", linewidth = 0.45) +
    geom_hline(yintercept = 0, colour = "grey15", linewidth = 0.3) +
    ggtext::geom_richtext(data = meso, aes(x = x, y = -0.12, label = label),
                          size = text_size, vjust = 1, fill = NA, label.color = NA,
                          label.padding = grid::unit(rep(0, 4), "pt")) +
    coord_cartesian(xlim = c(0, 7), ylim = c(-1.25, 3.0), expand = FALSE, clip = "off") +
    theme_void() +
    theme(plot.margin = margin(1, 3, 1, 1))
  
  if (!is.null(save_path)) {
    dir.create(dirname(save_path), recursive = TRUE, showWarnings = FALSE)
    ggsave(save_path, plot = p, width = width, height = height, units = "in", dpi = 300, bg = "white")
  }
  
  p
}