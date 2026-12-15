## CHANGES TO THE ORIGINAL _draw_ss_edatope()
# Added option to choose the grouping level: bgc, alliance, or association
#   (level = "bgc" / "alliance" / "assoc"; value = the name to plot, replaces bgc.choose)
# Added option to look at individual site series (total = FALSE) or an
#   alliance-level (or bgc/assoc-level) total (total = TRUE)
# Changed data source from plot.env to plot.env3
# Changed MoistureRegime/NutrientRegime to rSMR/SNR (the column names in plot.env3)
# Converted numeric SNR (1-5) to letters (A-E) to match the grid; SNR 6 has no letter
#   and is counted in the NAs
# Added by = "PlotNumber" to the left_join
# Removed bgc from edatopic_default and su_working, since bgc.choose no longer exists
# Layout uses min(4, n) columns so a single (total) panel isn't squeezed into 4 columns
# Plot title now shows the level and value (e.g. "alliance: CWH_HwBa_mesic")
#
# REQUIRES a plot-level `su` table with PlotNumber, SiteUnit, bgc, alliance, assoc:
#   su.plots <- plot.env3 %>%
#     dplyr::select(PlotNumber, SiteUnit, bgc,
#                   alliance = working_alliance,
#                   assoc    = working_association) %>%
#     dplyr::distinct()

draw_alliance_edatope <- function(plot.env3, su, value,
                                  level     = "bgc",
                                  total     = FALSE,
                                  smr_col   = "aSMR",                    # "aSMR" (modelled) or "rSMR" (field-assessed)
                                  smr_round = c("nearest", "floor"),     # how half-steps (e.g. 3.5) are placed on the grid
                                  smr_lab   = "Soil Moisture Regime",    # "Actual Soil Moisture Regime" if you prefer
                                  snr_lab   = "Soil Nutrient Regime",
                                  fixed     = TRUE,                     # TRUE = square tiles (leaves white space)
                                  tile_text = 2.3,                       # mm, about 6.5 pt
                                  text_size = 7) {
  
  smr_round <- match.arg(smr_round)
  if (!smr_col %in% names(plot.env3)) stop("Column not found in plot.env3: ", smr_col)
  
  su2 <- su %>% dplyr::filter(.data[[level]] == .env$value)
  
  if (total) {
    su2 <- su2 %>%
      dplyr::distinct(PlotNumber) %>%
      dplyr::mutate(SiteUnit = paste0(value, " (all site series)"))
  }
  
  # Plot-level moisture (as whole steps 0-8) and nutrient (A-E) classes
  edatopic <- plot.env3 %>%
    dplyr::transmute(
      PlotNumber,
      rSMR = suppressWarnings(as.numeric(.data[[smr_col]])),
      SNR  = c("A", "B", "C", "D", "E")[as.numeric(SNR)]     # SNR 6 has no letter, counted as missing
    ) %>%
    dplyr::mutate(rSMR = if (smr_round == "nearest") floor(rSMR + 0.5) else floor(rSMR)) %>%
    dplyr::distinct()
  
  bgc_working <- su2 %>%
    dplyr::left_join(edatopic, by = "PlotNumber") %>%
    dplyr::filter(!is.na(rSMR), !is.na(SNR)) %>%
    dplyr::mutate(rSMR = as.character(rSMR), edatope = paste0(rSMR, SNR)) %>%
    dplyr::count(SiteUnit, rSMR, SNR, edatope, name = "edatopic")
  
  good_snr <- c("A", "B", "C", "D", "E")
  good_smr <- 0:8
  
  su_tables <- list()
  
  for (su.choose in unique(bgc_working$SiteUnit)) {
    
    edatopic_default <- expand.grid(SNR = good_snr, rSMR = good_smr) %>%
      as.data.frame() %>%
      dplyr::mutate(SiteUnit = su.choose,
                    edatope  = paste0(rSMR, SNR),
                    edatopic = 0L,
                    rSMR     = as.character(rSMR))
    
    su_working <- bgc_working %>%
      dplyr::filter(SiteUnit == su.choose, SNR %in% good_snr, rSMR %in% good_smr) %>%
      dplyr::mutate(edatopic = as.integer(edatopic)) %>%
      dplyr::select(SiteUnit, SNR, rSMR, edatope, edatopic) %>%
      rbind(edatopic_default) %>%
      dplyr::group_by(edatope) %>%
      dplyr::slice_max(edatopic, n = 1, with_ties = FALSE) %>%
      dplyr::ungroup() %>%
      dplyr::select(rSMR, SNR, edatopic) %>%
      tidyr::spread(SNR, edatopic) %>%
      dplyr::arrange(as.numeric(rSMR)) %>%
      tibble::column_to_rownames("rSMR")
    
    su_working[su_working == 0] <- ""
    
    p <- ggplot(
      su_working %>%
        tibble::rownames_to_column("rSMR") %>%
        tidyr::pivot_longer(-rSMR, names_to = "SNR", values_to = "value"),
      aes(x = SNR, y = rSMR, fill = as.numeric(value))
    ) +
      geom_tile(color = "black", linewidth = 0.25) +
      geom_text(aes(label = value), size = tile_text) +
      scale_fill_gradient(low = "white", high = "steelblue", na.value = "white") +
      scale_x_discrete(drop = FALSE, limits = good_snr, position = "bottom") +
      scale_y_discrete(drop = FALSE, limits = rev(as.character(good_smr))) +
      (if (fixed) coord_fixed() else NULL) +
      labs(x = snr_lab, y = smr_lab) +
      theme_minimal(base_size = text_size) +
      theme(legend.position = "none",
            panel.grid      = element_blank(),
            axis.title      = element_text(size = text_size, face = "bold"),
            axis.title.x    = element_text(size = text_size, face = "bold", margin = margin(t = 2)),
            axis.title.y    = element_text(size = text_size, face = "bold", margin = margin(r = 2)),
            axis.text       = element_text(size = text_size - 1),
            plot.margin     = margin(0, 2, 0, 0))
    
    su_tables[[length(su_tables) + 1]] <- p
  }
  
  if (length(su_tables) == 0) return(NULL)
  
  n    <- length(su_tables)
  ncol <- min(4, n)
  patchwork::wrap_plots(su_tables, ncol = ncol)
}