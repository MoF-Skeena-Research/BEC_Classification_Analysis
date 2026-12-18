## CHANGES TO THE ORIGINAL _draw_ss_edatope()
# Added option to choose the grouping level: bgc, alliance, or association
#   (level = "bgc" / "alliance" / "assoc"; value = the name to plot, replaces bgc.choose)
# Added option to look at individual site series (total = FALSE) or an
#   alliance-level (or bgc/assoc-level) total (total = TRUE)
# Changed data source from plot.env to plot.env3
# Uses aSMR (modelled Soil Moisture Regime) exclusively; no rSMR option
# Converts numeric aSMR values (0-8) to letter codes:
#   0 = ED, 1 = VD, 2 = MD, 3 = SD, 4 = F,
#   5 = M, 6 = VM, 7 = W, 8 = VW
# Retains option to round half-step aSMR values using "nearest" or "floor"
# Converts numeric SNR (1-5) to letters (A-E) to match the grid;
#   SNR 6 has no letter and is counted as missing
# Added by = "PlotNumber" to the left_join
# Removed bgc from edatopic_default and su_working, since bgc.choose no longer exists
# Uses letter-coded aSMR values as grid rows, ordered from ED to VW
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
                                  smr_round = c("nearest", "floor"),
                                  smr_lab   = "Soil Moisture Regime",
                                  snr_lab   = "Soil Nutrient Regime",
                                  fixed     = TRUE,
                                  tile_text = 2.3,
                                  text_size = 7) {
  
  smr_round <- match.arg(smr_round)
  
  if (!"aSMR" %in% names(plot.env3)) {
    stop("Column 'aSMR' not found in plot.env3.")
  }
  
  su2 <- su %>% dplyr::filter(.data[[level]] == .env$value)
  
  if (total) {
    su2 <- su2 %>%
      dplyr::distinct(PlotNumber) %>%
      dplyr::mutate(SiteUnit = paste0(value, " (all site series)"))
  }
  
  # Numeric aSMR to letter-code lookup
  smr_codes <- c(
    "0" = "ED",
    "1" = "VD",
    "2" = "MD",
    "3" = "SD",
    "4" = "F",
    "5" = "M",
    "6" = "VM",
    "7" = "W",
    "8" = "VW"
  )
  
  good_snr <- c("A", "B", "C", "D", "E")
  good_smr <- c("ED", "VD", "MD", "SD", "F",
                "M", "VM", "W", "VW")
  
  # Plot-level moisture (aSMR letter codes) and nutrient (A-E) classes
  edatopic <- plot.env3 %>%
    dplyr::transmute(
      PlotNumber,
      aSMR_num = suppressWarnings(as.numeric(as.character(aSMR))),
      SNR = c("A", "B", "C", "D", "E")[
        suppressWarnings(as.numeric(as.character(SNR)))
      ]
    ) %>%
    dplyr::mutate(
      aSMR_num = if (smr_round == "nearest") {
        floor(aSMR_num + 0.5)
      } else {
        floor(aSMR_num)
      },
      aSMR = unname(smr_codes[as.character(aSMR_num)])
    ) %>%
    dplyr::select(PlotNumber, aSMR, SNR) %>%
    dplyr::distinct()
  
  bgc_working <- su2 %>%
    dplyr::left_join(edatopic, by = "PlotNumber") %>%
    dplyr::filter(!is.na(aSMR), !is.na(SNR)) %>%
    dplyr::mutate(edatope = paste0(aSMR, SNR)) %>%
    dplyr::count(SiteUnit, aSMR, SNR, edatope, name = "edatopic")
  
  su_tables <- list()
  
  for (su.choose in unique(bgc_working$SiteUnit)) {
    
    edatopic_default <- expand.grid(
      SNR = good_snr,
      aSMR = good_smr,
      stringsAsFactors = FALSE
    ) %>%
      dplyr::mutate(
        SiteUnit = su.choose,
        edatope = paste0(aSMR, SNR),
        edatopic = 0L
      )
    
    su_working <- bgc_working %>%
      dplyr::filter(
        SiteUnit == su.choose,
        SNR %in% good_snr,
        aSMR %in% good_smr
      ) %>%
      dplyr::mutate(edatopic = as.integer(edatopic)) %>%
      dplyr::select(SiteUnit, SNR, aSMR, edatope, edatopic) %>%
      rbind(edatopic_default) %>%
      dplyr::group_by(edatope) %>%
      dplyr::slice_max(edatopic, n = 1, with_ties = FALSE) %>%
      dplyr::ungroup() %>%
      dplyr::select(aSMR, SNR, edatopic) %>%
      tidyr::spread(SNR, edatopic) %>%
      dplyr::arrange(match(aSMR, good_smr)) %>%
      tibble::column_to_rownames("aSMR")
    
    su_working[su_working == 0] <- ""
    
    p <- ggplot(
      su_working %>%
        tibble::rownames_to_column("aSMR") %>%
        tidyr::pivot_longer(
          -aSMR,
          names_to = "SNR",
          values_to = "value"
        ),
      aes(x = SNR, y = aSMR, fill = as.numeric(value))
    ) +
      geom_tile(color = "black", linewidth = 0.25) +
      geom_text(aes(label = value), size = tile_text) +
      scale_fill_gradient(
        low = "white",
        high = "steelblue",
        na.value = "white"
      ) +
      scale_x_discrete(
        drop = FALSE,
        limits = good_snr,
        position = "bottom"
      ) +
      scale_y_discrete(
        drop = FALSE,
        limits = rev(good_smr)
      ) +
      (if (fixed) coord_fixed() else NULL) +
      labs(x = snr_lab, y = smr_lab) +
      theme_minimal(base_size = text_size) +
      theme(
        legend.position = "none",
        panel.grid = element_blank(),
        axis.title = element_text(size = text_size, face = "bold"),
        axis.title.x = element_text(
          size = text_size,
          face = "bold",
          margin = margin(t = 2)
        ),
        axis.title.y = element_text(
          size = text_size,
          face = "bold",
          margin = margin(r = 2)
        ),
        axis.text = element_text(size = text_size - 1),
        plot.margin = margin(0, 2, 0, 0)
      )
    
    su_tables[[length(su_tables) + 1]] <- p
  }
  
  if (length(su_tables) == 0) return(NULL)
  
  n <- length(su_tables)
  ncol <- min(4, n)
  
  patchwork::wrap_plots(su_tables, ncol = ncol)
}
