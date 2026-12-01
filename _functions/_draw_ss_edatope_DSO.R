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

draw_ss_edatope <- function(plot.env3, su, value, level = "bgc", total = FALSE) {   # <-- CHANGED (plot.env -> plot.env3; bgc.choose -> value + level; added total)
  
  su2 <- su %>%
    dplyr::filter(.data[[level]] == value)                           # <-- CHANGED (was: bgc == bgc.choose)
  
  if (total) {                                                       # <-- CHANGED (new block: alliance-wide total)
    su2 <- su2 %>%
      dplyr::distinct(PlotNumber) %>%
      dplyr::mutate(SiteUnit = paste0(value, " (all site series)"))
  }
  
  edatopic <- plot.env3 %>%                                          # <-- CHANGED (plot.env -> plot.env3)
    dplyr::select(PlotNumber, rSMR, SNR) %>%                         # <-- CHANGED (plot.env3 already uses these names)
    dplyr::mutate(SNR = c("A","B","C","D","E")[as.numeric(SNR)]) %>%  # <-- CHANGED (new line: SNR 1-5 -> A-E)
    dplyr::distinct()
  
  su.edatopic <- su2 %>%
    dplyr::left_join(edatopic, by = "PlotNumber") %>%                # <-- CHANGED (added by =)
    dplyr::mutate(
      rSMR = gsub("[+-]", "", as.character(rSMR)),
      SNR  = gsub("[+-]", "", as.character(SNR))
    )
  missing_summary <- su.edatopic %>%
    dplyr::group_by(SiteUnit) %>%
    dplyr::summarise(
      n_total = dplyr::n(),
      n_missing = sum(is.na(rSMR) | is.na(SNR)),
      n_complete = sum(!is.na(rSMR) & !is.na(SNR)),
      .groups = "drop"
    )
  bgc_working <- su.edatopic %>%
    dplyr::filter(!is.na(rSMR), !is.na(SNR)) %>%
    dplyr::select(-PlotNumber) %>%
    dplyr::mutate(edatope = paste0(rSMR, SNR)) %>%
    dplyr::group_by(SiteUnit, edatope) %>%
    dplyr::mutate(edatopic = length(edatope)) %>%
    dplyr::distinct() %>%
    dplyr::ungroup()
  
  su.unique <- unique(bgc_working$SiteUnit)
  
  good_snr <- c("A","B","C","D","E")
  good_smr <- c(0:8)
  
  su_tables <- list()
  
  for (su.choose in su.unique) {
    
    edatopic_default <- expand.grid(SNR = good_snr, rSMR = good_smr) %>%
      as.data.frame() %>%
      dplyr::mutate(
        SiteUnit = su.choose,
        # bgc = bgc.choose,                                          # <-- CHANGED (line removed; bgc.choose no longer exists)
        edatope = paste0(rSMR, SNR),
        edatopic = 0
      ) %>%
      dplyr::mutate(rSMR = as.character(rSMR))
    
    su_working <- bgc_working %>%
      dplyr::filter(SiteUnit == su.choose) %>%
      dplyr::filter(SNR %in% good_snr, rSMR %in% good_smr) %>%
      dplyr::mutate(edatopic = as.integer(edatopic)) %>%
      dplyr::select(SiteUnit, SNR, rSMR, edatope, edatopic) %>%      # <-- CHANGED (removed bgc so columns match edatopic_default)
      rbind(edatopic_default) %>%
      dplyr::group_by(edatope) %>%
      dplyr::slice_max(edatopic, n = 1) %>%
      dplyr::ungroup() %>%
      dplyr::select(rSMR, SNR, edatopic) %>%
      tidyr::spread(SNR, edatopic) %>%
      dplyr::arrange(rSMR) %>%
      tibble::column_to_rownames("rSMR")
    
    su_working[su_working == 0] <- ""
    
    n_missing <- missing_summary %>%
      dplyr::filter(SiteUnit == su.choose) %>%
      dplyr::pull(n_missing)
    
    n_complete <- missing_summary %>%
      dplyr::filter(SiteUnit == su.choose) %>%
      dplyr::pull(n_complete)
    
    p <- ggplot(
      su_working %>%
        tibble::rownames_to_column("rSMR") %>%
        tidyr::pivot_longer(-rSMR, names_to = "SNR", values_to = "value"),
      aes(x = SNR, y = rSMR, fill = as.numeric(value))
    ) +
      geom_tile(color = "black") +
      geom_text(aes(label = ifelse(value == "", "", value)), size = 2.5) +
      scale_fill_gradient(low = "white", high = "steelblue", na.value = "white") +
      scale_x_discrete(drop = FALSE, limits = c("A","B","C","D","E")) +
      scale_y_discrete(drop = FALSE, limits = rev(as.character(0:8))) +
      coord_fixed() +
      labs(
        title = paste0(
          su.choose,
          ", NAs = ", n_missing
        )
      ) +
      theme_minimal(base_size = 8) +
      theme(
        legend.position = "none",
        panel.grid = element_blank(),
        plot.title = element_text(hjust = 0.5, size = 8),
        axis.title = element_blank(),
        plot.margin = margin(2, 2, 2, 2),
        axis.text = element_text(size = 6)
      )
    
    su_tables[[length(su_tables) + 1]] <- p
    
    
  }
  
  # layout
  if (length(su_tables) == 0) return(NULL)
  library(patchwork)
  
  n <- length(su_tables)
  ncol <- min(4, n)                                                  # <-- CHANGED (was: ncol <- 4)
  nrow <- ceiling(n/ncol)
  
  wrap_plots(su_tables, ncol = ncol) +
    plot_layout(
      widths = rep(1, ncol),
      heights = rep(1, nrow)
    ) +
    plot_annotation(title = paste0(level, ": ", value))              # <-- CHANGED (was: paste("BGC:", bgc.choose))
  
}