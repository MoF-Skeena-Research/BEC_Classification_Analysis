## export_vegsum_workbook()
# Builds editable vegetation summary tables and saves them to an Excel workbook,
# with two sheets per unit (by default, one unit per alliance).
#
# What it does:
#   - Takes plots from plot.env3 and groups them by level_col
#     (default: working_alliance).
#   - Summarizes constancy, mean cover, number of plots, and importance
#     by species using create_veg_sum_all().
#   - Applies species filtering based on minconstancy, noiseconstancy,
#     and minimportance.
#   - Creates two worksheets for each unit:
#
#     1. Raw:
#        - Numeric summary in long format.
#        - Includes species information and numeric values such as
#          nplots, Constancy, MeanCov, and importance.
#        - Preserves the numeric values before formatting.
#
#     2. Symbols:
#        - Wide vegetation summary table using format_veg_table_nostrata().
#        - Rows = species (grouped by Layer); columns = site series
#          or working associations, depending on column_by.
#        - First row = number of plots.
#        - Cells contain letter codes (n/v/l, repeated 1-6 times)
#          representing constancy and mean cover.
#        - Symbol columns are set to the Wingdings font so they display
#          as symbols.
#
#   - Adds frozen headers and adjusts column widths in the worksheets.
#
# Options:
#   level_col       grouping column in plot.env3
#                   (e.g. "working_alliance", "working_association", "bgc")
#   units           which units to export; NULL = all,
#                   or e.g. "CWH_HwBa_mesic"
#   column_by       symbols-table columns: "SiteUnit" (site series)
#                   or "working_association"
#   total           TRUE = pool all plots in each unit into one column
#   strip_ab        merge site series variants ending in a/b
#                   (only when column_by = "SiteUnit")
#   minconstancy    keep species with constancy above this % in at least
#                   one column (default 50)
#   noiseconstancy  exclude species/rows with constancy at or below
#                   this % (default 10)
#   out_file        path of the .xlsx to save
#
# Requires in the session: plot.env3, veg.dat2, taxon.lifeform, and the functions
#   create_veg_sum_all(), format_veg_table_nostrata(), encode_veg_sum()
#
# Note: The raw worksheet contains numeric summaries only for species retained
# by the filtering in create_veg_sum_all(). format_veg_table_nostrata()
# writes a duplicate-rows file to ./outputs/ if it finds duplicates.


export_vegsum_workbook <- function(level_col  = "working_alliance",
                                   units      = NULL,
                                   column_by  = "SiteUnit",
                                   total      = FALSE,
                                   strip_ab   = TRUE,
                                   minconstancy   = 50,
                                   noiseconstancy = 10,
                                   out_file) {
  
  dir.create("./outputs", showWarnings = FALSE)
  
  plots <- plot.env3 %>%
    transmute(
      PlotNumber,
      grp = .data[[level_col]],
      col_label = .data[[column_by]]
    ) %>%
    filter(!is.na(grp), !is.na(col_label)) %>%
    distinct()
  
  if (is.null(units)) units <- sort(unique(plots$grp))
  
  wbk <- createWorkbook()
  
  for (u in units) {
    message("Building: ", u)
    
    tryCatch({
      
      plot_su <- plots %>%
        filter(grp == u) %>%
        transmute(PlotNumber, SiteUnit = col_label)
      
      if (strip_ab && column_by == "SiteUnit") {
        plot_su <- plot_su %>%
          mutate(SiteUnit = str_replace(SiteUnit, "[ab]$", ""))
      }
      
      if (total) {
        plot_su <- plot_su %>%
          mutate(SiteUnit = paste0(u, "_all"))
      }
      
      plot_su <- distinct(plot_su)
      message("  plots in unit: ", nrow(plot_su))
      
      veg.dat.unit <- veg.dat2 %>%
        filter(PlotNumber %in% plot_su$PlotNumber)
      message("  veg rows for those plots: ", nrow(veg.dat.unit))
      
      vegSum <- create_veg_sum_all(
        vdat = copy(veg.dat.unit),
        siteUnits = plot_su,
        minconstancy = minconstancy,
        noiseconstancy = noiseconstancy,
        strata.by = "Lifeform"
      )
      message("  vegSum rows: ", nrow(vegSum))
      
      # Preserve the numeric summary
      vegSum_raw <- data.table::copy(vegSum)
      
      # Add species names and lifeform information to raw data
      vegSum_raw <- merge(
        vegSum_raw,
        taxon.lifeform[, c("Code", "ScientificName", "EnglishName")],
        by.x = "Species",
        by.y = "Code",
        all.x = TRUE
      )
      
      # Reorder raw columns for easier viewing
      vegSum_raw <- vegSum_raw %>%
        dplyr::select(
          SiteUnit,
          Species,
          ScientificName,
          EnglishName,
          Lifeform,
          nplots,
          Constancy,
          MeanCov,
          importance,
          everything()
        ) %>%
        arrange(Lifeform, ScientificName, SiteUnit)
      
      # Create existing symbol-based table
      veg.sum.table <- format_veg_table_nostrata(
        vsum = data.table::copy(vegSum),
        spp = taxon.lifeform,
        reorder_units = NULL
      )
      message("  symbols table: ", nrow(veg.sum.table), " x ", ncol(veg.sum.table))
      
      # Sheet names
      sheet_base <- str_sub(
        str_replace_all(u, "[\\\\/?*\\[\\]:]", "_"),
        1, 26
      )
      
      # -------------------------
      # RAW NUMERIC SHEET
      # -------------------------
      
      raw_sheet <- paste0(sheet_base, "_Raw")
      
      addWorksheet(wbk, sheetName = raw_sheet)
      
      writeData(
        wbk,
        sheet = raw_sheet,
        x = as.data.frame(vegSum_raw)
      )
      
      freezePane(wbk, raw_sheet, firstActiveRow = 2, firstActiveCol = 3)
      
      setColWidths(
        wbk,
        raw_sheet,
        cols = 1:ncol(vegSum_raw),
        widths = "auto"
      )
      
      # -------------------------
      # SYMBOL TABLE SHEET
      # -------------------------
      
      symbol_sheet <- paste0(sheet_base, "_Symbols")
      
      addWorksheet(wbk, sheetName = symbol_sheet)
      
      writeData(
        wbk,
        sheet = symbol_sheet,
        x = as.data.frame(veg.sum.table)
      )
      
      if (ncol(veg.sum.table) >= 4 && nrow(veg.sum.table) >= 2) {
        addStyle(
          wbk,
          symbol_sheet,
          style = createStyle(fontName = "Wingdings"),
          rows = 3:(nrow(veg.sum.table) + 1),
          cols = 3:(ncol(veg.sum.table) - 1),
          gridExpand = TRUE
        )
      }
      
      freezePane(
        wbk,
        symbol_sheet,
        firstActiveRow = 2,
        firstActiveCol = 3
      )
      
      setColWidths(
        wbk,
        symbol_sheet,
        cols = 1:ncol(veg.sum.table),
        widths = "auto"
      )
      
    }, error = function(e) {
      message("  FAILED: ", u, " - ", conditionMessage(e))
    })
  }
  
  dir.create(dirname(out_file), recursive = TRUE, showWarnings = FALSE)
  
  saveWorkbook(wbk, out_file, overwrite = TRUE)
  
  invisible(wbk)
}
