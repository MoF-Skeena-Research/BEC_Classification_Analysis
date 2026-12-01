## export_vegsum_workbook()
# Builds editable vegetation summary tables and saves them to an Excel workbook,
# one sheet per unit (by default, one sheet per alliance).
#
# What it does:
#   - Takes plots from plot.env3 and groups them by level_col (default: working_alliance)
#   - Summarizes constancy and mean cover by species using create_veg_sum_all()
#   - Formats the result as a wide table using format_veg_table_nostrata():
#       rows = species (grouped by Layer), columns = site series, first row = n Plots
#   - Cells hold letter codes (n/v/l, repeated 1-6 times) for constancy and cover;
#     the symbol columns are set to the Wingdings font so they display as symbols
#   - Writes each table to its own sheet, with frozen headers and auto column widths
#
# Options:
#   level_col       grouping column in plot.env3 (e.g. "working_alliance", "working_association", "bgc")
#   units           which units to export; NULL = all, or e.g. "CWH_HwBa_mesic"
#   column_by       table columns: "SiteUnit" (site series) or "working_association"
#   total           TRUE = pool all plots in each unit into one column
#   strip_ab        merge site series variants ending in a/b (only when column_by = "SiteUnit")
#   minconstancy    keep species with constancy above this % in at least one column (default 50)
#   noiseconstancy  blank cells at or below this constancy % (default 10)
#   out_file        path of the .xlsx to save
#
# Requires in the session: plot.env3, veg.dat2, taxon.lifeform, and the functions
#   create_veg_sum_all(), format_veg_table_nostrata(), encode_veg_sum()
# Note: format_veg_table_nostrata() writes a duplicate-rows file to ./outputs/ if it finds duplicates.

export_vegsum_workbook <- function(level_col  = "working_alliance",   # one sheet per value of this column
                                   units      = NULL,                  # NULL = every alliance; or e.g. "CWH_HwBa_mesic"
                                   column_by  = "SiteUnit",            # table columns: "SiteUnit" (site series) or "working_association"
                                   total      = FALSE,                 # TRUE = one pooled column per alliance
                                   strip_ab   = TRUE,                  # merge ...a / ...b site series (only used when column_by = "SiteUnit")
                                   minconstancy   = 50,
                                   noiseconstancy = 10,
                                   out_file) {
  
  dir.create("./outputs", showWarnings = FALSE)   # create_veg_sum / format function writes duplicate-row file here
  
  # One row per plot: which alliance it is in, and which column label it gets
  plots <- plot.env3 %>%
    transmute(PlotNumber,
              grp       = .data[[level_col]],      # the alliance (or association / BGC)
              col_label = .data[[column_by]]) %>%  # the site series (or association) used as table column
    filter(!is.na(grp), !is.na(col_label)) %>%
    distinct()
  
  if (is.null(units)) units <- sort(unique(plots$grp))
  
  wbk <- createWorkbook()
  
  for (u in units) {
    message("Building: ", u)
    
    tryCatch({
      
      # plot -> column lookup for this alliance (this is what was called su.assoc)
      plot_su <- plots %>%
        filter(grp == u) %>%
        transmute(PlotNumber, SiteUnit = col_label)
      
      if (strip_ab && column_by == "SiteUnit") {
        plot_su <- plot_su %>% mutate(SiteUnit = str_replace(SiteUnit, "[ab]$", ""))
      }
      if (total) plot_su <- plot_su %>% mutate(SiteUnit = paste0(u, "_all"))
      plot_su <- distinct(plot_su)
      
      veg.dat.unit <- veg.dat2 %>% filter(PlotNumber %in% plot_su$PlotNumber)
      
      vegSum <- create_veg_sum_all(vdat = copy(veg.dat.unit),     # copy: function modifies its input by reference
                                   siteUnits = plot_su,
                                   minconstancy = minconstancy,
                                   noiseconstancy = noiseconstancy,
                                   strata.by = "Lifeform")
      
      veg.sum.table <- format_veg_table_nostrata(vsum = vegSum,
                                                 spp = taxon.lifeform,
                                                 reorder_units = NULL)
      
      sheet <- str_sub(str_replace_all(u, "[\\\\/?*\\[\\]:]", "_"), 1, 31)
      addWorksheet(wbk, sheetName = sheet)
      writeData(wbk, sheet = sheet, as.data.frame(veg.sum.table))
      
      # symbol columns = 3 to (last - 1); sheet row 1 = header, row 2 = n Plots
      if (ncol(veg.sum.table) >= 4 && nrow(veg.sum.table) >= 2) {
        addStyle(wbk, sheet, style = createStyle(fontName = "Wingdings"),
                 rows = 3:(nrow(veg.sum.table) + 1),
                 cols = 3:(ncol(veg.sum.table) - 1), gridExpand = TRUE)
      }
      freezePane(wbk, sheet, firstActiveRow = 2, firstActiveCol = 3)
      setColWidths(wbk, sheet, cols = 1:ncol(veg.sum.table), widths = "auto")
      
    }, error = function(e) message("  FAILED: ", u, " - ", conditionMessage(e)))
  }
  
  dir.create(dirname(out_file), recursive = TRUE, showWarnings = FALSE)
  saveWorkbook(wbk, out_file, overwrite = TRUE)
  invisible(wbk)
}
