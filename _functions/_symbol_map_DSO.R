library(gt)
library(dplyr)

symbol_map <- c(n = "■", v = "❖", l = "●")

to_symbols <- function(x) {
  vapply(x, function(s) {
    if (is.na(s) || s == "") return("")
    ch  <- strsplit(s, "")[[1]]
    out <- symbol_map[ch]
    out[is.na(out)] <- ch[is.na(out)]     # leave any unexpected character as typed
    paste(out, collapse = "")
  }, character(1), USE.NAMES = FALSE)
}

display_veg_table <- function(df, title = NULL, font_size = 10) {
  
  df <- as.data.frame(df, check.names = FALSE)
  df[] <- lapply(df, as.character)
  nr <- nrow(df); nc <- ncol(df)
  sym_cols <- 3:(nc - 1)                      # site series columns
  
  # codes -> symbols (row 1 is the "n Plots" row, so skip it)
  df[2:nr, sym_cols] <- lapply(df[2:nr, sym_cols, drop = FALSE], to_symbols)
  
  # show each Layer name only on the first row of its group
  if (nr >= 3) {
    repeated <- c(FALSE, FALSE, df$Layer[3:nr] == df$Layer[2:(nr - 1)])
    df$Layer[repeated] <- ""
  }
  
  gt(df) |>
    tab_header(title = title, subtitle = "Summary Vegetation Table") |>
    tab_options(table.font.size = font_size,
                data_row.padding = px(2)) |>
    tab_style(cell_text(weight = "bold"),
              cells_body(rows = 1)) |>                          # n Plots row
    tab_style(cell_text(style = "italic"),
              cells_body(columns = `Scientific name`, rows = 2:nr)) |>
    tab_style(cell_text(font = c("Segoe UI Symbol", "DejaVu Sans", "Arial Unicode MS", "sans-serif")),
              cells_body(columns = all_of(sym_cols), rows = 2:nr)) |>
    cols_align("center", columns = all_of(sym_cols)) |>
    tab_source_note(paste0(
      "■ constancy ≥ 70%   ❖ 50–70%   ● ≤ 50%.  ",
      "Number of symbols = mean cover: 1 (≤1%), 2 (≤3%), 3 (≤10%), 4 (≤25%), 5 (≤100%)."))
}