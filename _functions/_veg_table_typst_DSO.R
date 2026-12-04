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

veg_table_typst <- function(df, title = NULL, font_size = 7.5) {
  
  df <- as.data.frame(df, check.names = FALSE)
  df[] <- lapply(df, as.character)
  nr <- nrow(df); nc <- ncol(df)
  sym_cols <- 3:(nc - 1)
  
  # codes -> symbols (row 1 is the "n Plots" row, so skip it)
  df[2:nr, sym_cols] <- lapply(df[2:nr, sym_cols, drop = FALSE], to_symbols)
  
  # show each Layer name only on the first row of its group
  if (nr >= 3) {
    repeated <- c(FALSE, FALSE, df$Layer[3:nr] == df$Layer[2:(nr - 1)])
    df$Layer[repeated] <- ""
  }
  df[is.na(df)] <- ""
  
  sci <- which(names(df) == "Scientific name")
  esc <- function(x) gsub("([\\\\#$@*_<>\\[\\]`~])", "\\\\\\1", x, perl = TRUE)
  
  cell <- function(i, j) {
    x <- esc(df[i, j])
    if (x == "")     return("[]")
    if (i == 1)      return(sprintf("[#strong[%s]]", x))             # n Plots row
    if (j %in% sci)  return(sprintf("[#emph[%s]]", x))               # italic scientific names
    if (j %in% sym_cols)
      return(sprintf("[#box(width: 5em)[#align(left)[%s]]]", x))     # symbols
    sprintf("[%s]", x)
  }
  
  header <- paste(sprintf("[#strong[%s]]", esc(names(df))), collapse = ", ")
  rows <- vapply(seq_len(nr), function(i)
    paste(vapply(seq_len(nc), function(j) cell(i, j), character(1)), collapse = ", "),
    character(1))
  
  col_w <- rep("auto", nc); col_w[nc] <- "1fr"
  col_a <- rep("left", nc); col_a[sym_cols] <- "center"
  
  cat("```{=typst}\n")
  if (!is.null(title))
    cat("#text(size: ", font_size + 3, "pt, weight: \"bold\")[", esc(title), "]\n#v(2pt)\n", sep = "")
  cat("#text(size: ", font_size, "pt)[#table(\n",
      "  columns: (", paste(col_w, collapse = ", "), "),\n",
      "  align: (", paste(col_a, collapse = ", "), "),\n",
      "  stroke: none, inset: (x: 2pt, y: 1pt),\n",
      "  ", header, ",\n  ", paste(rows, collapse = ",\n  "), "\n)]\n",
      "#v(3pt)\n#text(size: ", font_size - 1, "pt)[",
      "■ constancy ≥ 70%   ❖ 50–70%   ● ≤ 50%.  ",
      "Number of symbols = mean cover: 1 (≤1%), 2 (≤3%), 3 (≤10%), 4 (≤25%), 5 (≤100%).]\n",
      "```\n", sep = "")
}