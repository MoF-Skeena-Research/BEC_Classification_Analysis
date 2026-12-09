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

# Sheet names must match how export_vegsum_workbook() builds them (26 characters + suffix)
vegsum_sheet <- function(alliance, type = c("Symbols", "Raw")) {
  type <- match.arg(type)
  paste0(stringr::str_sub(stringr::str_replace_all(alliance, "[\\\\/?*\\[\\]:]", "_"), 1, 26),
         "_", type)
}

read_vegsum_edit <- function(alliance, path, type = c("Symbols", "Raw")) {
  readxl::read_excel(path, sheet = vegsum_sheet(alliance, match.arg(type)), col_types = "text")
}

veg_table_typst <- function(df,
                            raw       = NULL,                       # Raw sheet; needed for display = "numbers"
                            display   = c("symbols", "numbers"),
                            title     = NULL,
                            font_size = 7.5,
                            digits    = c(0, 1)) {                  # decimals for constancy, cover
  
  display <- match.arg(display)
  
  df <- as.data.frame(df, check.names = FALSE)
  df[] <- lapply(df, as.character)
  nc <- ncol(df)
  sym_cols <- 3:(nc - 1)
  n_units  <- length(sym_cols)
  sci <- which(names(df) == "Scientific name")
  esc <- function(x) gsub("([\\\\#$@*_<>\\[\\]`~])", "\\\\\\1", x, perl = TRUE)
  
  # ---- Pull the plot counts out of the first row, then drop that row ----
  nplots <- as.character(unlist(df[1, sym_cols]))
  nplots[is.na(nplots)] <- ""
  nplots_txt <- if (n_units == 1) nplots else
    paste0(names(df)[sym_cols], " = ", nplots, collapse = "; ")
  
  df <- df[-1, , drop = FALSE]
  rownames(df) <- NULL
  nr <- nrow(df)
  if (nr == 0) stop("The vegetation table has no species rows.")
  
  # ---- Cell contents ----
  cons <- list(); cov <- list()
  
  if (display == "symbols") {
    
    df[, sym_cols] <- lapply(df[, sym_cols, drop = FALSE], to_symbols)
    
  } else {
    
    if (is.null(raw)) stop("display = 'numbers' needs the Raw sheet: pass raw = ...")
    raw <- as.data.frame(raw, check.names = FALSE)
    key_raw <- paste(raw$ScientificName, raw$SiteUnit, sep = "||")
    cons_lu <- setNames(as.numeric(raw$Constancy), key_raw)
    cov_lu  <- setNames(as.numeric(raw$MeanCov),   key_raw)
    fmt_num <- function(v, d) ifelse(is.na(v), "", formatC(v, format = "f", digits = d))
    
    for (j in sym_cols) {
      key  <- paste(df[[sci]], names(df)[j], sep = "||")
      keep <- !(is.na(df[[j]]) | df[[j]] == "")     # cells the symbols sheet left blank stay blank
      cn <- fmt_num(unname(cons_lu[key]), digits[1]); cn[!keep] <- ""
      cv <- fmt_num(unname(cov_lu[key]),  digits[2]); cv[!keep] <- ""
      cons[[as.character(j)]] <- cn
      cov[[as.character(j)]]  <- cv
    }
    
    if (all(unlist(c(cons, cov)) == ""))
      warning("No numbers were matched: check that the Raw sheet's SiteUnit values ",
              "match the column names in the symbols table.")
  }
  
  # show each Layer name only on the first row of its group
  if (nr >= 2) {
    repeated <- c(FALSE, df$Layer[2:nr] == df$Layer[1:(nr - 1)])
    df$Layer[repeated] <- ""
  }
  df[is.na(df)] <- ""
  
  # ---- Body rows ----
  cell <- function(x, j, boxed = FALSE) {
    x <- esc(x)
    if (x == "")     return("[]")
    if (j %in% sci)  return(sprintf("[#emph[%s]]", x))                   # italic scientific names
    if (boxed)       return(sprintf("[#box(width: 5em)[#align(left)[%s]]]", x))
    sprintf("[%s]", x)
  }
  
  rows <- vapply(seq_len(nr), function(i) {
    out <- character()
    for (j in seq_len(nc)) {
      if (j %in% sym_cols && display == "numbers") {
        k <- as.character(j)
        out <- c(out, cell(cons[[k]][i], j), cell(cov[[k]][i], j))
      } else {
        out <- c(out, cell(df[i, j], j, boxed = (j %in% sym_cols)))
      }
    }
    paste(out, collapse = ", ")
  }, character(1))
  
  # ---- Header ----
  strong <- function(x) sprintf("[#strong[%s]]", esc(x))
  nm <- names(df)
  
  if (display == "numbers") {
    if (n_units == 1) {
      h <- unlist(lapply(seq_len(nc), function(j)
        if (j %in% sym_cols) c("[#strong[Constancy]]", "[#strong[% Cover]]") else strong(nm[j])))
      header <- paste(h, collapse = ", ")
    } else {
      h1 <- vapply(seq_len(nc), function(j)
        if (j %in% sym_cols) sprintf("table.cell(colspan: 2, align: center)[#strong[%s]]", esc(nm[j]))
        else sprintf("table.cell(rowspan: 2)[#strong[%s]]", esc(nm[j])), character(1))
      h2 <- rep(c("[#strong[Constancy]]", "[#strong[% Cover]]"), n_units)
      header <- paste(c(h1, h2), collapse = ", ")
    }
  } else {
    if (n_units == 1) nm[sym_cols] <- "Constancy / Cover"
    header <- paste(strong(nm), collapse = ", ")
  }
  
  # ---- Column widths and alignment ----
  col_w <- character(); col_a <- character()
  for (j in seq_len(nc)) {
    if (j %in% sym_cols && display == "numbers") {
      col_w <- c(col_w, "auto", "auto"); col_a <- c(col_a, "center", "center")
    } else {
      col_w <- c(col_w, if (j == nc) "1fr" else "auto")
      col_a <- c(col_a, if (j %in% sym_cols) "center" else "left")
    }
  }
  
  # ---- Legend (now starts with the number of plots) ----
  legend_body <- if (display == "symbols") {
    paste0("■ constancy ≥ 70%   ❖ 50–70%   ● ≤ 50%.  ",
           "Number of symbols = mean cover: 1 (≤1%), 2 (≤3%), 3 (≤10%), 4 (≤25%), 5 (≤100%).")
  } else {
    "Constancy = % of plots in which the species occurs; % Cover = mean cover."
  }
  legend <- paste0("Number of plots: ", esc(nplots_txt), ".  ", legend_body)
  
  cat("```{=typst}\n")
  if (!is.null(title))
    cat("#text(size: ", font_size + 3, "pt, weight: \"bold\")[", esc(title), "]\n#v(2pt)\n", sep = "")
  cat("#text(size: ", font_size, "pt)[#table(\n",
      "  columns: (", paste(col_w, collapse = ", "), "),\n",
      "  align: (", paste(col_a, collapse = ", "), "),\n",
      "  stroke: none, inset: (x: 2pt, y: 1pt),\n",
      "  ", header, ",\n  ", paste(rows, collapse = ",\n  "), "\n)]\n",
      "#v(3pt)\n#text(size: ", font_size - 1, "pt)[", legend, "]\n",
      "```\n", sep = "")
}