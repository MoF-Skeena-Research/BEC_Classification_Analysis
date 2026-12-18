make_siteunit_table <- function(alliance,
                                hier       = BEC.hier,
                                plots      = plot.env3,
                                level      = "working_alliance",
                                count_from = c("plots", "hier")) {   # where the plot counts come from
  
  count_from <- match.arg(count_from)
  
  su_tbl <- hier %>%
    filter(.data[[level]] == .env$alliance) %>%
    filter(!grepl("X|unplaced|omit|support|nudum|Ww|!", SiteUnit)) %>%   # same exclusions as your `su` step
    distinct(working_association, working_subass, SU_Label, SiteUnitLongName,
             .keep_all = TRUE)
  
  if (count_from == "plots") {
    counts <- plots %>%
      distinct(PlotNumber, SU_Label) %>%
      count(SU_Label, name = "n_plots")
    su_tbl <- su_tbl %>% select(-any_of("n_plots")) %>% left_join(counts, by = "SU_Label")
  }
  
  su_tbl %>%
    transmute(Association    = working_association,
              Subassociation = working_subass,
              `Site unit`    = SU_Label,
              Name           = SiteUnitLongName,
              Plots          = n_plots) %>%
    arrange(Association, Subassociation, `Site unit`)
}

siteunit_table_typst <- function(tbl, font_size = NULL) {   # NULL = inherit the document size (9pt) 
  
  esc <- function(x) gsub("([\\\\#$@*_<>\\[\\]`~])", "\\\\\\1", x, perl = TRUE)
  tbl <- as.data.frame(tbl, check.names = FALSE)
  tbl[] <- lapply(tbl, as.character)
  tbl[is.na(tbl)] <- ""
  n <- nrow(tbl)
  if (n == 0) { cat("*No site units found.*\n"); return(invisible(NULL)) }
  
  # Show each association and subassociation once, as the first row of its group
  a <- tbl$Association; s <- tbl$Subassociation
  same_a <- c(FALSE, a[-1] == a[-n])
  same_s <- c(FALSE, same_a[-1] & s[-1] == s[-n])
  tbl$Association[same_a]       <- ""
  tbl$Subassociation[same_s]    <- ""
  
  header <- paste(sprintf("[#strong[%s]]", esc(names(tbl))), collapse = ", ")
  rows <- vapply(seq_len(n), function(i)
    paste(sprintf("[%s]", esc(unlist(tbl[i, ]))), collapse = ", "), character(1))
  
  open  <- if (is.null(font_size)) "[" else paste0("#text(size: ", font_size, "pt)[")
  small <- if (is.null(font_size)) "7pt" else paste0(font_size - 1, "pt")
  
  cat("```{=typst}\n",
      "#", if (is.null(font_size)) "" else "", "block(width: 100%)", open, "#table(\n",
      "  columns: (1.4fr, 1fr, auto, 1.6fr, auto),\n",
      "  align: (left, left, left, left, center),\n",
      "  stroke: none, inset: (x: 2pt, y: 1pt),\n",
      "  ", header, ",\n  ", paste(rows, collapse = ",\n  "), "\n)]\n",
      "#v(2pt)\n#text(size: ", small, ")[",
      n, " site units; ", sum(as.numeric(tbl$Plots), na.rm = TRUE), " plots.]\n",
      "```\n", sep = "")
}

siteunit_list_typst <- function(tbl,
                                ncol       = 1,                       # 1 = single column; 2+ = columns inside the box
                                boxed      = TRUE,
                                title      = "Site Units",            # NULL = no title inside the box
                                font_size  = NULL,                    # NULL = inherit the document size (9pt)
                                box_stroke = "0.6pt + luma(55%)") {   # Typst stroke for the outline
  
  esc <- function(x) gsub("([\\\\#$@*_<>\\[\\]`~])", "\\\\\\1", x, perl = TRUE)
  
  labs <- sort(unique(as.character(tbl$`Site unit`)))
  labs <- gsub("[[:space:]\u00a0]+", "", labs)          # "CWH mm 1 /101" -> "CWHmm1/101"
  labs <- labs[!is.na(labs) & labs != ""]
  if (length(labs) == 0) { cat("*No site units found.*\n"); return(invisible(NULL)) }
  
  size_line  <- if (is.null(font_size)) "" else paste0("#set text(size: ", font_size, "pt)\n")
  title_line <- if (is.null(title)) "" else paste0("#text(weight: \"bold\")[", esc(title), "]\n#v(2pt)\n")
  
  list_body <- paste(esc(labs), collapse = "\n\n")
  inner <- if (ncol == 1) {
    paste0("#set par(spacing: 3pt, justify: false)\n", list_body)
  } else {
    paste0("#columns(", ncol, ", gutter: 8pt)[\n#set par(spacing: 3pt, justify: false)\n",
           list_body, "\n]")
  }
  
  content <- paste0(size_line, title_line, inner)
  
  if (boxed) {
    content <- paste0("#block(width: 100%, stroke: ", box_stroke,
                      ", radius: 3pt, inset: 6pt)[\n", content, "\n]")
  }
  
  cat("```{=typst}\n", content, "\n```\n", sep = "")
}