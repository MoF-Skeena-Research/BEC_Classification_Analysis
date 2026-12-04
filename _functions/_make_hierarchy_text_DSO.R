make_hierarchy_text <- function(alliance,
                                hier = BEC.hier,
                                indent_pt = 14,   # indent per level
                                gap_pt = 2) {     # space between lines
  
  al <- hier %>%
    filter(working_alliance == alliance) %>%
    distinct(working_order, working_subord, working_alliance,
             working_association, working_subass)
  
  if (nrow(al) == 0) stop("No rows found in hierarchy for alliance: ", alliance)
  
  # Escape characters that Typst treats as markup
  esc <- function(x) gsub("([\\\\#$@*_<>\\[\\]`~])", "\\\\\\1", x, perl = TRUE)
  
  line <- function(label, value, level) {
    sprintf('#block(above: 0pt, below: %spt, inset: (left: %spt))[#strong[%s:] %s]',
            gap_pt, (level - 1) * indent_pt, label, esc(value))
  }
  
  out <- c(
    line("Order",    al$working_order[1],    1),
    line("Suborder", al$working_subord[1],   2),
    line("Alliance", al$working_alliance[1], 3)
  )
  
  for (assoc in unique(al$working_association)) {
    out <- c(out, line("Association", assoc, 4))
    
    subass <- al %>%
      filter(working_association == assoc) %>%
      pull(working_subass) %>%
      unique()
    subass <- subass[!is.na(subass)]
    
    for (s in subass) out <- c(out, line("Subassociation", s, 5))
  }
  
  cat("```{=typst}\n", paste(out, collapse = "\n"), "\n```\n", sep = "")
}