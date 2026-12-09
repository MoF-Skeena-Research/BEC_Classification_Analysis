
make_hierarchy_text <- function(alliance,
                                hier = BEC.hier,
                                indent_pt = 14,
                                gap_pt = 2) {
  
  # Identify the selected Alliance's Order and Working suborder
  al <- hier %>%
    filter(working_alliance == alliance) %>%
    distinct(working_order, working_subord)
  
  if (nrow(al) == 0) {
    stop("No rows found in hierarchy for alliance: ", alliance)
  }
  
  if (nrow(al) > 1) {
    stop("Alliance is associated with multiple hierarchy entries: ", alliance)
  }
  
  selected_order <- al$working_order[1]
  selected_suborder <- al$working_subord[1]
  
  # Get every Alliance and its Associations/Subassociations
  # within the selected Working suborder
  suborder_hier <- hier %>%
    filter(
      working_order == selected_order,
      working_subord == selected_suborder
    ) %>%
    distinct(
      working_alliance,
      working_association,
      working_subass
    ) %>%
    arrange(
      working_alliance,
      working_association,
      working_subass
    )
  
  # Escape characters that Typst treats as markup
  esc <- function(x) {
    gsub("([\\\\#$@*_<>\\[\\]`~])", "\\\\\\1", x, perl = TRUE)
  }
  
  # Format each hierarchy line
  line <- function(label, value, level, highlight = FALSE) {
    
    value_text <- if (highlight) {
      sprintf(
        '#text(fill: rgb("#228B22"))[#strong[%s]]',
        esc(value)
      )
    } else {
      esc(value)
    }
    
    sprintf(
      '#block(above: 0pt, below: %spt, inset: (left: %spt))[%s]',
      gap_pt,
      (level - 1) * indent_pt,
      if (label == "") {
        value_text
      } else {
        sprintf("#strong[%s:] %s", label, value_text)
      }
    )
  }
  
  # Start with Order and Working suborder
  out <- c(
    "#v(6pt)",
    line("Order", selected_order, 1),
    line("Working suborder", selected_suborder, 2)
  )
  
  # Add all Alliances within the selected Working suborder
  for (a in unique(suborder_hier$working_alliance)) {
    
    if (is.na(a)) next
    
    # Open a box around the selected Alliance and its children
    if (a == alliance) {
      out <- c(
        out,
        '#block(width: 100%, fill: rgb("#228B22").transparentize(90%), stroke: rgb("#228B22"), radius: 3pt, inset: 6pt)['
      )
    }
    
    # Alliance heading
    out <- c(
      out,
      line("Alliance", a, 3, highlight = (a == alliance))
    )
    
    # Associations belonging to this Alliance
    associations <- suborder_hier %>%
      filter(working_alliance == a) %>%
      pull(working_association) %>%
      unique()
    
    associations <- associations[!is.na(associations)]
    
    for (assoc in associations) {
      
      out <- c(out, line("Association", assoc, 4))
      
      # Subassociations belonging to this Association
      subass <- suborder_hier %>%
        filter(
          working_alliance == a,
          working_association == assoc
        ) %>%
        pull(working_subass) %>%
        unique()
      
      subass <- subass[!is.na(subass)]
      
      for (s in subass) {
        out <- c(out, line("Subassociation", s, 5))
      }
    }
    
    # Close the box after the selected Alliance's children
    if (a == alliance) {
      out <- c(out, "]")
    }
  }
  
  out <- c(out, "#v(10pt)")
  
  # Output as Typst
  cat(
    "```{=typst}\n",
    paste(out, collapse = "\n"),
    "\n```\n",
    sep = ""
  )
}
