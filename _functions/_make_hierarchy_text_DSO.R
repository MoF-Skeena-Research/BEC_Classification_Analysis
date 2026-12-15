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
  
  # Get all Alliances in the selected suborder
  suborder_hier <- hier %>%
    filter(
      working_order == selected_order,
      working_subord == selected_suborder
    ) %>%
    distinct(working_alliance, working_association) %>%
    filter(!is.na(working_alliance))
  
  # Put the selected Alliance first
  other_alliances <- sort(setdiff(
    unique(suborder_hier$working_alliance),
    alliance
  ))
  
  alliance_order <- c(alliance, other_alliances)
  
  # Escape characters that Typst treats as markup
  esc <- function(x) {
    gsub("([\\\\#$@*_<>\\[\\]`~])", "\\\\\\1", x, perl = TRUE)
  }
  
  # Format each hierarchy line
  line <- function(label, value, level,
                   highlight = FALSE,
                   left_override = NULL) {
    
    left <- if (is.null(left_override)) {
      (level - 1) * indent_pt
    } else {
      left_override
    }
    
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
      left,
      sprintf("#strong[%s:] %s", label, value_text)
    )
  }
  
  # Start with Order and Working suborder
  out <- c(
    "#v(6pt)",
    line("Order", selected_order, 1),
    line("Working suborder", selected_suborder, 2)
  )
  
  # Add Alliances
  for (a in alliance_order) {
    
    if (a == alliance) {
      
      # Open highlighted box
      out <- c(
        out,
        '#block(width: 100%, fill: rgb("#228B22").transparentize(90%), stroke: rgb("#228B22"), radius: 3pt, inset: 6pt)['
      )
      
      # Compensate for the box's 6pt inset so this Alliance
      # aligns with the other Alliance headings
      out <- c(
        out,
        line(
          "Alliance", a, 3,
          highlight = TRUE,
          left_override = 2 * indent_pt - 6
        )
      )
      
      # Show Associations only for the selected Alliance
      associations <- suborder_hier %>%
        filter(working_alliance == a) %>%
        pull(working_association) %>%
        unique()
      
      associations <- associations[!is.na(associations)]
      associations <- sort(associations)
      
      for (assoc in associations) {
        out <- c(out, line("Association", assoc, 4))
      }
      
      # Close highlighted box
      out <- c(out, "]")
      
    } else {
      
      # Other Alliances: no Associations or Subassociations
      out <- c(
        out,
        line("Alliance", a, 3)
      )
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