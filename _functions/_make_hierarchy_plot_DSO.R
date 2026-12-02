make_hierarchy_plot <- function(alliance,
                                hier = BEC.hier,
                                text_size = 4,
                                row_spacing = 0.1) {
  
  alliance_labels <- hier %>%
    filter(working_alliance == alliance) %>%
    distinct(working_order, working_subord, working_alliance,
             working_association, working_subass)
  
  if (nrow(alliance_labels) == 0) {
    stop("No rows found in hierarchy for alliance: ", alliance)
  }
  
  # Top three levels (Alliance line is bold in full)
  lbl <- c(
    paste0("**Order:** ",    alliance_labels$working_order[1]),
    paste0("**Suborder:** ", alliance_labels$working_subord[1]),
    paste0("**Alliance:** ",   alliance_labels$working_alliance[1])
  )
  lvl <- c(1, 2, 3)
  
  # Associations and their subassociations
  for (assoc in unique(alliance_labels$working_association)) {
    
    lbl <- c(lbl, paste0("**Association:** ", assoc))
    lvl <- c(lvl, 4)
    
    subass <- alliance_labels %>%
      filter(working_association == assoc) %>%
      pull(working_subass) %>%
      unique()
    subass <- subass[!is.na(subass)]
    
    if (length(subass) > 0) {
      lbl <- c(lbl, paste0("**Subassociation:** ", subass))
      lvl <- c(lvl, rep(5, length(subass)))
    }
  }
  
  plot_data <- data.frame(
    label = lbl,
    level = lvl,
    y = rev(seq(1, by = row_spacing, length.out = length(lbl)))
  )
  
  ggplot(plot_data, aes(x = level, y = y, label = label)) +
    geom_richtext(fill = NA, label.color = NA, hjust = 0, size = text_size) +
    scale_x_continuous(breaks = NULL, limits = c(0.5, 12), expand = c(0, 0)) +
    scale_y_continuous(breaks = NULL, expand = expansion(add = 0.5)) +
    coord_cartesian(clip = "off") +
    theme_void() +
    theme(plot.margin = margin(0, 5, 0, 0))
}