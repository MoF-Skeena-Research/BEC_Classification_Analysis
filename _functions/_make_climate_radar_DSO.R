make_climate_radar <- function(alliance,
                               data,                        # one row per plot, e.g. su.env
                               vars,
                               level        = "alliance",
                               var_labels   = NULL,         # optional named vector, e.g. c(CMD.site = "CMD")
                               strip_probs  = c(0.25, 0.75),      # c(0.1, 0.9) trims outliers from the strip, 0.25/0.75 is interquartile range.
                               strip_colour = "forestgreen",
                               mean_colour  = "darkgreen",
                               label_size   = 2.3,          # mm; ~6.5 pt
                               mean_width   = 1.1,
                               show_range  = TRUE,    # print overall min-max under each axis label
                               caption     = TRUE,    # explanatory caption under the plot
                               wrap_width  = 55)      # characters per caption line; lower it for narrower figures
                               {
  
  rescale01 <- function(x) {
    lo <- quantile(x, 0.01, na.rm = TRUE); hi <- quantile(x, 0.99, na.rm = TRUE)
    pmin(pmax((x - lo) / (hi - lo), 0), 1)
  }
  
  # Rescale using the FULL dataset so axes mean the same for every alliance
  scaled <- data %>% mutate(across(all_of(vars), rescale01))
  
  # Overall min/max in original units (these are what the centre and outer ring mean)
  raw_min <- sapply(vars, function(v) min(data[[v]], na.rm = TRUE))
  raw_max <- sapply(vars, function(v) max(data[[v]], na.rm = TRUE))
  fmt_num <- function(x) format(signif(x, 3), trim = TRUE, scientific = FALSE)
  
  unit_plots <- scaled %>% filter(.data[[level]] == alliance)
  if (nrow(unit_plots) == 0) stop("No rows found for ", level, " = ", alliance)
  
  safe <- function(x) ifelse(is.finite(x), x, 0)   # a missing variable plots at the centre
  
  # ---- Alliance strip (min-max across its plots) and mean ----
  unit_lo   <- safe(sapply(vars, function(v) quantile(unit_plots[[v]], strip_probs[1], na.rm = TRUE)))
  unit_hi   <- safe(sapply(vars, function(v) quantile(unit_plots[[v]], strip_probs[2], na.rm = TRUE)))
  unit_mean <- safe(sapply(vars, function(v) mean(unit_plots[[v]], na.rm = TRUE)))
  

  # ---- Geometry: variable i sits at angle theta_i, clockwise from the top ----
  n     <- length(vars)
  theta <- 2 * pi * (0:(n - 1)) / n
  ring  <- function(r) data.frame(x = r * sin(theta), y = r * cos(theta))
  close <- function(d) bind_rows(d, d[1, ])
  
  strip <- bind_rows(lapply(seq_len(n), function(i) {
    j <- if (i == n) 1 else i + 1
    data.frame(
      x  = c(unit_hi[i] * sin(theta[i]), unit_hi[j] * sin(theta[j]),
             unit_lo[j] * sin(theta[j]), unit_lo[i] * sin(theta[i])),
      y  = c(unit_hi[i] * cos(theta[i]), unit_hi[j] * cos(theta[j]),
             unit_lo[j] * cos(theta[j]), unit_lo[i] * cos(theta[i])),
      id = i
    )
  }))
  
  ang   <- seq(0, 2 * pi, length.out = 100)
  rings <- bind_rows(lapply(c(0.25, 0.5, 0.75, 1), function(r)
    data.frame(x = r * sin(ang), y = r * cos(ang), r = r)))
  spokes <- data.frame(x = 0, y = 0, xend = sin(theta), yend = cos(theta))
  
   lab <- if (is.null(var_labels)) vars else unname(ifelse(vars %in% names(var_labels), var_labels[vars], vars))
  
   if (show_range) lab <- paste0(lab, "\n", fmt_num(raw_min), "\u2013", fmt_num(raw_max))
  labels_df <- data.frame(x = 1.2 * sin(theta), y = 1.2 * cos(theta), label = lab)
  
  pct <- function(p) if (p == 0) "minimum" else if (p == 1) "maximum" else paste0(round(p * 100), "th percentile")
  strip_desc <- if (all(strip_probs == c(0, 1))) "minimum to maximum" else
    paste0(pct(strip_probs[1]), " to ", pct(strip_probs[2]))
  
  cap_text <- paste0(
    "Axes run from the lowest value among all plots (centre) to the highest (outer ring)",
    if (show_range) "; the range is shown under each variable name" else "", ". ",
    "Green band: ", strip_desc, " of this alliance's plots (n = ", nrow(unit_plots), "). ",
    "Dark line: alliance mean."
  )
  cap_text <- paste(strwrap(cap_text, width = wrap_width), collapse = "\n")
  
  ggplot() +
    geom_path(data = rings, aes(x, y, group = r), colour = "grey88", linewidth = 0.25) +
    geom_segment(data = spokes, aes(x = x, y = y, xend = xend, yend = yend),
                 colour = "grey88", linewidth = 0.25) +
    # Outer ring = overall maximum of all plots (centre = overall minimum)
    geom_path(data = rings %>% filter(r == 1), aes(x, y),
              colour = "black", linewidth = 0.4) +
    # Alliance strip (min to max)
    geom_polygon(data = strip, aes(x, y, group = id),
                 fill = strip_colour, alpha = 0.35, colour = NA) +
    # Darker line for the alliance mean
    geom_path(data = close(ring(unit_mean)), aes(x, y),
              colour = mean_colour, linewidth = mean_width) +
    geom_text(data = labels_df, aes(x, y, label = label), size = label_size, lineheight = 0.9) +
    coord_fixed(xlim = c(-1.6, 1.6), ylim = c(-1.6, 1.6), expand = FALSE, clip = "off") +
    labs(caption = if (caption) cap_text else NULL) +
    theme_void() +
    theme(plot.margin = margin(2, 2, 2, 2),
          plot.caption = element_text(size = label_size * .pt * 0.85, hjust = 0.5,
                                      lineheight = 0.95, margin = margin(t = 3)))
}