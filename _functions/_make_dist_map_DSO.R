
# ---- Load basemap layers (run once per session) ----
load_dist_map_layers <- function(
    bgc_path = getOption("bec.spatial"),
    ne_dir = "./DSO_outputs/natural_earth"
) {
  
  dir.create(ne_dir, recursive = TRUE, showWarnings = FALSE)
  
  list(
    bc = ne_states(
      country = "Canada",
      returnclass = "sf"
    ) |>
      filter(name_en == "British Columbia"),
    
    lakes = ne_download(
      scale = 10,
      type = "lakes",
      category = "physical",
      destdir = ne_dir,
      returnclass = "sf"
    ),
    
    rivers = ne_download(
      scale = 10,
      type = "rivers_lake_centerlines",
      category = "physical",
      destdir = ne_dir,
      returnclass = "sf"
    ),
    
    bgc = st_read(
      bgc_path,
      quiet = TRUE
    ) |>
      st_transform(4326)
  )
}

make_dist_map <- function(alliance,
                          plot.env3,
                          layers,
                          level          = "working_alliance",
                          color_by_assoc = FALSE,
                          title          = NULL,
                          base_size      = 7,
                          point_size     = 1,
                          map_ratio      = 2.7/2.6,
                          x_padding      = 1,
                          y_padding      = 0.25) {
  
  plots.map <- plot.env3 |>
    filter(.data[[level]] == alliance) |>
    transmute(
      PlotNumber,
      assoc = working_association,
      bgc,
      lon = Longitude,
      lat = Latitude
    ) |>
    filter(!is.na(lon), !is.na(lat))
  
  if (nrow(plots.map) == 0) {
    stop("No plots with coordinates for ", level, " = ", alliance)
  }
  
  plots_sf <- st_as_sf(
    plots.map,
    coords = c("lon", "lat"),
    crs = 4326,
    remove = FALSE
  )
  
  bgc_sf <- layers$bgc |>
    filter(BGC %in% unique(plots.map$bgc))
  
  # ---- Calculate geographic extent ----
  
  # Start with the plot extent plus padding
  xlim <- c(
    min(plots.map$lon) - x_padding,
    max(plots.map$lon) + x_padding
  )
  
  ylim <- c(
    min(plots.map$lat) - y_padding,
    max(plots.map$lat) + y_padding
  )
  
  # Account approximately for longitude convergence with latitude
  mid_lat <- mean(ylim)
  lon_scale <- cos(mid_lat * pi / 180)
  
  # Convert geographic extent to approximate physical aspect ratio
  x_width <- diff(xlim) * lon_scale
  y_height <- diff(ylim)
  
  current_ratio <- x_width / y_height
  
  # Expand the smaller dimension to achieve the target ratio
  if (current_ratio > map_ratio) {
    
    new_height <- x_width / map_ratio
    
    y_mid <- mean(ylim)
    
    ylim <- y_mid + c(-1, 1) * new_height / 2
    
  } else {
    
    new_width <- y_height * map_ratio
    
    x_mid <- mean(xlim)
    
    xlim <- x_mid + c(-1, 1) * new_width / (2 * lon_scale)
  }
  
  # ---- Main map ----
  
  p <- ggplot() +
    geom_sf(
      data = layers$bc,
      fill = "grey95",
      colour = "black",
      linewidth = 0.3
    ) +
    geom_sf(
      data = layers$lakes,
      fill = "lightblue",
      colour = NA
    ) +
    geom_sf(
      data = layers$rivers,
      colour = "lightblue3",
      linewidth = 0.2
    ) +
    geom_sf(
      data = bgc_sf,
      fill = "grey30",
      colour = NA,
      alpha = 0.5
    )
  
  if (color_by_assoc) {
    
    p <- p +
      geom_sf(
        data = plots_sf,
        aes(colour = assoc),
        size = point_size,
        alpha = 0.8
      ) +
      scale_colour_viridis_d(
        option = "turbo",
        name = NULL
      ) +
      guides(
        colour = guide_legend(
          ncol = 1,
          override.aes = list(size = 2)
        )
      )
    
  } else {
    
    p <- p +
      geom_sf(
        data = plots_sf,
        colour = "black",
        size = point_size,
        alpha = 1,
        shape = 21,
        size = 1,
        fill = "green4"
      )
  }
  
  p <- p +
    coord_sf(
      xlim = xlim,
      ylim = ylim,
      expand = FALSE,
      default_crs = st_crs(4326)
    ) +
    labs(
      title = title,
      x = NULL,
      y = NULL
    ) +
    theme_bw(base_size = base_size) +
    theme(
      aspect.ratio       = 1 / map_ratio,
      panel.grid         = element_blank(),
      panel.border       = element_rect(colour = "black", fill = NA),
      legend.position    = "bottom",
      legend.key         = element_blank(),
      legend.key.height  = unit(0.3, "cm"),
      legend.text        = element_text(size = base_size),
      axis.text          = element_text(size = base_size - 1)
    )
  
  # ---- Locator inset ----
  
  map_box <- st_as_sfc(
    st_bbox(
      c(
        xmin = xlim[1],
        xmax = xlim[2],
        ymin = ylim[1],
        ymax = ylim[2]
      ),
      crs = st_crs(4326)
    )
  )
  
  map_locator <- ggplot() +
    geom_sf(
      data = layers$bc,
      fill = "black",
      colour = "grey30",
      linewidth = 0.2
    ) +
    geom_sf(
      data = map_box,
      fill = NA,
      colour = "green4",
      linewidth = 0.6
    ) +
    theme_void()
  
  p + inset_element(
    map_locator,
    left = 0.001,
    bottom = 0.02,
    right = 0.38,
    top = 0.30,
    align_to = "panel"
  )
}
