# Example script accompanying:
# Tichy et al. (2026)
# Algorithmic reconstruction of visual plant community profiles from vegetation plots
#
# This script demonstrates the generation of a synthetic vegetation profile
# from vegetation-plot data using the algorithm described in the paper.
#
# Requirements:
# - magick package
#
# Output:
# vp_flexible.png


options(repos = c(CRAN = 'https://cran.r-project.org'))
user_lib <- file.path(Sys.getenv('USERPROFILE'), 'Documents/R/win-library/')
if (!dir.exists(user_lib)) dir.create(user_lib, recursive = TRUE)
.libPaths(user_lib)

tryCatch({
  if (!require('magick', character.only = TRUE)) {
    install.packages('magick', lib = user_lib, dependencies = TRUE, quiet = TRUE)
  }
  library('magick', character.only = TRUE, lib.loc = user_lib)
}, error = function(e) {
  message('❌ Failed to install or load magick: ', e$message)
  stop('Script terminated.')
})

# ==== CLOSE ANY OPEN DEVICES (safety) ====
try({ while (!is.null(dev.list())) dev.off() }, silent = TRUE)

canvas_h <- 1400                                                      
canvas_w <- 5000                                                     
gap_fraction <- 0.15                                                 
draw_soil <- FALSE                                                    
soiljpg <- ''                                                         
density_factor <- 100                                                 
sorted_type <- 1                                                      # SortType:1 (1=random, 2=cover, 3=height)
rel_txtsize <- canvas_w / 2000

# ==== SPECIES DEFINITION ====
species_def <- data.frame(
  name = c('Agrostis canina', 'Anthoxanthum odoratum', 'Carex canescens', 'Carex nigra', 'Carex rostrata', 'Cirsium palustre', 'Equisetum palustre', 'Eriophorum angustifolium', 'Festuca rubra agg.', 'Galium palustre', 'Galium uliginosum', 'Holcus lanatus', 'Lysimachia vulgaris', 'Potentilla palustris', 'Rumex acetosa', 'Viola palustris'),
  file = c('agrocani2.jpg', 'anthodor.jpg', 'carecane.jpg', 'carenigr2.jpg', 'carerost.jpg', 'cirspalu.jpg', 'equipalu2.jpg', 'erioangu2.jpg', 'festrubr.jpg', 'galipalu.jpg', 'galiulig.jpg', 'holclana2.jpg', 'lysivulg2.jpg', 'comapalu2.jpg', 'rumeacet3.jpg', 'violpalu.jpg'),
  height_px = c(35, 35, 40, 45, 71, 110, 35, 40, 40, 40, 45, 60, 70, 40, 65, 15),
  cover = c(0.03, 0.1, 0.01, 0, 0.01, 0, 0, 0.1, 0.01, 0.01, 0, 0, 0, 0.1, 0, 0.01),
  covindex = c(2, 1, 3, 2, 2, 1, 2, 1, 4, 3, 3, 0.7, 0.5, 1, 2, 0.7),
  stringsAsFactors = FALSE
)


# ==== IMAGE SOURCE ====
path <- 'https://www.sci.muni.cz/botany/juice/NET/Plants/'

# ==== PROGRESS FILE ====
progress_file <- file.path(Sys.getenv('USERPROFILE'), 'Downloads', 'progress.txt')
writeLines('0', con = progress_file)

# ==== RAW IMAGE CACHE ====
raw_image_cache <- new.env()

prepare_plant_instance <- function(file, base_height) {
  message('Loading image: ', file)

  if (exists(file, envir = raw_image_cache)) {
    raw_img <- get(file, envir = raw_image_cache)
  } else {
    raw_img <- image_read(paste0(path, file))  
    assign(file, raw_img, envir = raw_image_cache)
  }

  height_px <- round(base_height * 10 * runif(1, 0.85, 1.2))
  img2 <- raw_img |>
    image_trim(fuzz = 20) |>
    image_resize(paste0('x', height_px)) |>
    image_extent(paste0('x', canvas_h), gravity = 'south', color = 'none') |>
    image_transparent('white', fuzz = 10)

 
  angle <- runif(1, -5, 5)
  img <- image_rotate(img2, angle)

  if (runif(1) < 0.5) {
    if (base_height %% 10 != 1) {
        img <- image_flop(img)
    }
  }

  return(img)
}

# ==== COMPUTE SAMPLE BY HEIGHT AND SCALED DENSITY ====
species_def$cover <- species_def$cover * species_def$covindex

slot_resolution <- 100
ref_canvas_w <- 3000
adjusted_resolution <- round(slot_resolution * density_factor / 100 * canvas_w / ref_canvas_w)

cover_total <- sum(species_def$cover)
if (cover_total > 1) {
  cover_weights <- species_def$cover / cover_total
  gap_count <- 0
} else {
  cover_weights <- species_def$cover
  gap_count <- round((1 - cover_total) * adjusted_resolution)
}

species_def$reps <- pmax(1, round(cover_weights * adjusted_resolution))

# ==== SORT SPECIES ACCORDING TO sorted_type ====
if (sorted_type == 2) {
  species_def <- species_def[order(-species_def$cover), ]
} else if (sorted_type == 3) {
  species_def <- species_def[order(-species_def$height_px), ]
} else {
  species_def <- species_def[sample(nrow(species_def)), ]
}

# ==== GENERATE ORDERED SAMPLE VECTOR ====
species_sample <- unlist(mapply(function(name, reps) rep(name, reps),
                                species_def$name, species_def$reps))
species_sample <- c(species_sample, rep('gap', gap_count))
n_total <- length(species_sample)             

# ==== GENERATE SLOT POSITIONS ====
slot_width <- canvas_w / n_total
slot_centers <- seq(-slot_width / 2, canvas_w + slot_width / 2, length.out = n_total)

# ==== HEURISTIC POSITIONING: minimize penalty ====
compute_penalty <- function(perm, species_sample, slot_centers) {
  penalty <- 0
  pos_by_species <- list()
  for (i in seq_along(perm)) {
    sp <- species_sample[i]
    if (sp == 'gap') next
    x <- slot_centers[perm[i]]
    if (!is.null(pos_by_species[[sp]])) {
      dists <- abs(pos_by_species[[sp]] - x)
      penalty <- penalty + sum(exp(-dists / 100))
    }
    pos_by_species[[sp]] <- c(pos_by_species[[sp]], x)
  }
  return(penalty)
}

set.seed(as.integer(Sys.time()) %% .Machine$integer.max)
best_perm <- NULL
lowest_penalty <- Inf

for (i in 1:100) {
  perm <- sample(n_total)
  pen <- compute_penalty(perm, species_sample, slot_centers)
  if (pen < lowest_penalty) {
    lowest_penalty <- pen
    best_perm <- perm
  }
}

# ==== PREPARE IMAGES ====
plant_slot_pairs <- list()
for (i in seq_along(species_sample)) {
    sp <- species_sample[i]
    if (sp == 'gap') {
      plant_slot_pairs[[i]] <- NULL
    } else {
        sp_info <- species_def[species_def$name == sp, ]
        img <- prepare_plant_instance(sp_info$file[[1]], sp_info$height_px[[1]])
        plant_slot_pairs[[i]] <- list(img = img, x = round(slot_centers[best_perm[i]] - 50))
    }

    pct <- round(i / length(species_sample) * 100)
    try({
      writeLines(as.character(pct), con = progress_file)
    }, silent = TRUE)
}

# ==== CREATE MAIN CANVAS ====
scale_w <- 75 + 35 * rel_txtsize
canvas_main <- image_blank(width = canvas_w - scale_w, height = canvas_h, color = 'white')

# ---- NEW: RANDOM LAYERING BY INDIVIDUALS (only for sorted_type == 1) ----
valid_idx <- which(!sapply(plant_slot_pairs, is.null))
if (length(valid_idx) > 0) {
  if (sorted_type == 1) {
    draw_order <- sample(valid_idx)                                   # random order
  } else {
    draw_order <- valid_idx                                           # deterministic order
  }

  for (i in draw_order) {
    pair <- plant_slot_pairs[[i]]
    offset <- paste0('+', pair$x, '+0')
    canvas_main <- image_composite(canvas_main, pair$img, offset = offset, operator = 'over')
  }
}

# ==== SCALE BAR ====
scale <- image_blank(width = scale_w, height = canvas_h, color = 'white')
for (i in seq(0, canvas_h, by = 100)) {
  label <- paste0((canvas_h - i) / 10, ' cm')
  scale <- image_annotate(scale, label,
                          size = 15 * rel_txtsize, color = 'black',
                          gravity = 'northwest',
                          location = paste0('+5+', i))
}

scale <- image_draw(scale)
for (i in seq(0, canvas_h, by = 100)) {
  segments(25 + 35 * rel_txtsize, i, scale_w, i)
}
dev.off()

# ==== COMBINE CANVAS + SCALE ====
final <- image_append(c(scale, canvas_main), stack = FALSE)

# ==== SOIL IMAGE (OPTIONAL) ====
if (isTRUE(draw_soil)) {
  soil_path <- paste0(path, soiljpg)                     
  try({
    soil_img2 <- image_read(soil_path) |>
      image_transparent('white', fuzz = 20)

    # gray soil image
    soil_img <- soil_img2                                             

    soil_info <- image_info(soil_img)
    tile_w <- soil_info$width
    tile_h <- soil_info$height
    y_offset <- canvas_h - tile_h
    for (x in seq(0, canvas_w - 1, by = 500)) {
      offset <- paste0('+', x, '+', y_offset)
      final <- image_composite(final, soil_img, offset = offset, operator = 'over')
    }
  }, silent = TRUE)
}


if(FALSE) {                                                                     
# ==== SPECIES COVER LIST (ANNOTATION) ==== 
TOGGLE <- '§'

italicize_species_marked <- function(name, toggle = TOGGLE) {
  parts <- strsplit(as.character(name), ' ')[[1]]
  keep_plain <- c('agg.', 's.l.', 'aggr.', 'subsp.', 'ssp.')
  parts_fmt <- sapply(parts, function(p) if (p %in% keep_plain) p else paste0(toggle, p, toggle))
  paste(parts_fmt, collapse = ' ')
}

draw_rich_line <- function(line, x, y, cex = 1, family = 'Times') {
  runs <- strsplit(line, TOGGLE, fixed = TRUE)[[1]]
  italic <- FALSE
  cx <- x
  for (run in runs) {
    if (nzchar(run)) {
      font_now <- if (italic) 3 else 1
      graphics::text(cx, y, labels = run, adj = c(0, 0), 
                     cex = cex, family = family, font = font_now, col = 'black')
      cx <- cx + graphics::strwidth(run, cex = cex, family = family, font = font_now)
    }
    italic <- !italic
  }
}

annotate_mixed_lines <- function(img, lines, x = 120, y = 10, line_height = 32, cex = 1.6, family = 'Times') {
  d <- magick::image_draw(img)
  on.exit(grDevices::dev.off())
  op <- par(xaxs = 'i', yaxs = 'i')
  on.exit(par(op), add = TRUE)
  yy <- y
  for (i in seq_along(lines)) {
    ln <- lines[[i]]
    if (i == 1 && startsWith(ln, 'Displayed species:')) {
      prefix <- 'Displayed species:'
      graphics::text(x, yy, labels = prefix, adj = c(0, 0), 
                     cex = cex, family = family, font = 2, col = 'black')
      x2 <- x + graphics::strwidth(prefix, cex = cex, family = family, font = 2)
      rest <- substring(ln, nchar(prefix) + 1)
      draw_rich_line(rest, x = x2, y = yy, cex = cex, family = family)
    } else {
      draw_rich_line(ln, x = x, y = yy, cex = cex, family = family)
    }
    yy <- yy + line_height
  }
  return(d)
}

if (exists('species_def') && is.data.frame(species_def) && nrow(species_def) > 0) {
    cov_vec <- if ('cover_orig' %in% names(species_def)) {
    species_def[['cover_orig']]
    } else if (all(c('cover', 'covindex') %in% names(species_def))) {
    with(species_def, ifelse(is.finite(covindex) & covindex > 0, cover / covindex, cover))
    } else if ('cover' %in% names(species_def)) {
    species_def[['cover']]
    } else {
    rep(NA_real_, nrow(species_def))
    }

    df <- data.frame(
    name = as.character(species_def[['name']]),
    cover_val = as.numeric(cov_vec),
    stringsAsFactors = FALSE
    )
    df <- df[!duplicated(df$name), , drop = FALSE]
    df$cover_val[is.na(df$cover_val)] <- 0
    df$pct <- round(pmax(0, df$cover_val) * 100)
    df <- df[order(-df$pct, df$name), , drop = FALSE]

    items <- paste0(
      seq_len(nrow(df)), '. ',
      sapply(df$name, italicize_species_marked),
      ': ', df$pct, '%',
      ifelse(seq_len(nrow(df)) < nrow(df), ',', '.')
    )
    paragraph <- paste(c('Displayed species: ', items), collapse = ' ')

lines_wrapped <- strwrap(paragraph, width = 170)

    final <- annotate_mixed_lines(
      img = final,
      lines = lines_wrapped,
      x = scale_w + 20 * rel_txtsize, y = 20 * rel_txtsize,          
      line_height = 26 * rel_txtsize,                                 
      cex = 1.8 * rel_txtsize,                                       
      family = 'sans'                                                 
    )
}
}

# ==== COPYRIGHT TEXT ====
copyright_text <- paste0('(c) L. Tichy, ', format(Sys.Date(), '%Y'))
final <- image_annotate(final, copyright_text,
                        size = 25  * rel_txtsize, color = 'black',
                        gravity = 'southeast',
                        location = '+10+10')

# ==== SAVE OUTPUT ====
output_path <- file.path(Sys.getenv('USERPROFILE'), 'Downloads', 'vp_flexible.png')
image_write(final, output_path)
cat('✅ Done! Image saved to:\n', output_path, '\n')


#### Try with BC species?####

# First, figure out how much overlap there is with images from this central european database and BC: 

# Get list of species in Tichy's db: 
library(rvest)

pg  <- read_html('https://www.sci.muni.cz/botany/juice/NET/community-visualisation.htm')
img <- html_elements(pg, 'img')

src <- html_attr(img, 'src')
lazy <- html_attr(img, 'data-src')          # in case images are lazy-loaded
src <- ifelse(is.na(src), lazy, src)

bestiary <- data.frame(
  name = html_attr(img, 'alt'),
  file = basename(src),
  stringsAsFactors = FALSE
)
bestiary <- bestiary[grepl('\\.jpg$', bestiary$file, ignore.case = TRUE), ]
write.csv(bestiary, 'DSO_outputs/tichy_species_files.csv', row.names = FALSE)

bec_species <- read_excel(getOption("species_list"))

library(dplyr)

bestiary <- read.csv('tichy_species_files.csv', stringsAsFactors = FALSE)

# ---- helpers ----
binomial <- function(x) {
  x <- tolower(trimws(x))
  x <- gsub('[^a-z \\-]', ' ', x)
  x <- gsub('\\s+', ' ', trimws(x))
  sapply(strsplit(x, ' '), function(p) if (length(p) < 2) NA_character_ else paste(p[1], p[2]))
}
genus <- function(x) sapply(strsplit(tolower(trimws(x)), ' '), `[`, 1)

# ---- look at what's in the table first ----
table(bec_species$TaxonLevel)
table(bec_species$Lifeform, bec_species$Lifeform_description)

# ---- prep ----
bestiary$binom <- binomial(bestiary$name)
bestiary$genus <- genus(bestiary$name)

sp <- bec_species |>
  mutate(
    binom = binomial(ScientificName),
    genus = genus(ScientificName)
  )

# Only rows at species level or below can have a species-level match
is_sp_level <- !sp$TaxonLevel %in% c('gen', 'fam')

sp$match      <- is_sp_level & sp$binom %in% bestiary$binom
sp$genus_only <- is_sp_level & !sp$match & sp$genus %in% bestiary$genus
sp$file       <- bestiary$file[match(sp$binom, bestiary$binom)]
sp$file[!sp$match] <- NA

# ---- summary ----
cat('Species-level records in BEC list:', sum(is_sp_level), '\n')
cat('Matched (genus + species):        ', sum(sp$match),
    sprintf('(%.1f%%)', 100 * sum(sp$match) / sum(is_sp_level)), '\n')
cat('Genus only (possible stand-in):   ', sum(sp$genus_only), '\n')
cat('No match:                         ', sum(is_sp_level & !sp$match & !sp$genus_only), '\n')

# ---- by life form ----
sp[is_sp_level, ] |>
  group_by(Lifeform, Lifeform_description) |>
  summarise(n = n(), matched = sum(match), genus_only = sum(genus_only), .groups = 'drop') |>
  mutate(pct_matched = round(100 * matched / n, 1)) |>
  print(n = Inf)

# ---- native vs non-native ----
sp[is_sp_level, ] |>
  group_by(Native) |>
  summarise(n = n(), matched = sum(match), .groups = 'drop') |>
  print()

# ---- list the matches ----
matches <- sp |> filter(match) |> select(ScientificName, EnglishName, Native, file) |>
  arrange(ScientificName)
print(matches, row.names = FALSE)

write.csv(sp, 'bec_species_vs_tichy.csv', row.names = FALSE)

# Species missing from Tichy: 
# Check what TaxonLevel codes exist, so you can see how subspecies/varieties are coded
table(bec_species$TaxonLevel)

# Species only: not genus/family rows, and the name is exactly two words
# (this drops subspecies, varieties, hybrids with extra words, and "spp." entries)
n_words <- lengths(strsplit(trimws(sp$ScientificName), '\\s+'))
is_species <- !sp$TaxonLevel %in% c('gen', 'fam') &
              n_words == 2 &
              !grepl('spp\\.|sp\\.', sp$ScientificName)

not_in_tichy <- sp[is_species & !sp$match, ]

cat('Full species in BEC list:      ', sum(is_species), '\n')
cat('Not in Tichy list:             ', nrow(not_in_tichy), '\n')

# Add a flag for whether another species in the same genus has a Tichy image
out <- not_in_tichy |>
  dplyr::select(ScientificName, EnglishName, Native, Lifeform_description, genus_only) |>
  dplyr::arrange(ScientificName)

print(as.data.frame(out), row.names = FALSE)

write.csv(out, 'DSO_outputs/species_missing_from_tichy.csv', row.names = FALSE)


# Check top 30 species?


becmaster <- dbConnect(
  odbc::odbc(),
  .connection_string = paste0(
    "Driver={Microsoft Access Driver (*.mdb, *.accdb)}; DBQ=",
    getOption("bec.becmaster"), ";"
  )
)

tabs <- dbListTables(becmaster)
tabs[!grepl('^MSys', tabs)]

dbListFields(con, 'YourTableName')
head(dbReadTable(becmaster, 'BECMaster_fixing_Veg'))

library(dplyr)
library(tidyr)

veg_raw <- dbReadTable(becmaster, 'BECMaster_fixing_Veg')

veg <- veg_raw |>
  transmute(
    plot = PlotNumber,
    Code = trimws(Species),
    A = coalesce(TotalA, pmax(Cover1, Cover2, Cover3, na.rm = TRUE)),   # trees
    B = coalesce(TotalB, pmax(Cover4, Cover5, na.rm = TRUE)),           # shrubs
    C = Cover6,                                                          # herbs
    D = Cover7                                                           # moss/lichen
  ) |>
  mutate(across(A:D, ~ replace_na(.x, 0) / 100)) |>
  mutate(cover = 100 * (1 - (1 - A) * (1 - B) * (1 - C) * (1 - D))) |>  # combined cover, max 100
  filter(cover > 0)

# One value per species per plot, in case of duplicate rows
per_plot <- veg |>
  group_by(plot, Code) |>
  summarise(cover = min(sum(cover), 100), .groups = 'drop')

n_plots <- n_distinct(veg_raw$PlotNumber)

top30 <- per_plot |>
  group_by(Code) |>
  summarise(
    constancy  = round(100 * n() / n_plots, 1),   # % of all plots where present
    mean_cover = round(mean(cover), 1),           # mean cover where present
    .groups = 'drop'
  ) |>
  mutate(score = constancy * mean_cover) |>
  arrange(desc(score)) |>
  slice_head(n = 30) |>
  left_join(
    sp |> dplyr::select(Code, ScientificName, EnglishName, TaxonLevel, Lifeform_description,
                        match, genus_only, file),
    by = 'Code'
  )

print(as.data.frame(top30), row.names = FALSE)

cat('\nTop 30 with a Tichy image:        ', sum(top30$match, na.rm = TRUE), '\n')
cat('Top 30 with a congener only:      ', sum(top30$genus_only, na.rm = TRUE), '\n')
cat('Top 30 codes not found in bec_species:', sum(is.na(top30$ScientificName)), '\n')
