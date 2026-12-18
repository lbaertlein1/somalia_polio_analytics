# =============================================================================
# gts_mopup_final_overlap_map.R -- map of the final mop-up target areas
# (gts_mopup_resplit_combined.R) against the current GTS targeted areas not
# visited (gts_overlay_cells.csv from gts_mopup_review_overlay.R):
#   current only (GTS not visited, not in new) / both / new only
# U5 of each layer = scaled under-5 raster x district factor.
#   Rscript scripts/gts_mopup_final_overlap_map.R
# OUTPUT data/gts_data/mopup_2026-12-03/review_results_2026-12-04/final_overlap_map.html
# =============================================================================
suppressPackageStartupMessages({ library(sf); library(leaflet); library(data.table) })
sf_use_s2(FALSE)
out <- 'data/gts_data/mopup_2026-12-03/review_results_2026-12-04'
UTM <- 32638
rounds <- read.csv('data/gts_grids/rounds.csv', stringsAsFactors = FALSE)
grid <- st_read(paste0('/vsizip/data/gts_grids/', rounds$grid_file[rounds$tracking_round_id == 1256][1]), quiet = TRUE)
grid <- st_make_valid(st_transform(st_zm(grid), UTM))[, c('tgt_id', 'district')]
vis <- fread(file.path(out, 'gts_overlay_cells.csv'))
grid$visited <- vis$visited[match(grid$tgt_id, vis$tgt_id)]
gm_u  <- st_union(grid[!grid$visited %in% TRUE, ])
fin   <- st_make_valid(st_transform(st_zm(st_read(file.path(out, 'remaining_missed_places_20261204_v4.gpkg'), quiet = TRUE)), UTM))
fin_u <- st_union(fin)

pop_r <- terra::rast('data/gts_data/derived_v2/population_v2_under5_bra_scaled.tif')
fac   <- fread('data/gts_data/derived_v9/holes_by_district.csv')[, setNames(factor, district)]
# U5 of a layer: each piece keeps the district of the target area / GTS cell it
# comes from (no re-cutting by the grid, whose cells can overlap), raster sum x
# district factor
# U5 of a piece = U5 of the target area / GTS cell it comes from x the share of
# that shape's area it covers (additive: the pieces of a shape sum to the shape)
pp <- function(x) {
  x <- suppressWarnings(st_collection_extract(st_make_valid(x), 'POLYGON'))
  if (!nrow(x)) return(0)
  sum(x$u5 * as.numeric(st_area(x)) / x$src_m2)
}
g0 <- st_read(paste0('/vsizip/data/gts_grids/', rounds$grid_file[rounds$tracking_round_id == 1256][1]), quiet = TRUE)
grid$u5 <- g0$est_pop[match(grid$tgt_id, g0$tgt_id)]
grid$src_m2 <- as.numeric(st_area(grid))
fin$u5 <- fin$est_pop; fin$src_m2 <- as.numeric(st_area(fin))
gm <- grid[!grid$visited %in% TRUE, c('district', 'u5', 'src_m2')]
fd <- fin[, c('district', 'u5', 'src_m2')]
lay <- list(
  'Current GTS not visited, not in new' = suppressWarnings(st_difference(gm, fin_u)),
  'Both current GTS and new'            = suppressWarnings(st_intersection(fd, gm_u)),
  'New, not in current GTS'             = suppressWarnings(st_difference(fd, gm_u)))
pops <- vapply(lay, pp, 0)
pieces <- lapply(lay, function(p) st_union(st_collection_extract(st_make_valid(st_geometry(p)), 'POLYGON')))
print(round(pops))
cat('Check: both + new only =', round(pops[2] + pops[3]), '; final TAs', nrow(fin), 'U5', round(sum(fin$est_pop)),
    '| current only + both =', round(pops[1] + pops[2]), '; GTS not visited U5', round(pp(gm)), '\n')

cols <- setNames(c('#00e5ff', '#ff00e6', '#fff200'), names(pieces))
lab <- sprintf('%s<br>%s / %s<br>~%s U5', fin$tgt_id, fin$district, fin$ha_name, round(fin$est_pop))
m <- leaflet(options = leafletOptions(preferCanvas = TRUE)) |>
  addProviderTiles('Esri.WorldImagery', group = 'Satellite') |>
  addProviderTiles('OpenStreetMap', group = 'Streets')
for (k in names(pieces))
  m <- addPolygons(m, data = st_transform(st_sf(geometry = pieces[[k]]), 4326), color = cols[[k]], weight = 1, opacity = 1,
                   fillColor = cols[[k]], fillOpacity = .5, group = k, label = sprintf('%s (~%s U5 in this layer)', k, format(round(pops[[k]]), big.mark = ',')))
m <- m |>
  addPolygons(data = st_transform(fin, 4326), color = '#ffffff', weight = 1, opacity = .9, fill = TRUE, fillOpacity = 0,
              group = 'Final target areas (outlines)', label = lapply(lab, htmltools::HTML)) |>
  addLegend('bottomright', colors = cols, opacity = .9, labels = sprintf('%s: ~%s U5', names(cols), format(round(pops), big.mark = ','))) |>
  addLayersControl(baseGroups = c('Satellite', 'Streets'), overlayGroups = c(names(cols), 'Final target areas (outlines)'),
                   options = layersControlOptions(collapsed = FALSE)) |>
  hideGroup('Final target areas (outlines)')
owd <- setwd(out)
hf <- 'final_overlap_map.html'
htmlwidgets::saveWidget(m, hf, selfcontained = FALSE, libdir = 'map_lib', title = 'Mop-up final vs GTS')
# one file: library scripts and styles written into the page (as scripts/gts_mopup_overlap_map.R)
h <- paste(readLines(hf, warn = FALSE, encoding = 'UTF-8'), collapse = '\n')
rd <- function(f) paste(readLines(f, warn = FALSE, encoding = 'UTF-8'), collapse = '\n')
for (s1 in regmatches(h, gregexpr('<script src="map_lib/[^"]+"></script>', h))[[1]]) {
  f <- sub('^<script src="([^"]+)".*$', '\\1', s1)
  h <- sub(s1, paste0('<script>', gsub('</script>', '<\\\\/script>', rd(f), fixed = TRUE), '</script>'), h, fixed = TRUE)
}
for (s1 in regmatches(h, gregexpr('<link href="map_lib/[^"]+" rel="stylesheet" />', h))[[1]]) {
  f <- sub('^<link href="([^"]+)".*$', '\\1', s1); css <- rd(f)
  for (u in unique(regmatches(css, gregexpr('url\\([^)]+\\)', css))[[1]])) {
    r <- gsub('^url\\([\'"]?|[\'"]?\\)$', '', u); q <- file.path(dirname(f), sub('[?#].*$', '', r))
    if (!grepl('^(data:|http|#)', r) && file.exists(q))
      css <- gsub(u, sprintf('url("data:%s;base64,%s")', if (grepl('svg$', q)) 'image/svg+xml' else 'image/png',
                             jsonlite::base64_enc(readBin(q, 'raw', file.size(q)))), css, fixed = TRUE)
  }
  h <- sub(s1, paste0('<style>', css, '</style>'), h, fixed = TRUE)
}
writeLines(h, hf, useBytes = TRUE)
unlink('map_lib', recursive = TRUE)
setwd(owd)
cat('Wrote', file.path(out, hf), sprintf('(%.1f MB)', file.size(file.path(out, hf)) / 1e6), '\n')
