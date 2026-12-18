# gts_mopup_overlap_map.R -- map of GTS not-visited cells vs the new method's
# missed cells: current only / both / new only, with district boundaries.
#   Rscript scripts/gts_mopup_overlap_map.R [<date>]
# Population: under-5 raster x district factor (as the GTS grid's est_pop).
suppressPackageStartupMessages({ library(sf); library(leaflet) })
sf_use_s2(FALSE)
args <- commandArgs(trailingOnly = TRUE)
DAY  <- if (length(args) >= 1) args[1] else format(Sys.Date())
dir  <- file.path('data', 'gts_data', paste0('mopup_', DAY))
cg   <- file.path(dir, sprintf('compare_gts_%s.gpkg', DAY))

g <- st_transform(st_read(cg, 'gts_cells', quiet = TRUE), 32638)
g$pop_m2 <- as.numeric(g$est_pop) / as.numeric(st_area(g))
gm   <- g[g$gts_missed == 1, c('tgt_id', 'district', 'pop_m2')]
ours <- st_union(st_transform(st_read(cg, 'our_missed_cells', quiet = TRUE), 32638))
gmu  <- st_union(gm)

# population of a piece = sum over the GTS cells it lies in of area x density
# population of a piece = under-5 raster summed in it x the district factor (how the
# GTS grid's est_pop was made); the district comes from the GTS cells it lies in
pop_r <- terra::rast('data/gts_data/derived_v2/population_v2_under5_bra_scaled.tif')
fac   <- data.table::fread('data/gts_data/derived_v9/holes_by_district.csv')[, setNames(factor, district)]
piece_pop <- function(geo) {
  x <- suppressWarnings(st_collection_extract(st_intersection(g[, 'district'], st_sf(geometry = geo)), 'POLYGON'))
  if (!nrow(x)) return(0)
  v <- exactextractr::exact_extract(pop_r, st_transform(x, terra::crs(pop_r)), 'sum', progress = FALSE)
  f <- fac[x$district]; f[is.na(f)] <- 1
  sum(v * f)
}
pieces <- list(
  'Current only' = st_difference(gmu, ours),
  'Both'         = st_intersection(gmu, ours),
  'New only'     = st_difference(ours, gmu))
pieces <- lapply(pieces, function(p) st_collection_extract(st_make_valid(p), 'POLYGON'))
pops <- vapply(pieces, piece_pop, 0)
print(round(pops))

# valid GTS points, all days; routes = consecutive points of a device joined
# when <= 130 s and <= 75 m apart (same rule as gts_mopup_target_areas.R)
suppressPackageStartupMessages(library(data.table))
pull <- 'data/gts_data/pull_1256'
pdays <- sub('^track_(.*)[.]rds$', '\\1',list.files(pull, '^track_[0-9]{4}-[0-9]{2}-[0-9]{2}[.]rds$'))
tr <- rbindlist(lapply(pdays, function(d) {
  t <- readRDS(file.path(pull, sprintf('track_%s.rds', d))); w <- readRDS(file.path(pull, sprintf('raw_track_%s.rds', d)))
  if (!NROW(t) || !NROW(w)) return(NULL)
  as.data.table(t)[id %in% w$id[as.integer(w$Valid) %in% 1L], .(id, dev = IMEI, ts = GPS_Timestamp_UTC, Lon, Lat)]
}))
tr <- tr[!duplicated(id) & !is.na(Lon) & !is.na(Lat)]
tr[, ts := as.POSIXct(substr(ts, 1, 19), format = '%Y-%m-%dT%H:%M:%S', tz = 'UTC')]
xy <- sf_project('EPSG:4326', 'EPSG:32638', cbind(tr$Lon, tr$Lat)); tr[, `:=`(x = xy[, 1], y = xy[, 2])]
setorder(tr, dev, ts)
tr[, `:=`(dt = as.numeric(ts - shift(ts), units = 'secs'), dm = sqrt((x - shift(x))^2 + (y - shift(y))^2)), by = dev]
tr[, run := cumsum(is.na(dt) | dt > 130 | dm > 75), by = dev]
rr <- tr[, if (.N >= 2) .(Lon, Lat) else NULL, by = .(dev, run)]
routes <- st_sfc(lapply(split(rr, by = c('dev', 'run'), keep.by = FALSE), function(q) st_linestring(as.matrix(q))), crs = 4326)
routes <- st_transform(st_simplify(st_transform(routes, 32638), dTolerance = 2), 4326)
cat(nrow(tr), 'valid points,', length(routes), 'route lines\n')

dist <- st_read('/vsizip/data/gts_data/banadir_districts_2026b.zip', quiet = TRUE)
dist <- st_transform(st_zm(dist), 4326)
gz <- if (file.exists('data/gts_data/green_zone.geojson')) st_read('data/gts_data/green_zone.geojson', quiet = TRUE) else NULL
if (!is.null(gz)) {
  gzu <- st_transform(st_union(gz), 32638)
  cat('GTS current-only U5 inside green zone:', round(piece_pop(st_intersection(pieces[['Current only']], gzu))), '
')
}
cols <- c('Current only' = '#00ffff', 'Both' = '#ff00ff', 'New only' = '#ffff00')
m <- leaflet(options = leafletOptions(preferCanvas = TRUE)) |>
  addProviderTiles('Esri.WorldImagery', group = 'Satellite') |>
  addProviderTiles('Esri.WorldStreetMap', group = 'Streets')
for (k in names(pieces)) {
  m <- addPolygons(m, data = st_transform(st_sf(geometry = pieces[[k]]), 4326), color = cols[[k]], weight = 1.5, opacity = 1,
                   fillColor = cols[[k]], fillOpacity = .45, group = k, label = sprintf('%s (~%s U5 in this layer)', k, format(round(pops[[k]]), big.mark = ',')))
}
m <- m |>
  addPolylines(data = routes, color = '#39ff14', weight = 1.5, opacity = .8, group = 'Team routes') |>
  addCircleMarkers(lng = tr$Lon, lat = tr$Lat, radius = 1.5, stroke = FALSE, fillColor = '#ff6600', fillOpacity = .9, group = 'Valid points') |>
  addPolylines(data = dist, color = '#ffffff', weight = 2.5, opacity = 1, group = 'Districts', label = dist$NAME_L2) |>
  addPolylines(data = if (is.null(gz)) dist[0, ] else gz, color = '#ffffff', weight = 3, dashArray = '8 6', opacity = 1, group = 'Green zone', label = 'Green zone (not targeted)') |>
  addLegend('bottomright', colors = cols, labels = sprintf('%s: %s U5', names(cols), format(round(pops), big.mark = ',')), opacity = .8) |>
  addLayersControl(baseGroups = c('Satellite', 'Streets'), overlayGroups = c(names(cols), 'Team routes', 'Valid points', 'Districts', 'Green zone'),
                   options = layersControlOptions(collapsed = FALSE)) |>
  hideGroup(c('Team routes', 'Valid points'))
owd <- setwd(dir)
hf <- sprintf('overlap_map_%s.html', DAY)
htmlwidgets::saveWidget(m, hf, selfcontained = FALSE, libdir = 'map_lib', title = sprintf('GTS vs new method %s', DAY))
# one file to send: library scripts and styles (with their images) written into the page
h <- paste(readLines(hf, warn = FALSE, encoding = 'UTF-8'), collapse = '\n')
rd <- function(f) paste(readLines(f, warn = FALSE, encoding = 'UTF-8'), collapse = '\n')
for (s in regmatches(h, gregexpr('<script src="map_lib/[^"]+"></script>', h))[[1]]) {
  f <- sub('^<script src="([^"]+)".*$', '\\1', s)
  h <- sub(s, paste0('<script>', gsub('</script>', '<\\\\/script>', rd(f), fixed = TRUE), '</script>'), h, fixed = TRUE)
}
for (s in regmatches(h, gregexpr('<link href="map_lib/[^"]+" rel="stylesheet" />', h))[[1]]) {
  f <- sub('^<link href="([^"]+)".*$', '\\1', s); css <- rd(f)
  for (u in unique(regmatches(css, gregexpr('url\\([^)]+\\)', css))[[1]])) {
    r <- gsub('^url\\([\'"]?|[\'"]?\\)$', '', u); q <- file.path(dirname(f), sub('[?#].*$', '', r))
    if (!grepl('^(data:|http|#)', r) && file.exists(q))
      css <- gsub(u, sprintf('url("data:%s;base64,%s")', if (grepl('svg$', q)) 'image/svg+xml' else 'image/png',
                             jsonlite::base64_enc(readBin(q, 'raw', file.size(q)))), css, fixed = TRUE)
  }
  h <- sub(s, paste0('<style>', css, '</style>'), h, fixed = TRUE)
}
writeLines(h, hf, useBytes = TRUE)
unlink('map_lib', recursive = TRUE)
setwd(owd)
cat('Map: ', file.path(dir, sprintf('overlap_map_%s.html', DAY)), '\n')
