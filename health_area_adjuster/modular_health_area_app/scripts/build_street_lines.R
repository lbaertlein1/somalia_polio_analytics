# Makes data/streets/<district>.rds (street, river and main-road lines used by
# helpers/street_follow.R) from the OpenStreetMap extract. Run from the app
# folder after updating the extract. Tracks and paths are kept only inside
# Banadir: elsewhere they are mostly rural and lead borders astray.
# Uses the newest district boundary set. Name districts to do only those.
suppressMessages(library(sf)); invisible(sf_use_s2(FALSE))
GPKG <- 'data/osm_inputs/cache/geofabrik_somalia-latest.gpkg'
d <- st_transform(readRDS(max(Sys.glob('data/boundary_sets/*/districts_shp.Rds'))), 4326); dir.create('data/streets', showWarnings = FALSE)
only <- commandArgs(TRUE); if (length(only)) d <- d[d$district_name %in% only, ]
main <- c('motorway', 'trunk', 'primary', 'secondary', 'tertiary'); town <- c('unclassified', 'residential', 'living_street', 'service', 'pedestrian')
for (n in unique(d$district_name)) {
  p <- d[d$district_name == n, ]; area <- st_union(st_buffer(st_make_valid(st_geometry(p)), .003)); banadir <- any(tolower(p$region_name) == 'banadir')
  l <- st_read(GPKG, layer = 'lines', quiet = TRUE, wkt_filter = st_as_text(st_as_sfc(st_bbox(area))))
  l$cls <- sub('_link$', '', ifelse(!is.na(l$highway), l$highway, l$waterway))
  l <- l[l$cls %in% c(main, town, 'river', 'canal', if (banadir) c('track', 'path')), 'cls']; st_geometry(l) <- 'geometry'
  l <- suppressWarnings(l[lengths(st_intersects(l, area)) > 0, ]); if (!nrow(l)) next
  saveRDS(l, file.path('data/streets', paste0(gsub('[^A-Za-z0-9]+', '_', n), '.rds')), compress = 'xz'); cat(n, nrow(l), '\n')
}
