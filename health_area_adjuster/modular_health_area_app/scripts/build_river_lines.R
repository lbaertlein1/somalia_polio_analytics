# Makes data/boundary_lines/rivers.rds for helpers/rivers.R: the channels of the
# Jubba and the Shabelle, and the places where they can be crossed. A crossing is
# a mapped bridge, or a main road (tertiary or larger) drawn across the river
# without one. Other rivers are left out: they are mostly dry for most of the year.
# Run from the app folder after updating the OpenStreetMap files.
suppressMessages(library(sf)); invisible(sf_use_s2(FALSE))
RIVER_PATTERN <- 'jubba|shabeel|shebel'; IN <- 'data/osm_inputs/'
rd <- function(f) { x <- st_transform(st_read(paste0(IN, f), quiet = TRUE), 32638); st_geometry(x) <- 'geometry'; x }
r <- rd('somalia_rivers.gpkg'); r <- r[grepl(RIVER_PATTERN, tolower(r$name)) & r$waterway %in% c('river', 'stream'), ]
r <- suppressWarnings(st_cast(st_cast(st_geometry(r), 'MULTILINESTRING'), 'LINESTRING')); all <- st_union(r)
b <- st_geometry(rd('somalia_bridges.gpkg')); b <- b[lengths(st_intersects(b, st_buffer(all, 20))) > 0]
at <- st_centroid(b)
road <- rd('somalia_roads.gpkg'); road <- st_geometry(road)[sub('_link$', '', road$highway) %in% c('motorway', 'trunk', 'primary', 'secondary', 'tertiary')]
x <- st_intersection(road, all); x <- st_centroid(x[!st_is_empty(x)])
x <- x[lengths(st_is_within_distance(x, at, 150)) == 0]
saveRDS(list(lines = st_transform(r, 4326), crossings = st_transform(c(at, x), 4326)), 'data/boundary_lines/rivers.rds')
cat(length(r), 'lines,', round(sum(as.numeric(st_length(r))) / 1000), 'km;', length(at), 'bridges and', length(x), 'road crossings\n')
