# =============================================================================
# Rivers that teams cannot cross without a bridge: the Jubba and the Shabelle
# (data/boundary_lines/rivers.rds, made by scripts/build_river_lines.R).
#   - A new map does not grow across them, except at a crossing.
#   - The boundary clean-up gives a strip on the far bank to the neighbour there
#     (.be_river() in boundary_engine.R), so the border ends up on the river.
# =============================================================================

rivers_file <- 'data/boundary_lines/rivers.rds'
RIVERS <- if (file.exists(rivers_file)) readRDS(rivers_file) else { message('WARNING: ', rivers_file, ' not found -- rivers are not kept as borders'); NULL }
RIVER_GAP_M   <- 100   # a crossing opens the river for this far on either side
RIVER_DEPTH_M <- 300   # ground further than this from the river is not moved to the other bank's areas

#' The river inside an area (sf/sfc), or NULL. grid_sf: its paint grid; with
#' large cells a drawn border can be further from the river.
river_for <- function(area, grid_sf = NULL) {
  if (is.null(RIVERS) || is.null(area)) return(NULL)
  old <- suppressMessages(sf::sf_use_s2(FALSE)); on.exit(suppressMessages(sf::sf_use_s2(old)))
  suppressWarnings(suppressMessages({
    a <- sf::st_union(sf::st_make_valid(sf::st_geometry(sf::st_transform(area, 4326))))
    l <- RIVERS$lines[lengths(sf::st_intersects(RIVERS$lines, a)) > 0]; if (!length(l)) return(NULL)
    # only the stretch here (and about 1 km around), so later steps stay quick
    box <- sf::st_buffer(a, .01); l <- sf::st_intersection(l, box)
    l <- sf::st_cast(sf::st_cast(sf::st_collection_extract(l, 'LINESTRING'), 'MULTILINESTRING'), 'LINESTRING')
    list(lines = l, crossings = RIVERS$crossings[lengths(sf::st_intersects(RIVERS$crossings, box)) > 0], depth = max(RIVER_DEPTH_M, if (!is.null(grid_sf)) 1.5 * max(.cell_m(grid_sf))))
  }))
}
.cell_m <- function(grid_sf) sqrt(as.numeric(sf::st_area(sf::st_set_crs(sf::st_transform(sf::st_geometry(grid_sf), 3857), NA))))

#' The parts of the river that block a new map from growing across, for a grid.
river_barrier <- function(river, grid_sf) {
  if (is.null(river)) return(NULL)
  old <- suppressMessages(sf::sf_use_s2(FALSE)); on.exit(suppressMessages(sf::sf_use_s2(old)))
  l <- sf::st_union(sf::st_transform(river$lines, 3857)); gap <- max(RIVER_GAP_M, .75 * max(.cell_m(grid_sf)))
  if (length(river$crossings)) l <- sf::st_difference(l, sf::st_union(sf::st_buffer(sf::st_transform(river$crossings, 3857), gap)))
  l <- l[!sf::st_is_empty(l)]; if (length(l)) sf::st_sf(geometry = l)
}
