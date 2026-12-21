# Shared code for the tests: loads the app's own functions, runs the browser
# editing code (www/paint-app.js) in V8, and measures the resulting maps.
# Everything runs from the app folder on the copies in tests/data/.
suppressWarnings(suppressMessages({ library(dplyr); library(sf) }))
invisible(sf::sf_use_s2(FALSE))
quiet <- function(e) suppressWarnings(suppressMessages(e))
quiet({
  source('helpers/app_helpers.R'); source('helpers/variable_grid.R')
  source('helpers/boundary_engine.R')
  source('tabs/health_area/health_area_helpers.R')
  source('tabs/health_area/mod_initial_health_area_generation.R')
  source('tabs/team_area/team_area_helpers.R')
  source('scripts/cleanup/clean_lib.R')
})
# The refine code of build_banadir_r1_versions.R without running that script
for (e in parse('scripts/build_banadir_r1_versions.R'))
  if (is.call(e) && identical(e[[1]], as.name('<-')) &&
      as.character(e[[2]])[1] %in% c('make_refiner', 'REFINE_SMOOTHNESS', 'REFINE_STIFFNESS', 'REFINE_SNAP_TOL')) eval(e, globalenv())

DATA <- 'tests/data'
EXTRA <- c('Inaccessible', 'Unpopulated', 'Out of Scope')   # may be in several pieces
# A map passes with at most this much overlap (m2). Gaps and spill along the
# outer edge may also reach 1 cm x its length, the precision outlines are
# stored at (a large district's edge is hundreds of km long).
TOL_M2 <- 100

read_part <- function(p) { f <- list.files(DATA, sprintf('^%s(_[0-9]+)?[.]rds$', p), full.names = TRUE)
  if (!length(f)) stop('No test data for "', p, '" -- run tests/fetch_data.R first'); do.call(rbind, lapply(f, readRDS)) }
# Published maps or drafts with the area each has to fill (`canvas`)
read_maps <- function(p) { d <- read_part(p); o <- read_part('outlines'); d$canvas <- o$canvas[match(d$version_id, o$version_id)]; stopifnot(!anyNA(d$canvas)); d }
js_vec <- function(x) if (is.na(x)) character() else unlist(jsonlite::fromJSON(x, simplifyVector = FALSE))
read_shape <- function(x) quiet({ g <- geojsonsf::geojson_sf(x); sf::st_crs(g) <- 4326; g })

# ---- The app's steps -------------------------------------------------------
# What the app stores after Save/Submit: the browser outline, cleaned
# (clean_edited_boundary, here without streets), plus the repair in
# .to_json_for_db (mod_db_v2.R).
as_saved <- function(geojson, canvas) quiet(s2_repair_polygons(clean_boundaries(read_shape(geojson), canvas)))

make_app_js <- function() {
  ctx <- make_refiner()
  # "Refine" on a map that is already refined (enterVertexMode's continueFromRefined)
  ctx$eval("
  function continueRefine(gj, cellDeg, stiffness, snapTol) {
    const m = buildVertexModelFromGeojson(gj, 'dfa_name');
    const constants = computeVertexConstants({ '0_0': { lat: 0, lng: 0 }, '0_1': { lat: 0, lng: cellDeg } }, 0, 0, stiffness, snapTol, 1);
    const engine = buildVertexEngine(m.vertexPos, m.areaRings, m.outerVertexIds, constants, () => {}, () => {});
    engine.saveVertexEdits();
    const st = engine.get_state();
    return JSON.stringify(buildAreaGeojson(st.areaRings, st.vertexPos, 'dfa_name'));
  }")
  ctx
}
js_json <- function(x) jsonlite::fromJSON(x, simplifyVector = FALSE)
replay_paint <- function(ctx, grid_sf, cells, canvas) as_saved(ctx$call('refine', js_json(as_geojson_text(grid_sf)),
  setNames(as.list(cells), as.character(grid_sf$cell_id)), js_json(as_geojson_text(canvas)), REFINE_SMOOTHNESS, REFINE_STIFFNESS, REFINE_SNAP_TOL, auto_unbox = TRUE), canvas)
replay_continue <- function(ctx, outline_text, cell_deg, canvas) as_saved(ctx$call('continueRefine', js_json(outline_text), cell_deg, REFINE_STIFFNESS, REFINE_SNAP_TOL, auto_unbox = TRUE), canvas)

# The paint grid a health-area version was painted on (same rule as the Health Areas tab)
ha_grid <- function(canvas, spec_text) quiet({
  c3857 <- sf::st_transform(canvas, 3857); md <- calc_district_max_dim(c3857)
  gn <- max(10L, as.integer(round(md / max(100, min(500, md / 160)))))
  spec <- if (is.na(spec_text)) NULL else normalize_grid_spec(js_json(spec_text))
  make_paint_grid(canvas, grid_n = gn, grid_spec = spec)$grid_sf })

# ---- Measuring a map -------------------------------------------------------
# UTM metres without the CRS label: sf looks the CRS up on every call, which
# was most of the run time (same trick as clean_partition()).
to_utm <- function(x, crs) { g <- sf::st_geometry(sf::st_transform(x, crs)); sf::st_crs(g) <- NA_crs_; U(polys(g, NA_crs_), NA_crs_) }
# One row of measures for a map (sf with dfa_name) that should fill `outline`.
measure <- function(map, outline, sites = NULL) quiet({
  crs <- utm_for(outline); nm <- as.character(map$dfa_name); un <- unique(nm); out <- to_utm(outline, crs)
  g <- lapply(un, function(n) to_utm(map[nm == n, ], crs)); names(g) <- un; all_g <- do.call(c, unname(g)); u <- U(all_g, NA_crs_)
  overlap <- 0; m <- sf::st_intersects(all_g)
  for (i in seq_along(m)) for (j in m[[i]]) if (i < j) overlap <- overlap + A(polys(sf::st_intersection(all_g[i], all_g[j]), NA_crs_))
  invisible(sf::sf_use_s2(TRUE)); sphere <- all(s2::s2_is_valid(sf::st_geometry(map))); invisible(sf::sf_use_s2(FALSE))
  real <- setdiff(un, EXTRA); pieces <- vapply(real, function(n) length(polys(g[[n]], NA_crs_)), 1L); far <- NA_integer_
  if (!is.null(sites) && nrow(sites)) { s <- sites[sites$name %in% real, ]
    p <- sf::st_geometry(sf::st_transform(sf::st_as_sf(s, coords = c('x', 'y'), crs = 4326), crs)); sf::st_crs(p) <- NA_crs_
    far <- sum(!vapply(seq_len(nrow(s)), function(i) any(lengths(sf::st_intersects(p[i], g[[s$name[i]]])) > 0), TRUE)) }
  data.frame(edge_tol = max(TOL_M2, 0.01 * Ln(sf::st_boundary(out))), gap = A(polys(sf::st_difference(out, u), NA_crs_)), spill = A(polys(sf::st_difference(u, out), NA_crs_)), overlap = overlap, sphere_ok = sphere,
             split_areas = sum(pieces > 1), empty = sum(pieces == 0), sites_outside = far) })
read_sites <- function(x) { if (is.na(x)) return(NULL); s <- js_json(x)
  data.frame(name = vapply(s, function(k) k$name %||% NA_character_, ''), x = vapply(s, function(k) as.numeric(k$xy[[1]]), 0), y = vapply(s, function(k) as.numeric(k$xy[[2]]), 0)) }

# ---- Results ---------------------------------------------------------------
# stage: the rewrite stage that has to make the check pass.
result <- function(check, item, ok, value = '', stage) data.frame(check = check, item = as.character(item), ok = as.logical(ok), value = as.character(value), stage = stage)
map_results <- function(prefix, item, m, stage = 2L) rbind(
  result(paste(prefix, '- no gaps'), item, m$gap <= m$edge_tol, sprintf('%.0f m2', m$gap), stage),
  result(paste(prefix, '- no overlaps'), item, m$overlap <= TOL_M2, sprintf('%.0f m2', m$overlap), stage),
  result(paste(prefix, '- no spill outside'), item, m$spill <= m$edge_tol, sprintf('%.0f m2', m$spill), stage),
  result(paste(prefix, '- valid on the sphere'), item, m$sphere_ok, '', stage),
  result(paste(prefix, '- every area one piece'), item, m$split_areas == 0 && m$empty == 0, sprintf('%d split, %d empty', m$split_areas, m$empty), stage),
  if (!is.na(m$sites_outside)) result(paste(prefix, '- sites in own area'), item, m$sites_outside == 0, sprintf('%d outside', m$sites_outside), stage))
