# =============================================================================
# gts_mopup_target_areas.R -- mop-up target areas for GTS: the places still
# missed, from building footprints and team GPS tracks only, as 50 m cells
# grouped into areas of 10-100 missed under-5s.
#
#   Rscript scripts/gts_mopup_target_areas.R [<round_id> [<district,district,...>]]
#   e.g. Rscript scripts/gts_mopup_target_areas.R 1256 Hodan      (one district, mock-up)
#        Rscript scripts/gts_mopup_target_areas.R 1256            (all districts)
#
# INPUTS
#   grid       data/gts_grids/<grid_file of the round in rounds.csv> (the grid in GTS)
#   tracks     data/gts_data/pull_<round>/track_<day>.rds + raw_track_<day>.rds
#              (scripts/gts_pull_rds.R); only points GTS marks Valid = 1
#   buildings  data/gts_data/gts_20261124/01 - Feature Extraction/2026-11 Banadir - building footprints.zip
#
# METHOD
#   1 walked lines: each device's consecutive valid points joined when <= SEG_MAX_S
#     apart in time and <= SEG_MAX_M in distance (longer jumps are gaps), sampled
#     every DENS_M m.
#   2 a building (inside a grid cell) is visited when its footprint edge is within
#     VISIT_M of a walked line (centroid distance minus the footprint's radius);
#     otherwise missed.
#   3 missed places = missed houses chained within CLUSTER_M of each
#     other, with >= MIN_B missed buildings and >= MIN_U5 U5 (isolated houses
#     dropped), ordered along their long axis, turned into the CELL_M cells that
#     hold their missed houses, on a lattice turned to the local street grid (the
#     most common direction of building footprint edges within ANGLE_M); where
#     places at different angles overlap, the larger place keeps the overlap.
#   4 target areas = connected blocks of a place's cells (sharing an edge), grown
#     to <= MAX_U5 U5, blocks under MIN_U5 joined to a neighbour; ranked within each district by the
#     size (U5) of the missed place. Cells never overlap. Cells with >= VISIT_PTS
#     valid points (GTS's visited rule) are dropped as visited before grouping.
#   U5 = the under-5 raster summed in the cell / area x the district factor --
#   how the GTS grid's est_pop was made (POP_RASTER, POP_FACTORS).
#
# OUTPUT  data/gts_data/mopup_<today>/  (data/ is git-ignored)
#   mopup_<today>.gpkg              layers target_areas, missed_places, missed_buildings
#   mopup_target_areas_<today>.zip  target areas as a shapefile, for GTS
#   mopup_target_areas_<today>.csv  ranked list
# =============================================================================

suppressPackageStartupMessages({
  library(sf); library(data.table); library(dbscan)
})
sf_use_s2(FALSE)

args      <- commandArgs(trailingOnly = TRUE)
ROUND_ID  <- if (length(args) >= 1) as.integer(args[1]) else 1256L
DISTRICTS <- if (length(args) >= 2) trimws(strsplit(args[2], ',')[[1]]) else NULL

UTM       <- 32638
VISIT_M   <- 50    # visited: footprint within this of a walked line
SEG_MAX_S <- 130    # join consecutive points at most this many seconds apart ...
SEG_MAX_M <- 75     # ... and at most this many metres apart
DENS_M    <- 5      # walked lines sampled every DENS_M m
CLUSTER_M <- 40     # missed houses chained into one missed place when this close
MIN_B     <- 10     # missed place: at least this many missed buildings
MAX_U5    <- 100    # target area: at most this many estimated missed under-5s ...
MIN_U5    <- 10     # ... and at least this many
CELL_M    <- 50     # missed places and target areas are made of cells this size
ANGLE_M   <- 150    # street-grid angle from building footprints within this of a missed place
VISIT_PTS <- 2      # a cell with this many valid track points is visited (GTS's rule)
POP_RASTER  <- 'data/gts_data/derived_v2/population_v2_under5_bra_scaled.tif'   # under-5 raster the GTS grid was built from
POP_FACTORS <- 'data/gts_data/derived_v9/holes_by_district.csv'               # its district factors (cells sum to BRA)
GREEN_ZONE <- 'data/gts_data/green_zone.geojson'   # left out entirely (airport green zone, drawn by hand)

TODAY   <- format(Sys.Date())
OUT_DIR <- file.path('data', 'gts_data', paste0('mopup_', TODAY))
dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)
say <- function(...) { cat(format(Sys.time(), '%H:%M:%S '), ..., '\n', sep = ''); flush.console() }

# --- grid -----------------------------------------------------------------------
rounds <- read.csv('data/gts_grids/rounds.csv', stringsAsFactors = FALSE)
grid_file <- file.path('data/gts_grids', rounds$grid_file[rounds$tracking_round_id == ROUND_ID][1])
say('Grid ', grid_file)
grid <- st_read(paste0('/vsizip/', grid_file), quiet = TRUE)
grid <- st_make_valid(st_transform(st_zm(grid), UTM))
grid <- grid[, c('tgt_id', 'district', 'ha_name', 'est_pop')]
if (!is.null(DISTRICTS)) {
  bad <- setdiff(DISTRICTS, grid$district); if (length(bad)) stop('Not in grid: ', paste(bad, collapse = ', '))
  grid <- grid[grid$district %in% DISTRICTS, ]
}
dist_code <- tapply(sub('-[0-9]+$', '', grid$tgt_id), grid$district, function(x) names(sort(table(x), decreasing = TRUE))[1])
area_bb <- st_bbox(st_buffer(st_as_sfc(st_bbox(grid)), 300))
say(nrow(grid), ' cells, ', length(unique(grid$district)), ' districts')

# --- buildings --------------------------------------------------------------------
bzip <- 'data/gts_data/gts_20261124/01 - Feature Extraction/2026-11 Banadir - building footprints.zip'
say('Reading building footprints ...')
wkt <- st_as_text(st_transform(st_as_sfc(area_bb), 4326))
# reading inside the zip is very slow (spatial queries re-decompress it): set
# BLD_GPKG to an extracted copy of the .gpkg
bsrc <- Sys.getenv('BLD_GPKG', paste0('/vsizip/', bzip, '/2026-11 Banadir - building footprints.gpkg'))
bld <- st_read(bsrc, layer = 'predictions',
               wkt_filter = wkt, quiet = TRUE)
bld <- st_transform(st_zm(bld[, attr(bld, 'sf_column')]), UTM)
bld$area_m2 <- as.numeric(st_area(bld))
bc <- st_coordinates(suppressWarnings(st_centroid(st_geometry(bld))))
bld$x <- bc[, 1]; bld$y <- bc[, 2]
# grid cell of each building (centroid); buildings outside the grid are not targets
cell_i <- st_intersects(st_as_sf(data.frame(x = bld$x, y = bld$y), coords = c('x', 'y'), crs = UTM), grid)
bld$cell <- vapply(cell_i, function(i) if (length(i)) i[1] else NA_integer_, 1L)
say(nrow(bld), ' buildings read; ', sum(!is.na(bld$cell)), ' inside grid cells')
bld <- bld[!is.na(bld$cell), ]
# the airport green zone is not targeted
gz <- if (file.exists(GREEN_ZONE)) st_union(st_transform(st_read(GREEN_ZONE, quiet = TRUE), UTM)) else NULL
if (!is.null(gz)) {
  in_gz <- lengths(st_intersects(st_as_sf(data.frame(x = bld$x, y = bld$y), coords = c('x', 'y'), crs = UTM), gz)) > 0
  say(sum(in_gz), ' buildings in the green zone left out')
  bld <- bld[!in_gz, ]
}
bld$district <- grid$district[bld$cell]; bld$ha_name <- grid$ha_name[bld$cell]; bld$tgt_id <- grid$tgt_id[bld$cell]
n_in_cell <- tabulate(bld$cell, nbins = nrow(grid))
bld$u5 <- as.numeric(grid$est_pop[bld$cell]) / n_in_cell[bld$cell]

# --- walked lines -----------------------------------------------------------------
pull_dir <- file.path('data', 'gts_data', sprintf('pull_%d', ROUND_ID))
days <- sub('^track_(.*)[.]rds$', '\\1', list.files(pull_dir, '^track_[0-9]{4}-[0-9]{2}-[0-9]{2}[.]rds$'))
say('Tracks: days ', paste(days, collapse = ', '))
tr <- rbindlist(lapply(days, function(d) {
  t <- readRDS(file.path(pull_dir, sprintf('track_%s.rds', d)))
  w <- readRDS(file.path(pull_dir, sprintf('raw_track_%s.rds', d)))
  if (!NROW(t) || !NROW(w)) return(NULL)
  t <- as.data.table(t)[id %in% w$id[as.integer(w$Valid) %in% 1L], .(id, dev = IMEI, team = Team_Code, ts = GPS_Timestamp_UTC, Lon, Lat)]
  t
}))
tr <- tr[!duplicated(id) & !is.na(Lon) & !is.na(Lat)]
tr[, ts := as.POSIXct(substr(ts, 1, 19), format = '%Y-%m-%dT%H:%M:%S', tz = 'UTC')]
xy <- sf_project('EPSG:4326', sprintf('EPSG:%d', UTM), cbind(tr$Lon, tr$Lat))
tr[, `:=`(x = xy[, 1], y = xy[, 2])]
tr <- tr[x >= area_bb['xmin'] - 2000 & x <= area_bb['xmax'] + 2000 & y >= area_bb['ymin'] - 2000 & y <= area_bb['ymax'] + 2000]
setorder(tr, dev, ts)
tr[, `:=`(x0 = shift(x), y0 = shift(y), dt = as.numeric(ts - shift(ts), units = 'secs')), by = dev]
tr[, dm := sqrt((x - x0)^2 + (y - y0)^2)]
seg <- tr[!is.na(dt) & dt <= SEG_MAX_S & dm <= SEG_MAX_M & dm > DENS_M, .(x0, y0, x1 = x, y1 = y, n = ceiling(dm / DENS_M))]
dens <- seg[rep(seq_len(.N), n)][, f := (seq_len(.N) - 1) / n, by = .(x0, y0, x1, y1)][, .(x = x0 + f * (x1 - x0), y = y0 + f * (y1 - y0))]
walk <- rbind(tr[, .(x, y)], dens)
# routes for the map: one line per run of joined points, per device and Somalia local day
tr[, day := format(ts + 3 * 3600, '%Y-%m-%d')]
tr[, brk := is.na(dt) | dt > SEG_MAX_S | dm > SEG_MAX_M]
tr[, run := cumsum(brk), by = dev]
tr[, in_area := x >= area_bb['xmin'] & x <= area_bb['xmax'] & y >= area_bb['ymin'] & y <= area_bb['ymax']]
rr <- tr[, if (.N >= 2 && any(in_area)) .(x, y) else NULL, by = .(dev, team, run, day)]
routes <- if (nrow(rr)) {
  rk <- unique(rr[, .(dev, team, run, day)])
  ls <- lapply(split(rr, by = c('dev', 'team', 'run', 'day'), keep.by = FALSE, sorted = FALSE), function(p) st_linestring(as.matrix(p[, .(x, y)])))
  st_sf(rk, geometry = st_sfc(ls, crs = UTM))
} else NULL
say(nrow(tr), ' valid points (', uniqueN(tr$dev), ' devices), ', nrow(seg), ' joined steps, ', nrow(walk), ' walked sample points')

# --- visited / missed -------------------------------------------------------------
nn <- dbscan::kNN(as.matrix(walk), k = 1, query = cbind(bld$x, bld$y))
bld$walk_m <- pmax(0, as.numeric(nn$dist[, 1]) - sqrt(bld$area_m2 / pi))
bld$missed <- bld$walk_m > VISIT_M
say(sum(bld$missed), ' of ', nrow(bld), ' buildings missed (', round(100 * mean(bld$missed), 1), '%)')

# --- missed places ----------------------------------------------------------------
# Missed houses chained within CLUSTER_M of each other; kept when >= MIN_B missed
# buildings (isolated houses dropped) and, once made into cells, >= MIN_U5 U5. Houses are put in
# order along the place's long axis (for cutting into target areas).
mb <- bld[bld$missed, ]
places <- list(); pid <- 0L
for (dn in sort(unique(mb$district))) {
  di <- which(mb$district == dn)
  if (length(di) < MIN_B) next
  cl <- dbscan::dbscan(cbind(mb$x[di], mb$y[di]), eps = CLUSTER_M, minPts = 1)$cluster
  for (cc in unique(cl)) {
    bi <- di[cl == cc]
    if (length(bi) < MIN_B) next
    xy <- cbind(mb$x[bi], mb$y[bi])
    if (length(bi) > 2) bi <- bi[order(xy %*% prcomp(xy)$rotation[, 1])]
    pid <- pid + 1L
    places[[pid]] <- list(district = dn, b = bi)
  }
}
mb$place <- NA_integer_
for (p in seq_along(places)) mb$place[places[[p]]$b] <- p
say(length(places), ' missed places (>= ', MIN_B, ' missed buildings, >= ', MIN_U5, ' U5) holding ',
    sum(!is.na(mb$place)), ' of ', nrow(mb), ' missed buildings')

# --- 50 m cells, aligned with the local street grid ---------------------------------
# Street-grid angle of each missed place: the most common direction (mod 90 deg,
# weighted by length) of building footprint edges within ANGLE_M of its missed
# houses -- buildings line up with their streets. Each place gets its own lattice
# of CELL_M cells at that angle; the cells holding its missed houses make up the place.
ec <- as.data.table(st_coordinates(st_cast(st_geometry(bld), 'POLYGON')))
setnames(ec, ncol(ec), 'f')
ec[, `:=`(dx = shift(X, -1) - X, dy = shift(Y, -1) - Y), by = .(f, L1)]
ec <- ec[!is.na(dx)][, .(f, len = sqrt(dx^2 + dy^2), ang = (atan2(dy, dx) * 180 / pi) %% 90)]
place_angle <- function(bi) {
  r <- range(mb$x[bi]) + c(-ANGLE_M, ANGLE_M); q <- range(mb$y[bi]) + c(-ANGLE_M, ANGLE_M)
  near <- which(bld$x >= r[1] & bld$x <= r[2] & bld$y >= q[1] & bld$y <= q[2])
  e <- ec[f %in% near]
  if (!nrow(e)) return(0)
  h <- tapply(e$len, factor(floor(e$ang / 2), levels = 0:44), sum); h[is.na(h)] <- 0
  h <- h + c(h[45], h[-45]) + c(h[-1], h[1])              # smooth over neighbouring 2-deg bins (circular)
  (which.max(h) - .5) * 2 * pi / 180
}
rot   <- function(x, y, th) cbind(u = x * cos(th) + y * sin(th), v = -x * sin(th) + y * cos(th))
square <- function(cu, cv, th) {
  u <- CELL_M * c(cu, cu + 1, cu + 1, cu, cu); v <- CELL_M * c(cv, cv, cv + 1, cv + 1, cv)
  st_polygon(list(cbind(u * cos(th) - v * sin(th), u * sin(th) + v * cos(th))))
}
for (p in seq_along(places)) places[[p]]$th <- place_angle(places[[p]]$b)
pb <- rbindlist(lapply(seq_along(places), function(p) {
  bi <- places[[p]]$b; th <- places[[p]]$th; uv <- rot(mb$x[bi], mb$y[bi], th)
  data.table(place = p, th = th, j = bi, ord = seq_along(bi), cx = floor(uv[, 1] / CELL_M), cy = floor(uv[, 2] / CELL_M), u5 = mb$u5[bi])
}))
cells <- pb[, .(n_bldg = .N, ord = mean(ord), b = list(j)), by = .(place, th, cx, cy)]
# Population: under-5 raster summed in the shape (pixels by the share inside it) x
# the district's factor -- exactly how the GTS grid's est_pop was made, so the two match.
pop_r <- terra::rast(POP_RASTER)
fac   <- fread(POP_FACTORS)[, setNames(factor, district)]
pop_of <- function(geo, district) {
  v <- exactextractr::exact_extract(pop_r, st_transform(st_sf(geometry = geo), terra::crs(pop_r)), 'sum', progress = FALSE)
  f <- fac[district]; f[is.na(f)] <- 1
  v * f
}
cells[, u5 := pop_of(st_sfc(Map(square, cx, cy, th), crs = UTM), vapply(place, function(p) places[[p]]$district, ''))]
say('Street-grid angles of missed places (deg): ', paste(round(sort(vapply(places, `[[`, 0, 'th')) * 180 / pi), collapse = ' '))

# Target areas: connected blocks of a place's cells (sharing an edge), grown from the
# first free cell along the place's long axis by adding neighbouring cells while the
# block stays <= MAX_U5 (a single cell over MAX_U5 stays alone). Blocks under MIN_U5
# join their smallest neighbouring block.
grow_blocks <- function(cx, cy, u, ord) {
  n <- length(u); idx <- setNames(seq_len(n), paste(cx, cy))
  nb <- lapply(seq_len(n), function(i) as.integer(na.omit(idx[paste(cx[i] + c(1, -1, 0, 0), cy[i] + c(0, 0, 1, -1))])))
  g <- integer(n); s <- numeric(0); k <- 0L
  for (seed in order(ord)) {
    if (g[seed]) next
    k <- k + 1L; g[seed] <- k; tot <- u[seed]; front <- seed
    repeat {
      cand <- setdiff(unique(unlist(nb[front])), which(g > 0))
      if (!length(cand)) break
      added <- FALSE
      for (c in cand[order(ord[cand])]) if (tot + u[c] <= MAX_U5) { g[c] <- k; tot <- tot + u[c]; front <- c(front, c); added <- TRUE }
      if (!added) break
    }
    s[k] <- tot
  }
  done <- rep(FALSE, k)
  repeat {
    small <- which(s < MIN_U5 & !done & s > 0); if (!length(small)) break
    i <- small[1]; ci <- which(g == i)
    nbk <- setdiff(unique(g[unlist(nb[ci])]), i)
    if (!length(nbk)) { done[i] <- TRUE; next }            # no neighbour: stays as it is
    j <- nbk[which.min(s[nbk])]; g[ci] <- j; s[j] <- s[j] + s[i]; s[i] <- 0
  }
  match(g, unique(g))
}
# GTS's rule: a cell with >= VISIT_PTS valid track points is visited, and drops out
cells[, npts := {
  th <- th[1]; r <- range(mb$x[unlist(b)]) + c(-2 * CELL_M, 2 * CELL_M); q <- range(mb$y[unlist(b)]) + c(-2 * CELL_M, 2 * CELL_M)
  tp <- tr[x >= r[1] & x <= r[2] & y >= q[1] & y <= q[2]]
  uv <- rot(tp$x, tp$y, th); k <- paste(floor(uv[, 1] / CELL_M), floor(uv[, 2] / CELL_M))
  as.integer(table(factor(k, levels = paste(cx, cy))))
}, by = place]
vis_cells <- cells[npts >= VISIT_PTS]
cells <- cells[npts < VISIT_PTS]
say(nrow(vis_cells), ' cells visited (>= ', VISIT_PTS, ' valid points) dropped, holding ', sum(vis_cells$n_bldg), ' missed buildings')
cells[, ptot := sum(u5), by = place]
cells <- cells[ptot >= MIN_U5]
setorder(cells, place, ord)
cells[, grp := grow_blocks(cx, cy, u5, ord), by = place]
say(nrow(cells), ' cells of ', CELL_M, ' m in ', uniqueN(cells$place), ' missed places')

dissolve <- function(cx, cy, th) st_union(st_sfc(Map(square, cx, cy, th), crs = UTM))
summ <- function(d, by) {
  out <- d[, .(n_cells = .N, n_bldg = sum(n_bldg), est_pop = round(sum(u5), 1), b = list(unlist(b)),
               geometry = list(dissolve(cx, cy, th)[[1]])), by = by]
  out[, district := vapply(place, function(p) places[[p]]$district, '')]
  out[, ha_name := vapply(b, function(bi) names(sort(table(mb$ha_name[bi]), decreasing = TRUE))[1], '')]
  out
}
mpd <- summ(cells, 'place')
tad <- summ(cells, c('place', 'grp'))

# rank: the largest missed places first, their pieces in order along the place
tad[, place_u5 := mpd$est_pop[match(place, mpd$place)]]
setorder(tad, district, -place_u5, place, grp)
tad[, rank := seq_len(.N), by = district]
tad[, `:=`(tgt_id = sprintf('%s-M%03d', dist_code[district], rank),
           tgt_name = sprintf('%s / %s / Mop-up %03d', district, ha_name, rank),
           place_id = sprintf('%s-P%03d', dist_code[district], place))]
setorder(mpd, district, -est_pop)
mpd[, place_id := sprintf('%s-P%03d', dist_code[district], place)]
ta <- st_sf(tad[, .(tgt_id, tgt_name, district, ha_name, rank, place_id, place_u5, n_cells, n_bldg, est_pop)],
            geometry = st_sfc(tad$geometry, crs = UTM))
mp <- st_sf(mpd[, .(place_id, district, ha_name, n_cells, n_bldg, est_pop)], geometry = st_sfc(mpd$geometry, crs = UTM))
# places at different angles can overlap at their edges: the larger place keeps it
po <- order(-mp$est_pop); taken <- NULL
for (i in po) {
  pl <- mpd$place[i]; ti <- which(tad$place == pl)
  if (!is.null(taken)) {
    clip <- function(g) { d <- st_collection_extract(st_difference(g, taken), 'POLYGON'); if (length(d)) st_union(d) else g }
    st_geometry(mp)[i] <- clip(st_geometry(mp)[i])
    for (t in ti) st_geometry(ta)[t] <- clip(st_geometry(ta)[t])
  }
  taken <- if (is.null(taken)) st_geometry(mp)[i] else st_union(taken, st_geometry(mp)[i])
}
# clip to the GTS targeted areas (cells can reach past the grid's edge), outside the green zone
grid_u <- st_union(grid)
if (!is.null(gz)) grid_u <- st_difference(grid_u, gz)   # and nothing reaches into the green zone
clip_to_grid <- function(geo) st_sfc(lapply(seq_along(geo), function(i) {
  x <- st_collection_extract(st_intersection(geo[i], grid_u), 'POLYGON'); if (length(x)) st_union(x)[[1]] else geo[[i]] }), crs = UTM)
st_geometry(ta) <- clip_to_grid(st_geometry(ta)); st_geometry(mp) <- clip_to_grid(st_geometry(mp))
# population of the final shapes (raster x district factor), then rank again
ta$est_pop <- round(pop_of(st_geometry(ta), ta$district), 1)
mp$est_pop <- round(pop_of(st_geometry(mp), mp$district), 1)
ta$place_u5 <- mp$est_pop[match(ta$place_id, mp$place_id)]
ta <- ta[order(ta$district, -ta$place_u5, ta$place_id, ta$rank), ]
ta$rank <- ave(seq_len(nrow(ta)), ta$district, FUN = seq_along)
ta$tgt_id <- sprintf('%s-M%03d', dist_code[ta$district], ta$rank)
ta$tgt_name <- sprintf('%s / %s / Mop-up %03d', ta$district, ta$ha_name, ta$rank)
mp <- mp[order(mp$district, -mp$est_pop), ]
ta$area_m2 <- round(as.numeric(st_area(ta)))
ta$parts   <- lengths(st_geometry(st_cast(ta, 'MULTIPOLYGON')))
mr <- st_minimum_rotated_rectangle(st_geometry(ta))
side <- t(vapply(seq_along(mr), function(i) { m <- st_coordinates(mr[i])[1:3, 1:2]; sort(c(sqrt(sum((m[2, ] - m[1, ])^2)), sqrt(sum((m[3, ] - m[2, ])^2)))) }, c(0, 0)))
ta$len_m <- round(side[, 2]); ta$width_m <- round(side[, 1])
say('Target areas: ', nrow(ta), ', U5 median ', median(ta$est_pop), ' (range ', min(ta$est_pop), '-', max(ta$est_pop), '), median ',
    median(ta$n_cells), ' cells, ', sum(ta$parts > 1), ' in more than one part')

# --- write ------------------------------------------------------------------------
sfx <- if (is.null(DISTRICTS)) TODAY else paste0(TODAY, '_', paste(gsub(' ', '', DISTRICTS), collapse = '_'))
gp <- file.path(OUT_DIR, sprintf('mopup_%s.gpkg', sfx))
unlink(gp)
ta4 <- st_transform(ta, 4326); mp4 <- st_transform(mp, 4326)
mbo <- st_transform(st_sf(district = mb$district, ha_name = mb$ha_name, tgt_id = mb$tgt_id, walk_m = round(mb$walk_m),
                          place = ifelse(is.na(mb$place), 'isolated (not in a missed place)', sprintf('%s-P%03d', dist_code[mb$district], mb$place)),
                          geometry = st_geometry(mb)), 4326)
st_write(ta4, gp, 'target_areas', quiet = TRUE)
st_write(mp4, gp, 'missed_places', quiet = TRUE, append = TRUE)
st_write(mbo, gp, 'missed_buildings', quiet = TRUE, append = TRUE)
shp_dir <- file.path(tempdir(), sprintf('mopup_target_areas_%s', sfx)); dir.create(shp_dir, showWarnings = FALSE)
st_write(lwgeom::st_force_polygon_cw(ta4), file.path(shp_dir, sprintf('mopup_target_areas_%s.shp', sfx)), quiet = TRUE, delete_layer = TRUE,
         layer_options = 'ENCODING=UTF-8')   # .cpg file; outer rings clockwise as the shapefile spec wants
zf <- normalizePath(file.path(OUT_DIR, sprintf('mopup_target_areas_%s.zip', sfx)), mustWork = FALSE); unlink(zf)
zip::zip(zf, list.files(shp_dir, full.names = TRUE), mode = 'cherry-pick')
fwrite(st_drop_geometry(ta4), file.path(OUT_DIR, sprintf('mopup_target_areas_%s.csv', sfx)))

# district summary
sm <- data.table(district = bld$district, missed = bld$missed, u5 = bld$u5)[, .(buildings = .N, missed = sum(missed)), by = district]
sm <- merge(sm, as.data.table(st_drop_geometry(ta))[, .(target_areas = .N, in_targets = sum(n_bldg), u5_in_targets = round(sum(est_pop))), by = district], all.x = TRUE)
print(sm)
fwrite(sm, file.path(OUT_DIR, sprintf('mopup_summary_%s.csv', sfx)))

say('Done. Files in ', normalizePath(OUT_DIR))
