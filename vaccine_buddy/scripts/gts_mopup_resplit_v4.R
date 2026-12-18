# =============================================================================
# gts_mopup_resplit_v4.R -- final mop-up target areas, v4: join the reviewed
# target areas + GTS not-visited additions (gts_mopup_review_overlay.R) and
# split them into street-aligned rectangles of 50 m cells.
#
#   Rscript scripts/gts_mopup_resplit_v4.R
#
# 1 places   the combined shapes dissolved per district; each connected area
# 2 angle    street direction of each place = most common edge direction (mod 90,
#            by length) of building footprints within BLD_NEAR_M of it (as in
#            gts_mopup_target_areas.R); the place's own edges if < MIN_EDGES
# 3 cells    50 m lattice at that angle, clipped to the place; U5 of each cell =
#            scaled under-5 raster x district factor
# 4 pieces   cells in rows along the place's longer direction; each unbroken run
#            cut into equal pieces of <= MAX_LEN cells (and <= MAX_U5 where possible)
# 5 small    pieces < MIN_U5 or < MIN_M2 join an edge-sharing piece of the same
#            place when the result stays <= MAX_LEN cells long and <= MAX_U5;
#            otherwise the edge-sharing piece giving the shortest result; pieces
#            with no edge-sharing piece join the nearest target area in the district
# 6 U5       measured again on the final cleaned shapes (checked against step 3)
# OUTPUT data/gts_data/mopup_2026-12-03/review_results_2026-12-04/
#   remaining_missed_places_20261204_v4.gpkg / _shp.zip / .csv / .xlsx
# =============================================================================
suppressPackageStartupMessages({ library(sf); library(data.table); library(openxlsx) })
sf_use_s2(FALSE)
out    <- 'data/gts_data/mopup_2026-12-03/review_results_2026-12-04'
in_zip <- file.path(out, 'mopup_target_areas_2026-12-03_reviewed_plus_gts.zip')
tag    <- 'remaining_missed_places_20261204_v4'
UTM <- 32638; CELL_M <- 50; MAX_LEN <- 4; MAX_U5 <- 100; MIN_U5 <- 10; MIN_M2 <- 2500
BLD_NEAR_M <- 50; MIN_EDGES <- 20
say <- function(...) { cat(format(Sys.time(), '%H:%M:%S '), ..., '\n', sep = ''); flush.console() }

comb <- st_make_valid(st_transform(st_zm(st_read(paste0('/vsizip/', in_zip), quiet = TRUE)), UTM))
rounds <- read.csv('data/gts_grids/rounds.csv', stringsAsFactors = FALSE)
grid <- st_read(paste0('/vsizip/data/gts_grids/', rounds$grid_file[rounds$tracking_round_id == 1256][1]), quiet = TRUE)
grid <- st_make_valid(st_transform(st_zm(grid), UTM))[, c('tgt_id', 'district', 'ha_name', 'est_pop')]
dist_code <- tapply(sub('-[0-9]+$', '', grid$tgt_id), grid$district, function(x) names(sort(table(x), decreasing = TRUE))[1])
mb <- st_transform(st_read('data/gts_data/mopup_2026-12-03/mopup_2026-12-03.gpkg', 'missed_buildings', quiet = TRUE), UTM)
pop_r <- terra::rast('data/gts_data/derived_v2/population_v2_under5_bra_scaled.tif')
fac   <- fread('data/gts_data/derived_v9/holes_by_district.csv')[, setNames(factor, district)]
pop_of <- function(geo, district) {
  v <- exactextractr::exact_extract(pop_r, st_transform(st_sf(geometry = geo), terra::crs(pop_r)), 'sum', progress = FALSE)
  f <- fac[district]; f[is.na(f)] <- 1; v * f
}
polys <- function(z) {   # polygon part of a geometry (touching edges give lines/points)
  if (inherits(z, c('POLYGON', 'MULTIPOLYGON'))) return(z)
  if (!inherits(z, 'GEOMETRYCOLLECTION')) return(st_polygon())
  p <- Filter(function(w) inherits(w, c('POLYGON', 'MULTIPOLYGON')), unclass(z))
  if (length(p)) st_union(st_sfc(p, crs = UTM))[[1]] else st_polygon()
}

# --- 1 places -------------------------------------------------------------------
mp <- do.call(rbind, lapply(split(comb, comb$district), function(d) {
  u <- st_buffer(st_buffer(st_union(d), 0.5), -0.5)
  st_sf(district = d$district[1], geometry = st_cast(st_collection_extract(st_make_valid(u), 'POLYGON'), 'POLYGON'))
}))
mp <- mp[as.numeric(st_area(mp)) > 1, ]
mp$place_id <- sprintf('%s-P%03d', dist_code[mp$district], ave(seq_len(nrow(mp)), mp$district, FUN = seq_along))
say(nrow(comb), ' combined shapes joined into ', nrow(mp), ' places')

# --- 2 street angle from building footprints ------------------------------------------
bzip <- 'data/gts_data/gts_20261124/01 - Feature Extraction/2026-11 Banadir - building footprints.zip'
say('Reading building footprints (a few minutes) ...')
wkt <- st_as_text(st_transform(st_as_sfc(st_bbox(st_buffer(st_as_sfc(st_bbox(mp)), BLD_NEAR_M + 10))), 4326))
# reading inside the zip is very slow: set BLD_GPKG to an extracted copy of the .gpkg
bsrc <- Sys.getenv('BLD_GPKG', paste0('/vsizip/', bzip, '/2026-11 Banadir - building footprints.gpkg'))
bld <- st_read(bsrc, layer = 'predictions', wkt_filter = wkt, quiet = TRUE)
bg  <- st_transform(st_zm(st_geometry(bld)), UTM); rm(bld)
near <- st_intersects(st_buffer(st_geometry(mp), BLD_NEAR_M), suppressWarnings(st_centroid(bg)))
use <- sort(unique(unlist(near)))
say(length(bg), ' buildings read, ', length(use), ' near the places')
xy <- st_coordinates(bg[use]); lc <- grep('^L', colnames(xy), value = TRUE)
ec <- data.table(xy)[, `:=`(dx = shift(X, -1) - X, dy = shift(Y, -1) - Y), by = lc]
ec <- ec[!is.na(dx), .(f = use[get(lc[length(lc)])], len = sqrt(dx^2 + dy^2), ang = (atan2(dy, dx) * 180 / pi) %% 90)]
setkey(ec, f)
angle_of <- function(e) {
  h <- tapply(e$len, factor(pmin(44, floor(e$ang / 2)), levels = 0:44), sum); h[is.na(h)] <- 0
  h <- h + c(h[45], h[-45]) + c(h[-1], h[1])              # smooth over neighbouring 2-degree bins (circular)
  (which.max(h) - .5) * 2 * pi / 180
}
poly_edges <- function(g) {
  xy <- st_coordinates(g); e <- data.table(xy)[, `:=`(dx = shift(X, -1) - X, dy = shift(Y, -1) - Y), by = c(grep('^L', colnames(xy), value = TRUE))]
  e[!is.na(dx), .(len = sqrt(dx^2 + dy^2), ang = (atan2(dy, dx) * 180 / pi) %% 90)]
}
mp$angle_src <- 'buildings'
mp$th <- vapply(seq_len(nrow(mp)), function(i) {
  e <- ec[J(near[[i]]), nomatch = 0L]
  if (nrow(e) >= MIN_EDGES) return(angle_of(e))
  mp$angle_src[i] <<- 'place edges'; angle_of(poly_edges(st_geometry(mp)[i]))
}, 0)
rm(ec, xy, bg)
say('Street angle from buildings for ', sum(mp$angle_src == 'buildings'), ' of ', nrow(mp), ' places')

# --- 3-5 cells, pieces, small pieces ----------------------------------------------
square <- function(cu, cv, th) {
  u <- CELL_M * c(cu, cu + 1, cu + 1, cu, cu); v <- CELL_M * c(cv, cv, cv + 1, cv + 1, cv)
  st_polygon(list(cbind(u * cos(th) - v * sin(th), u * sin(th) + v * cos(th))))
}
cut_run <- function(u) {   # equal pieces of <= MAX_LEN cells, more pieces if one is over MAX_U5
  n <- length(u); k <- ceiling(n / MAX_LEN)
  repeat {
    g <- ceiling(seq_len(n) / (n / k))
    if (k >= n || all(tapply(u, g, sum) <= MAX_U5 | tabulate(g) == 1)) return(g)
    k <- k + 1
  }
}
pieces <- list(); pc <- 0L; n_long <- 0L
for (i in seq_len(nrow(mp))) {
  g <- st_geometry(mp)[i]; th <- mp$th[i]
  vx <- st_coordinates(g)[, 1:2]
  u <- vx[, 1] * cos(th) + vx[, 2] * sin(th); v <- -vx[, 1] * sin(th) + vx[, 2] * cos(th)
  cand <- CJ(cx = floor(min(u) / CELL_M):floor(max(u) / CELL_M), cy = floor(min(v) / CELL_M):floor(max(v) / CELL_M))
  sq <- st_sfc(Map(square, cand$cx, cand$cy, th), crs = UTM)
  hit <- which(lengths(st_intersects(sq, g)) > 0)
  if (!length(hit)) next
  cg <- suppressWarnings(st_intersection(sq[hit], g))
  hit <- hit[attr(cg, 'idx')[, 1]]
  cg <- st_make_valid(st_sfc(lapply(cg, polys), crs = UTM))
  cg <- st_sfc(lapply(cg, polys), crs = UTM)
  keep <- !st_is_empty(cg) & as.numeric(st_area(cg)) > 1
  if (!any(keep)) next
  cells <- cand[hit][keep]; cgeo <- cg[keep]
  cells[, `:=`(k = .I, m2 = as.numeric(st_area(cgeo)), u5 = pop_of(cgeo, mp$district[i]))]
  # per-cell sums run high (clipped cells): scale them to the U5 of the place's own shape
  cells[, u5 := u5 * pop_of(g, mp$district[i]) / sum(u5)]
  along_u <- diff(range(cells$cx)) >= diff(range(cells$cy))
  cells[, `:=`(a = if (along_u) cx else cy, r = if (along_u) cy else cx)]
  setorder(cells, r, a)
  cells[, run := cumsum(c(1, diff(a) != 1 | diff(r) != 0))]
  cells[, piece := paste(run, cut_run(u5)), by = run]
  cells[, piece := match(piece, unique(piece))]
  key <- function(a, r) paste(a, r)
  done <- integer(0)
  repeat {
    s <- cells[, .(u5 = sum(u5), m2 = sum(m2)), by = piece]
    small <- s[(u5 < MIN_U5 | m2 < MIN_M2) & !piece %in% done][order(u5, m2)]$piece
    if (!length(small)) break
    p <- small[1]; me <- cells[piece == p]
    nb_keys <- c(key(me$a + 1, me$r), key(me$a - 1, me$r), key(me$a, me$r + 1), key(me$a, me$r - 1))
    nbk <- unique(cells[piece != p & key(a, r) %in% nb_keys]$piece)
    if (!length(nbk)) { done <- c(done, p); next }       # no edge-sharing piece: joined later
    opt <- rbindlist(lapply(nbk, function(q) { x <- cells[piece %in% c(p, q)]
      data.table(q = q, len = max(diff(range(x$a)), diff(range(x$r))) + 1, u5 = sum(x$u5)) }))
    ok <- opt[len <= MAX_LEN & u5 <= MAX_U5]
    to <- if (nrow(ok)) ok[order(len, u5)]$q[1] else { n_long <- n_long + 1L; opt[order(len, u5)]$q[1] }
    cells[piece == p, piece := to]
  }
  for (p in unique(cells$piece)) {
    cp <- cells[piece == p]; pc <- pc + 1L
    pieces[[pc]] <- list(place = i, n_cells = nrow(cp), u5 = sum(cp$u5), len = max(diff(range(cp$a)), diff(range(cp$r))) + 1,
                         geom = st_union(cgeo[cp$k])[[1]])
  }
}
ta <- st_sf(place = vapply(pieces, `[[`, 0L, 'place'), n_cells = vapply(pieces, `[[`, 0L, 'n_cells'),
            cell_u5 = vapply(pieces, `[[`, 0, 'u5'), len_cells = vapply(pieces, `[[`, 0, 'len'),
            geometry = st_sfc(lapply(pieces, `[[`, 'geom'), crs = UTM))
ta$district <- mp$district[ta$place]
say(nrow(ta), ' pieces; ', n_long, ' small pieces could only join by going over ', MAX_LEN, ' cells long')

# pieces still small with no edge-sharing piece: nearest target area in the district
ta$m2 <- as.numeric(st_area(ta)); nj <- 0L
repeat {
  sm <- which(ta$cell_u5 < MIN_U5 | ta$m2 < MIN_M2)
  sm <- sm[vapply(sm, function(s) sum(ta$district == ta$district[s]) > 1, TRUE)]
  if (!length(sm)) break
  s <- sm[order(ta$cell_u5[sm], ta$m2[sm])[1]]
  oth <- setdiff(which(ta$district == ta$district[s]), s)
  to <- oth[st_nearest_feature(ta[s, ], ta[oth, ])]
  st_geometry(ta)[to] <- st_buffer(st_union(st_buffer(st_geometry(ta)[c(to, s)], 0)), 0)
  ta$n_cells[to] <- ta$n_cells[to] + ta$n_cells[s]; ta$cell_u5[to] <- ta$cell_u5[to] + ta$cell_u5[s]
  ta$m2[to] <- as.numeric(st_area(st_geometry(ta)[to])); ta <- ta[-s, ]; nj <- nj + 1L
}
say(nj, ' isolated small pieces joined to the nearest target area')

# --- 6 clean, U5 from the final shapes ---------------------------------------------------
clean_one <- function(g) {
  v <- suppressWarnings(st_collection_extract(st_make_valid(g), 'POLYGON'))
  v <- if (length(v)) st_union(v) else st_union(st_buffer(g, 0))
  if (st_is_empty(v) || !st_is_valid(v)) v <- st_union(st_buffer(st_make_valid(g), 0))
  st_cast(v, 'MULTIPOLYGON')
}
clean <- function(geo) do.call(c, lapply(seq_along(geo), function(k) clean_one(geo[k])))
st_geometry(ta) <- clean(st_geometry(ta))
ta4 <- st_transform(ta, 4326); st_geometry(ta4) <- clean(st_geometry(ta4))
bad <- st_is_empty(ta4) | !st_is_valid(ta4)
if (any(bad)) stop(sum(bad), ' target areas with empty or invalid shapes')
st_geometry(ta) <- st_geometry(st_make_valid(st_transform(ta4, UTM)))   # the shapes as written
ta$est_pop <- round(pop_of(st_geometry(ta), ta$district), 1)
say('U5 check: final shapes ', round(sum(ta$est_pop)), ' vs sum of their 50 m cells ', round(sum(ta$cell_u5)))
# final pass on the final shapes: any target area still under MIN_U5 joins the nearest
# (touching where there is one) target area in its district; U5 measured again
nf <- 0L
repeat {
  sm <- which(ta$est_pop < MIN_U5)
  sm <- sm[vapply(sm, function(s) sum(ta$district == ta$district[s]) > 1, TRUE)]
  if (!length(sm)) break
  s <- sm[which.min(ta$est_pop[sm])]
  oth <- setdiff(which(ta$district == ta$district[s]), s)
  to <- oth[st_nearest_feature(ta[s, ], ta[oth, ])]
  st_geometry(ta)[to] <- clean_one(st_buffer(st_union(st_buffer(st_geometry(ta)[c(to, s)], 0)), 0))
  ta$n_cells[to] <- ta$n_cells[to] + ta$n_cells[s]
  ta$est_pop[to] <- round(pop_of(st_geometry(ta)[to], ta$district[to]), 1)
  ta <- ta[-s, ]; nf <- nf + 1L
}
if (nf) {
  ta4 <- st_transform(ta, 4326); st_geometry(ta4) <- clean(st_geometry(ta4))
  st_geometry(ta) <- st_geometry(st_make_valid(st_transform(ta4, UTM)))
  ta$est_pop <- round(pop_of(st_geometry(ta), ta$district), 1)
}
say(nf, ' target areas under ', MIN_U5, ' U5 (final shapes) joined to the nearest; now ', sum(ta$est_pop < MIN_U5), ' under ', MIN_U5, ', U5 total ', round(sum(ta$est_pop)))

# --- attributes ------------------------------------------------------------------------
ta$place_id <- mp$place_id[ta$place]
ta$angle_deg <- round(mp$th[ta$place] * 180 / pi); ta$angle_src <- mp$angle_src[ta$place]
ta$n_bldg <- lengths(st_intersects(ta, mb))   # missed buildings (12-03 analysis) inside
gi <- suppressWarnings(st_collection_extract(st_intersection(st_sf(k = seq_len(nrow(ta)), geometry = st_geometry(ta)), grid[, 'ha_name']), 'POLYGON'))
gi <- data.table(k = gi$k, ha = gi$ha_name, a = as.numeric(st_area(gi)))[, .(a = sum(a)), by = .(k, ha)][order(k, -a)][!duplicated(k)]
ta$ha_name <- gi$ha[match(seq_len(nrow(ta)), gi$k)]
pu5 <- tapply(ta$est_pop, ta$place_id, sum); ta$place_u5 <- round(as.numeric(pu5[ta$place_id]), 1)
ta <- ta[order(ta$district, -ta$place_u5, ta$place_id, seq_len(nrow(ta))), ]
ta$rank <- ave(seq_len(nrow(ta)), ta$district, FUN = seq_along)
ta$tgt_id   <- sprintf('%s-M%03d', dist_code[ta$district], ta$rank)
ta$tgt_name <- sprintf('%s / %s / Mop-up %03d', ta$district, ta$ha_name, ta$rank)
ta$area_m2  <- round(as.numeric(st_area(ta)))
ta$parts    <- lengths(st_geometry(st_cast(ta, 'MULTIPOLYGON')))
mr <- st_minimum_rotated_rectangle(st_geometry(ta))
side <- t(vapply(seq_along(mr), function(k) { m <- st_coordinates(mr[k])[1:3, 1:2]; sort(c(sqrt(sum((m[2, ] - m[1, ])^2)), sqrt(sum((m[3, ] - m[2, ])^2)))) }, c(0, 0)))
ta$len_m <- round(side[, 2]); ta$width_m <- round(side[, 1])
ta <- ta[, c('tgt_id', 'tgt_name', 'district', 'ha_name', 'rank', 'place_id', 'place_u5', 'n_cells', 'n_bldg', 'est_pop',
             'area_m2', 'parts', 'len_m', 'width_m', 'angle_deg', 'angle_src')]

q <- function(x) round(quantile(x, c(0, .1, .25, .5, .75, .9, 1)), 1)
say('Target areas: ', nrow(ta), '; U5 total ', round(sum(ta$est_pop)))
print(rbind(`50 m cells` = q(ta$n_cells), `area (ha)` = q(ta$area_m2 / 1e4), `U5` = q(ta$est_pop),
            `length (m)` = q(ta$len_m), `width (m)` = q(ta$width_m), `length / width` = q(ta$len_m / pmax(ta$width_m, 1))))
cat('U5 < 10:', sum(ta$est_pop < MIN_U5), '; U5 > 100:', sum(ta$est_pop > MAX_U5), '; < 0.25 ha:', sum(ta$area_m2 < MIN_M2),
    '; longer than', MAX_LEN * CELL_M, 'm (+10 m):', sum(ta$len_m > MAX_LEN * CELL_M + 10), '\n')

# --- write -----------------------------------------------------------------------------
ta4 <- st_transform(ta, 4326)
gp <- file.path(out, paste0(tag, '.gpkg')); unlink(gp); st_write(ta4, gp, quiet = TRUE)
sd <- file.path(tempdir(), tag); dir.create(sd, showWarnings = FALSE)
st_write(lwgeom::st_force_polygon_cw(ta4), file.path(sd, paste0(tag, '.shp')), quiet = TRUE, layer_options = 'ENCODING=UTF-8')
zf <- normalizePath(file.path(out, paste0(tag, '_shp.zip')), mustWork = FALSE); unlink(zf)
zip::zip(zf, list.files(sd, full.names = TRUE), mode = 'cherry-pick'); unlink(sd, recursive = TRUE)
fwrite(st_drop_geometry(ta4), file.path(out, paste0(tag, '.csv')))

# Excel: by district, by health area, size and population vs current GTS cells
x <- as.data.table(st_drop_geometry(ta))
tot <- function(d, ...) rbind(d, data.table(..., `Target areas` = sum(d$`Target areas`), `Estimated U5 population` = sum(d$`Estimated U5 population`)))
d <- x[, .(`Target areas` = .N, `Estimated U5 population` = round(sum(est_pop))), by = .(District = district)][order(District)]
d <- tot(d, District = 'Total')
h <- x[, .(`Target areas` = .N, `Estimated U5 population` = round(sum(est_pop))), by = .(District = district, `Health area` = ha_name)][order(District, `Health area`)]
h <- tot(h, District = 'Total', `Health area` = '')
vis <- fread(file.path(out, 'gts_overlay_cells.csv'))
nv <- !vis$visited[match(grid$tgt_id, vis$tgt_id)] %in% TRUE
ga <- as.numeric(st_area(grid))
drow <- function(lbl, a_m2, u5) {
  qs <- c(.1, .25, .5, .75, .9); qa <- quantile(a_m2 / 1e4, qs); qu <- quantile(u5, qs)
  data.table(Set = lbl, Measure = c('Area (ha)', 'U5 population'), N = length(u5), Total = c(round(sum(a_m2) / 1e4), round(sum(u5))),
             Min = c(min(a_m2) / 1e4, min(u5)), P10 = c(qa[1], qu[1]), P25 = c(qa[2], qu[2]), Median = c(qa[3], qu[3]),
             Mean = c(mean(a_m2) / 1e4, mean(u5)), P75 = c(qa[4], qu[4]), P90 = c(qa[5], qu[5]), Max = c(max(a_m2) / 1e4, max(u5)),
             `% under 0.25 ha / under 10 U5` = c(100 * mean(a_m2 < MIN_M2), 100 * mean(u5 < MIN_U5)), `% over 100 U5` = c(NA, 100 * mean(u5 > MAX_U5)))
}
z <- rbind(drow('Final mop-up target areas', x$area_m2, x$est_pop), drow('Current GTS cells (all)', ga, grid$est_pop),
           drow('Current GTS cells (not visited)', ga[nv], grid$est_pop[nv]))
num <- names(z)[sapply(z, is.numeric)]; z[, (num) := lapply(.SD, round, 1), .SDcols = num]
wb <- createWorkbook()
for (s in list(list('By district', d), list('By health area', h), list('Size and population', z))) {
  addWorksheet(wb, s[[1]]); y <- s[[2]]
  writeData(wb, s[[1]], y, headerStyle = createStyle(textDecoration = 'bold', fgFill = '#DDEBF7', border = 'bottom'))
  if (s[[1]] != 'Size and population') {
    addStyle(wb, s[[1]], createStyle(numFmt = '#,##0'), rows = 2:(nrow(y) + 1), cols = (ncol(y) - 1):ncol(y), gridExpand = TRUE, stack = TRUE)
    addStyle(wb, s[[1]], createStyle(textDecoration = 'bold'), rows = nrow(y) + 1, cols = 1:ncol(y), stack = TRUE)
  }
  setColWidths(wb, s[[1]], 1:ncol(y), 'auto'); freezePane(wb, s[[1]], firstRow = TRUE)
}
saveWorkbook(wb, file.path(out, paste0(tag, '.xlsx')), overwrite = TRUE)
print(d)
say('Wrote ', tag, ' .gpkg / _shp.zip / .csv / .xlsx in ', out)
