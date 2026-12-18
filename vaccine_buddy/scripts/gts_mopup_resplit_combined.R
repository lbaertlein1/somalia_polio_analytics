# =============================================================================
# gts_mopup_resplit_combined.R -- join the reviewed mop-up target areas + the
# GTS not-visited additions (scripts/gts_mopup_review_overlay.R) and re-split
# them into target areas the way scripts/gts_mopup_resplit.R does.
#
#   Rscript scripts/gts_mopup_resplit_combined.R
#
# Joined: the combined shapes are dissolved per district; each connected area is
# a "place". Each place is cut into 50 m cells on a lattice turned to its main
# edge direction, put in rows along its longer direction, and each unbroken run
# of cells is cut into pieces of ~CELLS_PER_TA cells (<= MAX_U5; pieces under
# MIN_U5 join a touching piece, else their nearest target area in the district)
# -- same rules and code as
# gts_mopup_resplit.R. Population = scaled under-5 raster x district factor.
# OUTPUT data/gts_data/mopup_2026-12-03/review_results_2026-12-04/
#   mopup_target_areas_2026-12-03_combined_resplit.zip / .csv
# =============================================================================
suppressPackageStartupMessages({ library(sf); library(data.table) })
sf_use_s2(FALSE)
out <- 'data/gts_data/mopup_2026-12-03/review_results_2026-12-04'
in_zip <- file.path(out, 'mopup_target_areas_2026-12-03_reviewed_plus_gts.zip')
nm <- 'mopup_target_areas_2026-12-03_combined_resplit'
UTM <- 32638; CELL_M <- 50; CELLS_PER_TA <- 4; MAX_U5 <- 100; MIN_U5 <- 10
say <- function(...) { cat(format(Sys.time(), '%H:%M:%S '), ..., '\n', sep = ''); flush.console() }

comb <- st_make_valid(st_transform(st_zm(st_read(paste0('/vsizip/', in_zip), quiet = TRUE)), UTM))
rounds <- read.csv('data/gts_grids/rounds.csv', stringsAsFactors = FALSE)
grid <- st_read(paste0('/vsizip/data/gts_grids/', rounds$grid_file[rounds$tracking_round_id == 1256][1]), quiet = TRUE)
grid <- st_make_valid(st_transform(st_zm(grid), UTM))[, c('tgt_id', 'district', 'ha_name')]
dist_code <- tapply(sub('-[0-9]+$', '', grid$tgt_id), grid$district, function(x) names(sort(table(x), decreasing = TRUE))[1])
mb <- st_transform(st_read('data/gts_data/mopup_2026-12-03/mopup_2026-12-03.gpkg', 'missed_buildings', quiet = TRUE), UTM)
pop_r <- terra::rast('data/gts_data/derived_v2/population_v2_under5_bra_scaled.tif')
fac   <- fread('data/gts_data/derived_v9/holes_by_district.csv')[, setNames(factor, district)]
pop_of <- function(geo, district) {
  v <- exactextractr::exact_extract(pop_r, st_transform(st_sf(geometry = geo), terra::crs(pop_r)), 'sum', progress = FALSE)
  f <- fac[district]; f[is.na(f)] <- 1; v * f
}

# join: dissolve per district (0.5 m snap closes slivers between touching pieces)
mp <- do.call(rbind, lapply(split(comb, comb$district), function(d) {
  u <- st_buffer(st_buffer(st_union(d), 0.5), -0.5)
  p <- st_cast(st_collection_extract(st_make_valid(u), 'POLYGON'), 'POLYGON')
  st_sf(district = d$district[1], geometry = p)
}))
mp <- mp[as.numeric(st_area(mp)) > 1, ]
mp$est_pop <- round(pop_of(st_geometry(mp), mp$district), 1)
mp <- mp[order(mp$district, -mp$est_pop), ]
mp$place_id <- sprintf('%s-P%03d', dist_code[mp$district], ave(seq_len(nrow(mp)), mp$district, FUN = seq_along))
say(nrow(comb), ' combined shapes joined into ', nrow(mp), ' places, ', round(sum(mp$est_pop)), ' U5')

# --- re-split (as gts_mopup_resplit.R) -------------------------------------------
place_angle <- function(g) {
  xy <- st_coordinates(g); e <- data.table(xy)[, `:=`(dx = shift(X, -1) - X, dy = shift(Y, -1) - Y), by = c(grep('^L', colnames(xy), value = TRUE))]
  e <- e[!is.na(dx)][, .(len = sqrt(dx^2 + dy^2), ang = (atan2(dy, dx) * 180 / pi) %% 90)]
  h <- tapply(e$len, factor(pmin(44, floor(e$ang / 2)), levels = 0:44), sum); h[is.na(h)] <- 0
  (which.max(h) - .5) * 2 * pi / 180
}
square <- function(cu, cv, th) {
  u <- CELL_M * c(cu, cu + 1, cu + 1, cu, cu); v <- CELL_M * c(cv, cv, cv + 1, cv + 1, cv)
  st_polygon(list(cbind(u * cos(th) - v * sin(th), u * sin(th) + v * cos(th))))
}
cut_run <- function(u) {
  n <- length(u); k <- ceiling(n / CELLS_PER_TA)
  repeat {
    g <- ceiling(seq_len(n) / (n / k))
    if (k >= n || all(tapply(u, g, sum) <= MAX_U5 | tabulate(g) == 1)) return(g)
    k <- k + 1
  }
}
pieces <- list(); pc <- 0L
for (i in seq_len(nrow(mp))) {
  g <- st_geometry(mp)[i]; th <- place_angle(g)
  vx <- st_coordinates(g)[, 1:2]
  u <- vx[, 1] * cos(th) + vx[, 2] * sin(th); v <- -vx[, 1] * sin(th) + vx[, 2] * cos(th)
  cand <- CJ(cx = floor(min(u) / CELL_M):floor(max(u) / CELL_M), cy = floor(min(v) / CELL_M):floor(max(v) / CELL_M))
  sq <- st_sfc(Map(square, cand$cx, cand$cy, th), crs = UTM)
  hit <- which(lengths(st_intersects(sq, g)) > 0)
  if (!length(hit)) next
  cg <- suppressWarnings(st_intersection(sq[hit], g))
  hit <- hit[attr(cg, 'idx')[, 1]]   # empty intersections are left out: keep cells and shapes aligned
  cg <- st_sfc(lapply(cg, function(z) {
    if (inherits(z, c('POLYGON', 'MULTIPOLYGON'))) return(z)
    if (!inherits(z, 'GEOMETRYCOLLECTION')) return(st_polygon())
    p <- Filter(function(w) inherits(w, c('POLYGON', 'MULTIPOLYGON')), unclass(z))
    if (length(p)) st_union(st_sfc(p, crs = UTM))[[1]] else st_polygon()
  }), crs = UTM)
  keep <- !st_is_empty(cg) & as.numeric(st_area(cg)) > 1
  cells <- cand[hit][keep]; cgeo <- cg[keep]; cells$k <- seq_len(nrow(cells))
  if (!nrow(cells)) next
  cells$u5 <- pop_of(cgeo, mp$district[i])
  along_u <- diff(range(cells$cx)) >= diff(range(cells$cy))
  cells[, `:=`(a = if (along_u) cx else cy, r = if (along_u) cy else cx)]
  setorder(cells, r, a)
  cells[, run := cumsum(c(1, diff(a) != 1 | diff(r) != 0))]
  cells[, piece := paste(run, cut_run(u5)), by = run]
  cells[, piece := match(piece, unique(piece))]
  repeat {
    s <- cells[, .(u5 = sum(u5)), by = piece]; small <- s[u5 < MIN_U5]$piece; merged <- FALSE
    for (p in small) {
      me <- cells[piece == p]
      nbk <- unique(cells[piece != p & ((r %in% me$r & (a %in% (me$a + 1) | a %in% (me$a - 1))) |
                                         (a %in% me$a & (r %in% (me$r + 1) | r %in% (me$r - 1))))]$piece)
      if (!length(nbk)) next
      sn <- s[match(nbk, s$piece)]; sn <- sn[u5 + s[piece == p]$u5 <= MAX_U5]
      if (!nrow(sn)) next
      same_row <- sn$piece %in% cells[r %in% me$r]$piece
      to <- sn[order(!same_row, u5)]$piece[1]
      cells[piece == p, piece := to]; merged <- TRUE; break
    }
    if (!merged) break
  }
  for (p in unique(cells$piece)) {
    cp <- cells[piece == p]; pc <- pc + 1L
    pieces[[pc]] <- list(place = i, n_cells = nrow(cp), u5 = sum(cp$u5), geom = st_union(cgeo[cp$k])[[1]])
  }
}
ta <- st_sf(place = vapply(pieces, `[[`, 0L, 'place'), n_cells = vapply(pieces, `[[`, 0L, 'n_cells'),
            est_pop = round(vapply(pieces, `[[`, 0, 'u5'), 1), geometry = st_sfc(lapply(pieces, `[[`, 'geom'), crs = UTM))
ta$district <- mp$district[ta$place]
ta$est_pop <- round(pop_of(st_geometry(ta), ta$district), 1)   # from the final shapes (cell sums can misalign)
# pieces under MIN_U5 or under MIN_M2 (slivers) join their nearest target area in
# the same district (smallest U5 first)
MIN_M2 <- 2500   # 0.25 ha
ta$area_m2 <- as.numeric(st_area(ta))
nj <- 0L
repeat {
  small <- which(ta$est_pop < MIN_U5 | ta$area_m2 < MIN_M2)
  small <- small[vapply(small, function(s) sum(ta$district == ta$district[s]) > 1, TRUE)]
  if (!length(small)) break
  s <- small[order(ta$est_pop[small], ta$area_m2[small])[1]]
  oth <- setdiff(which(ta$district == ta$district[s]), s)
  to <- oth[st_nearest_feature(ta[s, ], ta[oth, ])]
  st_geometry(ta)[to] <- st_buffer(st_union(st_buffer(st_geometry(ta)[c(to, s)], 0)), 0)
  ta$area_m2[to] <- as.numeric(st_area(st_geometry(ta)[to]))
  ta$n_cells[to] <- ta$n_cells[to] + ta$n_cells[s]
  ta$est_pop[to] <- round(pop_of(st_geometry(ta)[to], ta$district[to]), 1)
  ta <- ta[-s, ]; nj <- nj + 1L
}
say(nj, ' pieces under ', MIN_U5, ' U5 or under ', MIN_M2 / 1e4, ' ha joined to their nearest target area')
ta$place_id <- mp$place_id[ta$place]; ta$place_u5 <- mp$est_pop[ta$place]
ta$n_bldg <- lengths(st_intersects(ta, mb))   # missed buildings (12-03 analysis) inside
# health area: the GTS grid health area covering most of the piece
gi <- suppressWarnings(st_collection_extract(st_intersection(st_sf(k = seq_len(nrow(ta)), geometry = st_geometry(ta)), grid[, 'ha_name']), 'POLYGON'))
gi <- data.table(k = gi$k, ha = gi$ha_name, a = as.numeric(st_area(gi)))[, .(a = sum(a)), by = .(k, ha)][order(k, -a)][!duplicated(k)]
ta$ha_name <- gi$ha[match(seq_len(nrow(ta)), gi$k)]
ta <- ta[order(ta$district, -ta$place_u5, ta$place_id, seq_len(nrow(ta))), ]
ta$rank <- ave(seq_len(nrow(ta)), ta$district, FUN = seq_along)
ta$tgt_id   <- sprintf('%s-M%03d', dist_code[ta$district], ta$rank)
ta$tgt_name <- sprintf('%s / %s / Mop-up %03d', ta$district, ta$ha_name, ta$rank)
ta$area_m2  <- round(as.numeric(st_area(ta)))
ta$parts    <- lengths(st_geometry(st_cast(ta, 'MULTIPOLYGON')))
mr <- st_minimum_rotated_rectangle(st_geometry(ta))
side <- t(vapply(seq_along(mr), function(k) { m <- st_coordinates(mr[k])[1:3, 1:2]; sort(c(sqrt(sum((m[2, ] - m[1, ])^2)), sqrt(sum((m[3, ] - m[2, ])^2)))) }, c(0, 0)))
ta$len_m <- round(side[, 2]); ta$width_m <- round(side[, 1])
ta <- ta[, c('tgt_id', 'tgt_name', 'district', 'ha_name', 'rank', 'place_id', 'place_u5', 'n_cells', 'n_bldg', 'est_pop', 'area_m2', 'parts', 'len_m', 'width_m')]

q <- function(x) round(quantile(x, c(0, .1, .25, .5, .75, .9, 1)), 1)
say('Target areas: ', nrow(ta), ' (combined input ', nrow(comb), '); U5 total ', round(sum(ta$est_pop)))
print(rbind(`50 m cells` = q(ta$n_cells), `area (ha)` = q(ta$area_m2 / 1e4), `U5` = q(ta$est_pop)))
cat('U5 < 10:', sum(ta$est_pop < MIN_U5), '; U5 > 100:', sum(ta$est_pop > MAX_U5), '; in more than one part:', sum(ta$parts > 1), '\n')
print(as.data.table(st_drop_geometry(ta))[, .(tas = .N, u5 = round(sum(est_pop))), by = district][order(district)])

clean_one <- function(g) {
  v <- suppressWarnings(st_collection_extract(st_make_valid(g), 'POLYGON'))
  v <- if (length(v)) st_union(v) else st_union(st_buffer(g, 0))
  if (st_is_empty(v) || !st_is_valid(v)) v <- st_union(st_buffer(st_make_valid(g), 0))
  st_cast(v, 'MULTIPOLYGON')
}
clean <- function(geo) do.call(c, lapply(seq_along(geo), function(k) clean_one(geo[k])))
st_geometry(ta) <- clean(st_geometry(ta))
chk <- pop_of(st_geometry(ta), ta$district)
if (max(abs(chk - ta$est_pop)) > 1) stop('Stored U5 differs from the final shapes by up to ', round(max(abs(chk - ta$est_pop)), 1))
if (any(chk < MIN_U5)) warning(sum(chk < MIN_U5), ' target areas still under ', MIN_U5, ' U5 (alone in their district)')
ta4 <-st_transform(ta, 4326); st_geometry(ta4) <- clean(st_geometry(ta4))
bad <- st_is_empty(ta4) | !st_is_valid(ta4)
if (any(bad)) stop('Target areas with empty or invalid shapes: ', paste(ta4$tgt_id[bad], collapse = ', '))
sd <- file.path(tempdir(), nm); dir.create(sd, showWarnings = FALSE)
st_write(lwgeom::st_force_polygon_cw(ta4), file.path(sd, paste0(nm, '.shp')), quiet = TRUE, layer_options = 'ENCODING=UTF-8')
zf <- normalizePath(file.path(out, paste0(nm, '.zip')), mustWork = FALSE); unlink(zf)
zip::zip(zf, list.files(sd, full.names = TRUE), mode = 'cherry-pick'); unlink(sd, recursive = TRUE)
fwrite(st_drop_geometry(ta4), file.path(out, paste0(nm, '.csv')))
say('Wrote ', zf)
# check: target areas must not overlap (sum of their U5 = U5 of their union)
u_pop <- sum(pop_of(st_union(st_geometry(ta)), 'x') )
cat('Check: sum of target area U5', round(sum(ta$est_pop)), '; U5 of their union (factor 1)', round(u_pop), '; sum with factor 1',
    round(sum(pop_of(st_geometry(ta), rep('x', nrow(ta))))), '\n')
