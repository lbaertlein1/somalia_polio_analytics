# =============================================================================
# gts_mopup_resplit.R -- re-split the missed places of a gts_mopup_target_areas.R
# run into target areas, without redoing the analysis.
#
#   Rscript scripts/gts_mopup_resplit.R [<date>]
#
# Each missed place (layer missed_places) is made of 50 m cells on a lattice turned
# to the local street grid. The cells are recovered from the place's shape (the
# lattice angle is read from its edges), put in rows along the place's longer
# direction (= along the streets), and each unbroken run of cells in a row is cut
# into equal pieces of about CELLS_PER_TA cells (~1 ha). A piece over MAX_U5 is cut
# smaller (down to one cell); a piece under MIN_U5 joins a touching piece when the
# result stays <= MAX_U5; pieces still under MIN_U5 are dropped. Population =
# under-5 raster x district factor.
#
# Rewrites (after copying the current ones to prev_blocks/):
#   mopup_<date>.gpkg layer target_areas, mopup_target_areas_<date>.zip / .csv
# =============================================================================
suppressPackageStartupMessages({ library(sf); library(data.table) })
sf_use_s2(FALSE)
args <- commandArgs(trailingOnly = TRUE)
DAY  <- if (length(args) >= 1) args[1] else format(Sys.Date())
dir  <- file.path('data', 'gts_data', paste0('mopup_', DAY))
gp   <- file.path(dir, sprintf('mopup_%s.gpkg', DAY))
UTM <- 32638; CELL_M <- 50; CELLS_PER_TA <- 4; MAX_U5 <- 100; MIN_U5 <- 10
say <- function(...) { cat(format(Sys.time(), '%H:%M:%S '), ..., '\n', sep = ''); flush.console() }

# back up what is about to be replaced
bk <- file.path(dir, 'prev_blocks'); dir.create(bk, showWarnings = FALSE)
for (f in c(sprintf('mopup_%s.gpkg', DAY), sprintf('mopup_target_areas_%s.zip', DAY), sprintf('mopup_target_areas_%s.csv', DAY)))
  if (!file.exists(file.path(bk, f))) file.copy(file.path(dir, f), file.path(bk, f))

mp <- st_transform(st_read(gp, 'missed_places', quiet = TRUE), UTM)
mb <- st_transform(st_read(gp, 'missed_buildings', quiet = TRUE), UTM)
old <- st_read(gp, 'target_areas', quiet = TRUE)
dist_code <- tapply(sub('-M[0-9]+$', '', old$tgt_id), old$district, `[`, 1)
pop_r <- terra::rast('data/gts_data/derived_v2/population_v2_under5_bra_scaled.tif')
fac   <- fread('data/gts_data/derived_v9/holes_by_district.csv')[, setNames(factor, district)]
pop_of <- function(geo, district) {
  v <- exactextractr::exact_extract(pop_r, st_transform(st_sf(geometry = geo), terra::crs(pop_r)), 'sum', progress = FALSE)
  f <- fac[district]; f[is.na(f)] <- 1; v * f
}

# lattice angle of a place: the most common edge direction (mod 90), snapped to the
# odd whole degrees the cells were built on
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

# cut a run of cell populations (in order) into equal pieces of ~CELLS_PER_TA cells,
# each <= MAX_U5 where possible
cut_run <- function(u) {
  n <- length(u); k <- ceiling(n / CELLS_PER_TA)
  repeat {
    g <- ceiling(seq_len(n) / (n / k))
    if (k >= n || all(tapply(u, g, sum) <= MAX_U5 | tabulate(g) == 1)) return(g)
    k <- k + 1
  }
}

say('Re-splitting ', nrow(mp), ' missed places')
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
  # keep only the polygon part of each piece (touching edges give lines/points)
  cg <- st_sfc(lapply(cg, function(z) {
    if (inherits(z, c('POLYGON', 'MULTIPOLYGON'))) return(z)
    if (!inherits(z, 'GEOMETRYCOLLECTION')) return(st_polygon())
    p <- Filter(function(w) inherits(w, c('POLYGON', 'MULTIPOLYGON')), unclass(z))
    if (length(p)) st_union(st_sfc(p, crs = UTM))[[1]] else st_polygon()
  }), crs = UTM)
  keep <- !st_is_empty(cg) & as.numeric(st_area(cg)) > 1
  cells <- cand[hit][keep]; cgeo <- cg[keep]; cells$k <- seq_len(nrow(cells))
  cells$u5 <- pop_of(cgeo, mp$district[i])
  # rows along the longer direction of the place
  along_u <- diff(range(cells$cx)) >= diff(range(cells$cy))
  cells[, `:=`(a = if (along_u) cx else cy, r = if (along_u) cy else cx)]
  setorder(cells, r, a)
  cells[, run := cumsum(c(1, diff(a) != 1 | diff(r) != 0))]
  cells[, piece := paste(run, cut_run(u5)), by = run]
  cells[, piece := match(piece, unique(piece))]
  # small pieces join a touching piece (same row first) while the result stays <= MAX_U5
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
# pieces still under MIN_U5 (nothing to join) are dropped
drop <- ta$est_pop < MIN_U5
say('Dropped ', sum(drop), ' pieces under ', MIN_U5, ' U5 that could not join a neighbour (', round(sum(ta$est_pop[drop])), ' U5, ',
    round(sum(as.numeric(st_area(ta[drop, ]))) / 1e4, 1), ' ha)')
ta <- ta[!drop, ]
ta$district <- mp$district[ta$place]; ta$place_id <- mp$place_id[ta$place]; ta$place_u5 <- mp$est_pop[ta$place]
inb <- st_intersects(ta, mb)
ta$n_bldg  <- lengths(inb)
ta$ha_name <- vapply(seq_len(nrow(ta)), function(k) { h <- mb$ha_name[inb[[k]]]; if (length(h)) names(sort(table(h), decreasing = TRUE))[1] else mp$ha_name[ta$place[k]] }, '')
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

say('Target areas: ', nrow(ta), ' (was ', nrow(old), '); U5 total ', round(sum(ta$est_pop)), ' (was ', round(sum(old$est_pop)), ')')
q <- function(x) round(quantile(x, c(0, .1, .25, .5, .75, .9, 1)), 1)
print(rbind(`50 m cells` = q(ta$n_cells), `area (ha)` = q(ta$area_m2 / 1e4), `U5` = q(ta$est_pop), `length (m)` = q(ta$len_m), `width (m)` = q(ta$width_m)))
cat('U5 < 10:', sum(ta$est_pop < MIN_U5), '; U5 > 100:', sum(ta$est_pop > MAX_U5), '; in more than one part:', sum(ta$parts > 1), '\n')

# clean shapes one by one: valid polygons only, in metres and again in lat/lon
# (reprojection rounding can re-create tiny self-intersections); never empty
clean_one <- function(g) {
  v <- suppressWarnings(st_collection_extract(st_make_valid(g), 'POLYGON'))
  v <- if (length(v)) st_union(v) else st_union(st_buffer(g, 0))
  if (st_is_empty(v) || !st_is_valid(v)) v <- st_union(st_buffer(st_make_valid(g), 0))
  st_cast(v, 'MULTIPOLYGON')
}
clean <- function(geo) do.call(c, lapply(seq_along(geo), function(k) clean_one(geo[k])))
st_geometry(ta) <- clean(st_geometry(ta))
ta4 <- st_transform(ta, 4326)
st_geometry(ta4) <- clean(st_geometry(ta4))
bad <- st_is_empty(ta4) | !st_is_valid(ta4)
if (any(bad)) stop('Target areas with empty or invalid shapes: ', paste(ta4$tgt_id[bad], collapse = ', '))
st_write(ta4, gp, 'target_areas', quiet = TRUE, delete_layer = TRUE)
sd <- file.path(tempdir(), 'shp'); dir.create(sd, showWarnings = FALSE)
st_write(lwgeom::st_force_polygon_cw(ta4), file.path(sd, sprintf('mopup_target_areas_%s.shp', DAY)), quiet = TRUE, delete_layer = TRUE,
         layer_options = 'ENCODING=UTF-8')   # .cpg file; outer rings clockwise as the shapefile spec wants
zf <- normalizePath(file.path(dir, sprintf('mopup_target_areas_%s.zip', DAY)), mustWork = FALSE); unlink(zf)
zip::zip(zf, list.files(sd, full.names = TRUE), mode = 'cherry-pick')
fwrite(st_drop_geometry(ta4), file.path(dir, sprintf('mopup_target_areas_%s.csv', DAY)))
say('Done')
