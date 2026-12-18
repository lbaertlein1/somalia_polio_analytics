# Target-area scheme builders (stage 3). Sourced after ta_eval_helpers.R.
# Rules for every scheme:
#   - every building (centre in the health area) is in exactly one target area; empty land mostly excluded
#   - settlements = buildings within 50 m of each other, outlined as buildings + 25 m margin, clipped to the health area
#   - settlement with <= SMALL_SET buildings (incl. isolated buildings) = one target area
#   - larger settlements: the scheme's method inside the outline; then small pieces absorbed into the neighbour
#     sharing the longest border (non-small neighbours first)
#   - max extent ~300 m for building clusters (split until the bounding-box diagonal is <= 300 m)
suppressMessages(library(lwgeom))
# parts of `type` ("POLYGON" / "LINESTRING") from any geometry mix, returned as single-part geometries
ext <- function(x, type) {
  x <- st_geometry(x); x <- x[!st_is_empty(x)]; if (!length(x)) return(x)
  t <- as.character(st_geometry_type(x)); mt <- paste0("MULTI", type); parts <- list()
  if (any(t == type)) parts[[1]] <- x[t == type]
  if (any(t == mt)) parts[[2]] <- st_cast(x[t == mt], type)
  if (any(t == "GEOMETRYCOLLECTION")) { g <- suppressWarnings(st_collection_extract(x[t == "GEOMETRYCOLLECTION"], type))
    if (length(g)) { tg <- as.character(st_geometry_type(g)); parts[[3]] <- c(g[tg == type], if (any(tg == mt)) st_cast(g[tg == mt], type)) } }
  parts <- parts[!vapply(parts, is.null, TRUE)]
  if (!length(parts)) return(x[0])
  do.call(c, parts)
}
# same for an sf (keeps columns): rows of `type` / MULTI`type`, geometry collections reduced to their `type` parts
ext_sf <- function(x, type) {
  x <- x[!st_is_empty(x), ]; if (!nrow(x)) return(x)
  t <- as.character(st_geometry_type(x))
  if (any(t == "GEOMETRYCOLLECTION")) { x <- suppressWarnings(st_collection_extract(x, type)); t <- as.character(st_geometry_type(x)) }
  x[t %in% c(type, paste0("MULTI", type)), ]
}

SMALL_SET <- 40; MARGIN <- 25; MAX_EXTENT <- 300; MIN_BLD <- 5

ha_buildings <- function(hp) {
  wkt <- st_as_text(st_transform(st_as_sfc(st_bbox(hp)), 4326))
  b <- st_read(TA_FOOTPRINTS, layer = "predictions", fid_column_name = "fid", quiet = TRUE, wkt_filter = wkt) %>% select(fid) %>%
    st_make_valid() %>% st_transform(TA_UTM)
  cen <- st_centroid(st_geometry(b)); keep <- lengths(st_intersects(cen, hp)) > 0
  b <- b[keep, ]; b$cx <- st_coordinates(cen[keep])[, 1]; b$cy <- st_coordinates(cen[keep])[, 2]; b
}

settlements <- function(b, hp) {
  ol <- st_cast(st_union(st_buffer(st_geometry(b), MARGIN, nQuadSegs = 4)), "POLYGON")
  ol <- ext(st_intersection(ol, hp), "POLYGON"); ol <- st_cast(st_sf(geometry = ol), "MULTIPOLYGON", warn = FALSE) |> st_cast("POLYGON", warn = FALSE)
  cen <- st_as_sf(data.frame(x = b$cx, y = b$cy), coords = c("x", "y"), crs = TA_UTM)
  i <- st_intersects(cen, ol); b$set <- vapply(i, function(k) if (length(k)) k[1] else NA_integer_, 1L)
  stopifnot("building centre outside all settlement outlines" = !anyNA(b$set))
  ol$n <- tabulate(b$set, nbins = nrow(ol)); idx <- which(ol$n > 0); ol <- ol[idx, ]; b$set <- match(b$set, idx)
  list(b = b, ol = ol)
}

# merge small pieces into the neighbour with the longest shared border (non-small first); returns dissolved sf
absorb <- function(x, small) {
  n <- nrow(x); owner <- seq_len(n); find <- function(i) { while (owner[i] != i) i <- owner[i]; i }
  nbl <- st_intersects(x); bd <- st_boundary(st_geometry(x))
  for (i in order(as.numeric(st_area(x)))[small[order(as.numeric(st_area(x)))]]) {
    nb <- setdiff(nbl[[i]], i); if (!length(nb)) next
    L <- vapply(nb, function(k) { z <- st_intersection(bd[i], bd[k]); if (length(z)) sum(as.numeric(st_length(z))) else 0 }, 1)
    own <- vapply(nb, find, 1L); ok <- own != find(i); if (!any(ok & L > 0)) next
    tl <- tapply(L[ok & L > 0], own[ok & L > 0], sum); big <- !small[as.integer(names(tl))]
    pick <- if (any(big)) names(tl)[big][which.max(tl[big])] else names(tl)[which.max(tl)]
    owner[find(i)] <- as.integer(pick)
  }
  x$own <- vapply(seq_len(n), find, 1L)
  x %>% group_by(own) %>% summarise(geometry = st_union(geometry), .groups = "drop") %>% select(-own)
}

count_bld <- function(cells, b) {
  cen <- st_as_sf(data.frame(x = b$cx, y = b$cy), coords = c("x", "y"), crs = TA_UTM); tabulate(unlist(st_intersects(cen, cells)), nbins = nrow(cells))
}

# street direction sums for an area: length-weighted, perpendicular streets count as the same direction (4-theta)
# returns c(S, C, W): angle = atan2(S, C) / 4, W = street length (m)
street_dir <- function(area, segs_all) {
  s <- st_geometry(segs_all)[lengths(st_intersects(st_geometry(segs_all), area)) > 0]
  if (!length(s)) return(c(0, 0, 0))
  s <- ext(st_intersection(s, area), "LINESTRING")
  if (!length(s)) return(c(0, 0, 0))
  s <- st_cast(s, "LINESTRING", warn = FALSE)
  xy <- st_coordinates(st_segmentize(s, 5)); id <- xy[, ncol(xy)]; same <- id[-1] == id[-nrow(xy)]
  dx <- diff(xy[, 1])[same]; dy <- diff(xy[, 2])[same]; w <- sqrt(dx^2 + dy^2); th <- atan2(dy, dx)
  c(sum(w * sin(4 * th)), sum(w * cos(4 * th)), sum(w))
}
rot <- function(g, a, c0) { R <- matrix(c(cos(a), -sin(a), sin(a), cos(a)), 2, 2); st_set_crs((st_set_crs(g, NA) - c0) * R + c0, TA_UTM) }
ZONE <- 300; ZONE_TOL <- 10 * pi / 180; ZONE_MIN_STREET <- 100

# grid zones: 300 m tiles, each with its local street direction; adjacent tiles within 10 degrees are joined into one zone
grid_zones <- function(ol1, segs_all) {
  tl <- st_make_grid(ol1, cellsize = ZONE); tl <- tl[lengths(st_intersects(tl, st_geometry(ol1))) > 0]
  d <- t(vapply(seq_along(tl), function(i) street_dir(tl[i], segs_all), numeric(3)))
  ang <- ifelse(d[, 3] >= ZONE_MIN_STREET, atan2(d[, 1], d[, 2]) / 4, NA)
  if (all(is.na(ang))) { tot <- colSums(d); ang[] <- if (tot[3] > 0) atan2(tot[1], tot[2]) / 4 else 0; d[, 3] <- 0 }
  cen <- st_centroid(tl); miss <- which(is.na(ang)); have <- which(!is.na(ang))
  if (length(miss)) ang[miss] <- ang[have][st_nearest_feature(cen[miss], cen[have])]
  adj <- st_relate(tl, pattern = "F***1****"); e <- do.call(rbind, lapply(seq_along(adj), function(i) if (length(adj[[i]])) cbind(i, adj[[i]])))
  diffang <- function(x, y) abs(((x - y) + pi / 4) %% (pi / 2) - pi / 4)
  g <- igraph::make_empty_graph(length(tl), directed = FALSE)
  if (!is.null(e)) { e <- e[e[, 1] < e[, 2] & diffang(ang[e[, 1]], ang[e[, 2]]) < ZONE_TOL, , drop = FALSE]; if (nrow(e)) g <- igraph::add_edges(g, t(e)) }
  z <- igraph::components(g)$membership
  w <- pmax(d[, 3], 1); S <- tapply(w * sin(4 * ang), z, sum); C <- tapply(w * cos(4 * ang), z, sum)
  zs <- lapply(sort(unique(z)), function(k) list(poly = st_union(tl[z == k]), a = atan2(S[[as.character(k)]], C[[as.character(k)]]) / 4))
  zs
}

grid_cells <- function(ol1, cs, b1, segs_all) brick_cells(ol1, cs, b1, segs_all, stagger = FALSE)   # square grid, rows on the main streets

# cells from a building -> group assignment: Voronoi of building centres, dissolved by group, clipped to the outline
seed_cells <- function(ol1, b1, grp, small_bld = MIN_BLD) {
  pts <- st_as_sf(data.frame(x = b1$cx + runif(nrow(b1), -1e-3, 1e-3), y = b1$cy + runif(nrow(b1), -1e-3, 1e-3), grp = grp), coords = c("x", "y"), crs = TA_UTM)
  if (nrow(pts) < 3) return(st_sf(geometry = st_geometry(ol1)))
  v <- ext(st_voronoi(st_union(st_geometry(pts)), envelope = st_as_sfc(st_bbox(st_buffer(ol1, 50)))), "POLYGON")
  v <- st_sf(geometry = v); j <- st_intersects(pts, v); v$grp <- NA_character_; v$grp[vapply(j, function(k) k[1], 1L)] <- as.character(pts$grp)
  x <- v[!is.na(v$grp), ] %>% group_by(grp) %>% summarise(geometry = st_union(geometry), .groups = "drop")
  x <- ext_sf(st_intersection(x, st_geometry(ol1)), "POLYGON"); x <- st_cast(x, "MULTIPOLYGON", warn = FALSE) |> st_cast("POLYGON", warn = FALSE)
  nb <- count_bld(x, b1); absorb(x, nb < small_bld)
}

kclust <- function(xy, target) {   # k-means to ~target buildings per cluster, split until extent <= MAX_EXTENT
  n <- nrow(xy); k <- max(1, round(n / target)); g <- if (k == 1 || n <= k) rep(1L, n) else kmeans(xy, k, nstart = 3, iter.max = 50)$cluster
  repeat {
    ext <- tapply(seq_len(n), g, function(i) sqrt(diff(range(xy[i, 1]))^2 + diff(range(xy[i, 2]))^2))
    big <- as.integer(names(ext)[ext > MAX_EXTENT & table(g)[names(ext)] >= 2]); if (!length(big)) break
    for (c0 in big) { i <- which(g == c0); g[i] <- ifelse(kmeans(xy[i, , drop = FALSE], 2, nstart = 2)$cluster == 1, c0, max(g) + 1L) }
  }
  g
}

cluster_cells <- function(ol1, b1, target) seed_cells(ol1, b1, kclust(cbind(b1$cx, b1$cy), target), small_bld = min(MIN_BLD, ceiling(target / 2)))

# plain north-south square grid, fixed origin (multiples of cs), not aligned to streets
ngrid_cells <- function(ol1, cs, b1) {
  bb <- st_bbox(ol1); g <- st_make_grid(ol1, cellsize = cs, offset = floor(c(bb[1], bb[2]) / cs) * cs, square = TRUE)
  x <- ext(st_intersection(g[lengths(st_intersects(g, st_geometry(ol1))) > 0], st_geometry(ol1)), "POLYGON")
  x <- st_sf(geometry = x); nb <- count_bld(x, b1); absorb(x, as.numeric(st_area(x)) < 0.75 * cs^2 | nb == 0)
}

# build one scheme for one health area: method = "grid" | "cluster"; par = cell size (m) / target buildings
build_scheme <- function(S, hp, method, par, segs_all = NULL) {
  if (!is.null(segs_all)) segs_all <- segs_all[lengths(st_intersects(st_geometry(segs_all), st_buffer(st_as_sfc(st_bbox(hp)), 200))) > 0, ]   # streets near this health area only
  out <- list(S$ol[S$ol$n <= SMALL_SET, "geometry"])
  for (k in which(S$ol$n > SMALL_SET)) {
    ol1 <- S$ol[k, ]; b1 <- S$b[S$b$set == k, ]
    out[[length(out) + 1]] <- switch(method, grid = grid_cells(ol1, par, b1, segs_all), ngrid = ngrid_cells(ol1, par, b1), cluster = cluster_cells(ol1, b1, par), block = block_cells(ol1, b1, segs_all), stretch = block_cells(ol1, b1, segs_all, target = par), brick = brick_cells(ol1, par, b1, segs_all))[, "geometry"]
  }
  x <- do.call(rbind, out); x <- st_cast(st_make_valid(x), "MULTIPOLYGON", warn = FALSE)
  x$buildings <- count_bld(x, S$b); x$area_ha <- round(as.numeric(st_area(x)) / 1e4, 3); x
}


# street / cross-street blocks: blocks are cut from OSM streets; in each regular block the long axis is the main street.
# End strips (END_DEPTH m) go to the cross-street area of the cross street they face; the rest of the block is split
# down its centre line and each half goes to the street area of the main street it faces. Pieces facing the same
# street stretch (junction to junction) from both sides are joined. Irregular or very large blocks and land not
# enclosed by OSM streets get the street-aligned grid (BLOCK_FALLBACK m).
END_DEPTH <- 20; BLOCK_FALLBACK <- 60
block_cells <- function(ol1, b1, segs_all, target = NULL) {
  zone <- st_buffer(st_geometry(ol1), 50)
  s <- st_geometry(segs_all)[lengths(st_intersects(st_geometry(segs_all), zone)) > 0]
  pieces <- NULL; covered <- NULL
  if (length(s) >= 3) {
    net <- st_cast(st_line_merge(st_union(s)), "LINESTRING", warn = FALSE)
    blk <- ext(st_polygonize(st_union(net)), "POLYGON")
    blk <- st_cast(st_sf(geometry = blk), "MULTIPOLYGON", warn = FALSE) |> st_cast("POLYGON", warn = FALSE)
    blk <- blk[lengths(st_intersects(blk, st_geometry(ol1))) > 0, ]
    out <- list(); ok_blk <- logical(nrow(blk))
    for (i in seq_len(nrow(blk))) {
      bp <- st_geometry(blk)[i]; mr <- st_minimum_rotated_rectangle(bp); xy <- st_coordinates(mr)[1:4, 1:2]
      e1 <- xy[2, ] - xy[1, ]; e2 <- xy[3, ] - xy[2, ]; if (sqrt(sum(e1^2)) < sqrt(sum(e2^2))) { t0 <- e1; e1 <- e2; e2 <- t0 }
      L <- sqrt(sum(e1^2)); W <- sqrt(sum(e2^2)); u <- e1 / L; v <- e2 / W; c0 <- colMeans(xy)
      if (as.numeric(st_area(bp)) / (L * W) < 0.75 || W < 25 || W > 150 || L > 400) next
      ok_blk[i] <- TRUE
      box <- function(u0, u1, v0, v1) st_polygon(list(rbind(c0 + u * u0 + v * v0, c0 + u * u1 + v * v0, c0 + u * u1 + v * v1, c0 + u * u0 + v * v1, c0 + u * u0 + v * v0)))
      Lh <- L / 2; Wh <- W / 2; g <- 10; D <- if (L >= 2 * END_DEPTH + 20) END_DEPTH else 0
      parts <- list(list(box(-Lh + D, Lh - D, 0, Wh + g), c0 + v * Wh), list(box(-Lh + D, Lh - D, -Wh - g, 0), c0 - v * Wh))
      if (D > 0) parts <- c(parts, list(list(box(-Lh - g, -Lh + D, -Wh - g, Wh + g), c0 - u * Lh), list(box(Lh - D, Lh + g, -Wh - g, Wh + g), c0 + u * Lh)))
      for (p in parts) {
        z <- st_intersection(bp, st_sfc(p[[1]], crs = TA_UTM)); if (!length(z) || st_is_empty(z)) next
        out[[length(out) + 1]] <- st_sf(key = st_nearest_feature(st_sfc(st_point(p[[2]]), crs = TA_UTM), net), geometry = z)
      }
    }
    if (length(out)) {
      pieces <- do.call(rbind, out) %>% group_by(key) %>% summarise(geometry = st_union(geometry), .groups = "drop")
      if (!is.null(target)) pieces <- size_stretches(pieces, net, b1, target)
      pieces <- pieces %>% select(-key)
      covered <- st_union(st_geometry(blk)[ok_blk])
    }
  }
  rest <- if (is.null(covered)) st_geometry(ol1) else st_difference(st_geometry(ol1), covered)
  cells <- if (!is.null(pieces)) {
    z <- ext_sf(st_intersection(pieces, st_geometry(ol1)), "POLYGON")
    st_cast(z, "MULTIPOLYGON", warn = FALSE) |> st_cast("POLYGON", warn = FALSE)
  } else NULL
  rest <- ext(rest, "POLYGON")
  if (length(rest) && sum(as.numeric(st_area(rest))) > 1) {
    cen <- st_as_sf(data.frame(x = b1$cx, y = b1$cy), coords = c("x", "y"), crs = TA_UTM)
    rs <- st_cast(st_sf(geometry = rest), "MULTIPOLYGON", warn = FALSE) |> st_cast("POLYGON", warn = FALSE)
    inr <- lengths(st_intersects(cen, rs)) > 0
    if (any(inr)) {
      for (k in which(lengths(st_intersects(rs, cen[inr, ])) > 0)) {
        bk <- b1[lengths(st_intersects(cen, rs[k, ])) > 0, ]
        gk <- grid_cells(rs[k, ], BLOCK_FALLBACK, bk, segs_all)
        cells <- if (is.null(cells)) gk else rbind(cells[, "geometry"], gk[, "geometry"])
      }
    }
  }
  nb <- count_bld(cells, b1); cells <- cells[nb > 0 | as.numeric(st_area(cells)) > 200, ]; nb <- count_bld(cells, b1)
  absorb(cells, nb < MIN_BLD)
}

# square cells (bw m) rotated to the local street direction (per zone); rows run along the main streets (the direction
# with more street length in the zone) and are shifted so those streets run down the middle of a row.
# stagger = TRUE: alternate rows offset by half a cell (brick bond); FALSE: plain square grid.
zone_street_xy <- function(zp, segs_all) {   # 5 m street pieces inside a zone: midpoints + angle + length
  s <- st_geometry(segs_all)[lengths(st_intersects(st_geometry(segs_all), zp)) > 0]
  if (!length(s)) return(NULL)
  s <- ext(st_intersection(s, zp), "LINESTRING"); if (!length(s)) return(NULL)
  xy <- st_coordinates(st_segmentize(st_cast(s, "LINESTRING", warn = FALSE), 5)); id <- xy[, ncol(xy)]; k <- which(id[-1] == id[-nrow(xy)])
  data.frame(x = (xy[k, 1] + xy[k + 1, 1]) / 2, y = (xy[k, 2] + xy[k + 1, 2]) / 2, th = atan2(xy[k + 1, 2] - xy[k, 2], xy[k + 1, 1] - xy[k, 1]),
             w = sqrt((xy[k + 1, 1] - xy[k, 1])^2 + (xy[k + 1, 2] - xy[k, 2])^2))
}
brick_cells <- function(ol1, bw, b1, segs_all, stagger = TRUE) {
  bl <- bw; pieces <- list()
  for (zn in grid_zones(ol1, segs_all)) {
    zp <- st_intersection(zn$poly, st_geometry(ol1)); if (!length(zp) || all(st_is_empty(zp))) next
    c0 <- st_coordinates(st_centroid(zp))[1, 1:2]; a <- zn$a; sx <- zone_street_xy(zp, segs_all); yoff <- 0
    if (!is.null(sx)) {
      d <- ((sx$th - a) %% pi); along_x <- pmin(d, pi - d) < pi / 8; along_y <- abs(d - pi / 2) < pi / 8
      if (sum(sx$w[along_y]) > sum(sx$w[along_x])) { a <- a + pi / 2; along_x <- along_y }
      if (sum(sx$w[along_x]) > 0) {   # row centres on the main streets: circular mean of street y (rotated frame) modulo bw
        R <- matrix(c(cos(-a), -sin(-a), sin(-a), cos(-a)), 2, 2); yr <- (cbind(sx$x, sx$y)[along_x, , drop = FALSE] - rep(c0, each = sum(along_x))) %*% R
        ph <- 2 * pi * yr[, 2] / bw; ww <- sx$w[along_x]; yoff <- bw / (2 * pi) * atan2(sum(ww * sin(ph)), sum(ww * cos(ph))) - bw / 2
      }
    }
    zr <- rot(zp, -a, c0); bb <- st_bbox(zr) - rep(c0, 2)
    rows <- seq(floor((bb[2] - yoff) / bw) - 1, ceiling((bb[4] - yoff) / bw) + 1)
    br <- list()
    for (r in rows) {
      y0 <- yoff + r * bw; xs <- if (stagger) (r %% 2) * bl / 2 else 0
      for (cc in seq(floor((bb[1] - xs) / bl) - 1, ceiling((bb[3] - xs) / bl) + 1)) {
        x0 <- xs + cc * bl; br[[length(br) + 1]] <- st_polygon(list(rbind(c(x0, y0), c(x0 + bl, y0), c(x0 + bl, y0 + bw), c(x0, y0 + bw), c(x0, y0)) + rep(c0, each = 5)))
      }
    }
    g <- rot(st_sfc(br, crs = TA_UTM), a, c0)
    x <- ext(st_intersection(g[lengths(st_intersects(g, zp)) > 0], zp), "POLYGON"); if (length(x)) pieces[[length(pieces) + 1]] <- x
  }
  x <- st_cast(st_sf(geometry = do.call(c, pieces)), "MULTIPOLYGON", warn = FALSE) |> st_cast("POLYGON", warn = FALSE)
  nb <- count_bld(x, b1); absorb(x, as.numeric(st_area(x)) < 0.75 * bw * bl | nb == 0)
}

# street-stretch clusters: size the street / cross-street pieces by building count. Stretches with > 1.5 x target
# buildings are cut across the street into equal-count parts; stretches with < 0.5 x target join a touching stretch
# of the same street (shared junction, within 20 degrees).
size_stretches <- function(pieces, net, b1, target) {
  cen <- st_as_sf(data.frame(x = b1$cx, y = b1$cy), coords = c("x", "y"), crs = TA_UTM)
  ends <- lapply(seq_along(net), function(k) { xy <- st_coordinates(net[k])[, 1:2]; rbind(xy[1, ], xy[nrow(xy), ]) })
  out <- list()
  for (i in seq_len(nrow(pieces))) {
    pg <- st_geometry(pieces)[i]; inb <- which(lengths(st_intersects(cen, pg)) > 0); n <- length(inb); k <- round(n / target)
    if (n <= 1.5 * target || k < 2) { out[[length(out) + 1]] <- st_sf(key = pieces$key[i], geometry = pg); next }
    e <- ends[[pieces$key[i]]]; d <- e[2, ] - e[1, ]; d <- d / sqrt(sum(d^2)); nv <- c(-d[2], d[1])
    t <- sort(((cbind(b1$cx[inb], b1$cy[inb]) - rep(e[1, ], each = n)) %*% d)[, 1])
    cuts <- c(-1e5, sapply(1:(k - 1), function(j) { q <- floor(j * n / k); (t[q] + t[q + 1]) / 2 }), 1e5)
    for (j in 1:k) {
      st <- st_polygon(list(rbind(e[1, ] + d * cuts[j] - nv * 1e4, e[1, ] + d * cuts[j + 1] - nv * 1e4, e[1, ] + d * cuts[j + 1] + nv * 1e4,
                                  e[1, ] + d * cuts[j] + nv * 1e4, e[1, ] + d * cuts[j] - nv * 1e4)))
      z <- st_intersection(pg, st_sfc(st, crs = TA_UTM)); if (length(z) && !st_is_empty(z)) out[[length(out) + 1]] <- st_sf(key = pieces$key[i], geometry = z)
    }
  }
  x <- do.call(rbind, out); x$nb <- count_bld(x, b1)
  ang <- vapply(x$key, function(k) { e <- ends[[k]]; atan2(e[2, 2] - e[1, 2], e[2, 1] - e[1, 1]) }, 1)
  owner <- seq_len(nrow(x)); find <- function(i) { while (owner[i] != i) i <- owner[i]; i }
  adj <- st_relate(x, pattern = "F***1****")
  for (i in order(x$nb)) {
    if (x$nb[i] >= 0.5 * target) next
    nb <- adj[[i]]; if (!length(nb)) next
    ok <- vapply(nb, function(j) { a <- abs(((ang[i] - ang[j]) + pi / 2) %% pi - pi / 2) < pi / 9
      sh <- any(as.matrix(dist(rbind(ends[[x$key[i]]], ends[[x$key[j]]])))[1:2, 3:4] < 1); a && sh && find(j) != find(i) }, TRUE)
    if (!any(ok)) next
    tot <- vapply(nb[ok], function(j) sum(x$nb[vapply(seq_len(nrow(x)), find, 1L) == find(j)]), 1)
    if (min(tot) + x$nb[i] > 1.5 * target) next
    owner[find(i)] <- find(nb[ok][which.min(tot)])
  }
  x$own <- vapply(seq_len(nrow(x)), find, 1L)
  x %>% group_by(own) %>% summarise(key = first(key), geometry = st_union(geometry), .groups = "drop") %>% select(key, geometry)
}
