# =============================================================================
# One clean-up for every boundary the app stores (scope, health areas, team
# areas), run on the server each time a boundary comes back from the browser.
#
# clean_boundaries() cuts all outlines and the outer edge (the "canvas" the
# areas must fill) into one shared set of lines, builds the pieces between
# those lines, and gives every piece to exactly one area. So areas cannot
# overlap, leave gaps or reach outside the canvas, and neighbours share exactly
# the same border points (which Refine needs to move a border as one).
#
# Which area gets a piece:
#   - covered by one area: that area
#   - gap, overlap, thin spike or small detached part: the neighbour sharing the
#     longest border with it (large gaps between several areas are split between
#     them, each part going to the nearest)
#   - ground across a river without a bridge (`river`): the neighbour on that bank
#   - a detached part larger than `stray_max` of its area is kept and reported
# The part holding the area's own site is always kept.
#
# Works in local UTM metres on a 1 cm grid. Names in `scattered` may be in
# several parts (Inaccessible, Unpopulated, Out of Scope).
# =============================================================================

.be_polys <- function(g) {
  g <- sf::st_make_valid(g); g <- g[!sf::st_is_empty(g)]
  if (!length(g)) return(sf::st_sfc())
  g <- g[sf::st_dimension(g) == 2]; if (!length(g)) return(sf::st_sfc())
  g <- sf::st_collection_extract(g, 'POLYGON')
  g <- sf::st_cast(sf::st_cast(g, 'MULTIPOLYGON', warn = FALSE), 'POLYGON', warn = FALSE)
  g[as.numeric(sf::st_area(g)) > 0]
}
.be_lines <- function(g) sf::st_collection_extract(g, 'LINESTRING')
.be_area  <- function(g) if (length(g)) sum(as.numeric(sf::st_area(g))) else 0
.be_union <- function(g) if (length(g)) sf::st_union(g) else sf::st_sfc(sf::st_polygon())

# Connected groups of 1..n given pairs (i, j)
.be_groups <- function(n, i, j) {
  lab <- seq_len(n); if (!length(i)) return(lab)
  repeat {
    old <- lab; m <- pmin(lab[i], lab[j]); d <- c(i, j); v <- c(m, m); o <- order(d, v); f <- o[!duplicated(d[o])]
    lab[d[f]] <- pmin(lab[d[f]], v[f]); lab <- lab[lab]
    if (all(lab == old)) return(lab)
  }
}

# Pieces between all lines, and the borders (length) that pairs of pieces share
.be_faces <- function(lines, canvas) {
  # Round to 1 cm and cut where lines cross; rounding can make new crossings, so
  # a few times. The last cut is not rounded again, or pieces would go missing.
  # (st_union() only cuts lines that are separate features, hence the casts.)
  one <- function(g) sf::st_cast(sf::st_cast(g, 'MULTILINESTRING', warn = FALSE), 'LINESTRING', warn = FALSE)
  net <- one(lines)
  for (i in 1:3) net <- one(sf::st_set_precision(sf::st_union(sf::st_set_precision(net, 100)), 0))
  net <- sf::st_union(net)
  f <- sf::st_collection_extract(sf::st_polygonize(net), 'POLYGON')
  f <- f[lengths(sf::st_intersects(sf::st_point_on_surface(f), canvas)) > 0]
  xy <- sf::st_coordinates(f); n <- nrow(xy); a <- seq_len(n - 1); b <- a + 1L
  same <- xy[a, 'L1'] == xy[b, 'L1'] & xy[a, 'L2'] == xy[b, 'L2']; a <- a[same]; b <- b[same]
  p <- paste(round(xy[, 'X'] * 1e4), round(xy[, 'Y'] * 1e4))
  key <- ifelse(p[a] < p[b], paste(p[a], p[b]), paste(p[b], p[a]))
  len <- sqrt((xy[a, 'X'] - xy[b, 'X'])^2 + (xy[a, 'Y'] - xy[b, 'Y'])^2); face <- as.integer(xy[a, 'L2'])
  first <- match(key, key); second <- which(first != seq_along(key))
  pair <- data.frame(i = face[first[second]], j = face[second], len = len[second],
                     x = (xy[a, 'X'][second] + xy[b, 'X'][second]) / 2, y = (xy[a, 'Y'][second] + xy[b, 'Y'][second]) / 2)
  list(f = f, area = as.numeric(sf::st_area(f)), pair = pair[pair$i != pair$j, ])
}

# Thin strips (narrower than about 2 * w) sticking out of an area
.be_spikes <- function(g, min_m2 = 20) {
  a <- .be_area(g); if (a == 0) return(sf::st_sfc())
  w <- max(2, min(15, 0.005 * sqrt(a)))
  op <- sf::st_buffer(sf::st_buffer(g, -w, joinStyle = 'MITRE', mitreLimit = 3), w, joinStyle = 'MITRE', mitreLimit = 3)
  s <- .be_polys(sf::st_difference(g, op)); s[as.numeric(sf::st_area(s)) > min_m2]
}

# Zero-width spikes: an outline that runs out along a line and comes straight
# back (often along a neighbour's border). They have no area, so the area-based
# clean-up above can't see them, but GIS software draws them as long lines
# leaving the area. A point is a spike tip when the outline reverses there and
# the next point lies within `tol` metres of the line it came in on. Tips are
# dropped (repeatedly, so long spikes made of several points go too); no other
# point moves, so neighbours still share exactly the same border points.
# p: ring as a coordinate matrix (first row = last row), planar metres.
.be_despike_ring <- function(p, tol = 0.5) {
  p <- unname(p[-nrow(p), 1:2, drop = FALSE])
  repeat {
    n <- nrow(p); if (n < 3) return(NULL)
    prev <- c(n, seq_len(n - 1))
    d <- rowSums(abs(p - p[prev, , drop = FALSE])) > 0            # drop repeated points
    if (!all(d)) { p <- p[d, , drop = FALSE]; next }
    u <- p - p[prev, , drop = FALSE]; v <- p[c(2:n, 1), , drop = FALSE] - p
    tip <- rowSums(u * v) < 0 & abs(u[, 1] * v[, 2] - u[, 2] * v[, 1]) / sqrt(rowSums(u^2)) < tol
    if (!any(tip)) break
    one <- tip & !tip[prev]; if (!any(one)) one <- seq_len(n) == which(tip)[1]  # not two neighbours at once
    p <- p[!one, , drop = FALSE]
  }
  if (nrow(p) < 3) return(NULL)
  rbind(p, p[1, ])
}

# .be_despike_ring() on every ring of a planar sfc; returns MULTIPOLYGONs, and
# repairs any shape the removal left touching itself.
.be_despike <- function(g, tol = 0.5) {
  crs <- sf::st_crs(g)
  out <- lapply(g, function(x) {
    polys <- if (inherits(x, 'POLYGON')) list(unclass(x)) else if (inherits(x, 'MULTIPOLYGON')) unclass(x) else return(sf::st_multipolygon())
    polys <- lapply(polys, function(rings) {
      r <- lapply(rings, .be_despike_ring, tol = tol)
      if (!length(r) || is.null(r[[1]])) return(NULL)
      r[!vapply(r, is.null, logical(1))]
    })
    polys <- Filter(Negate(is.null), polys)
    if (length(polys)) sf::st_multipolygon(polys) else sf::st_multipolygon()
  })
  g <- sf::st_sfc(out, crs = crs)
  bad <- which(!sf::st_is_empty(g) & !(sf::st_is_valid(g) %in% TRUE))
  for (i in bad) { f <- .be_union(.be_polys(g[i])); g[i] <- if (inherits(f[[1]], 'POLYGON')) sf::st_multipolygon(list(unclass(f[[1]]))) else f[[1]] }
  g
}

#' Zero-width spikes removed from any sf/sfc of polygons (any CRS; the work is
#' done in local UTM metres). Attributes and CRS are kept. Used on exports, so
#' stored maps drawn before this clean-up existed come out without spikes.
#' tol = 3 m here (older maps have spikes whose two legs are up to a few metres
#' apart; nothing that narrow is a real part of an area). Inside
#' clean_boundaries() it stays 0.5 m, which removes all its own spikes without
#' opening gaps between neighbours.
despike_polygons <- function(x, tol = 3) {
  if (is.null(x) || !length(sf::st_geometry(x))) return(x)
  old_s2 <- suppressMessages(sf::sf_use_s2(FALSE)); on.exit(suppressMessages(sf::sf_use_s2(old_s2)))
  g <- sf::st_geometry(x); crs0 <- sf::st_crs(g)
  ctr <- colMeans(matrix(sf::st_bbox(sf::st_transform(g, 4326)), 2, byrow = TRUE))
  utm <- (if (ctr[2] < 0) 32700L else 32600L) + as.integer(floor((ctr[1] + 180) / 6) + 1)
  g <- sf::st_transform(.be_despike(sf::st_transform(g, utm), tol), crs0)
  if (inherits(x, 'sf')) { sf::st_geometry(x) <- g; x } else g
}

#' x: sf with one row per area; canvas: sf/sfc the areas must fill;
#' river: optional, from river_for() (helpers/rivers.R).
#' sites: optional sf points with column `name` = the area they belong to.
#' Returns x's areas cleaned (EPSG:4326, same order), with attr "report":
#' list(moved_m2, kept_parts, river_parts, sites_outside).
clean_boundaries <- function(x, canvas, name_col = 'dfa_name', sites = NULL,
                             scattered = c('Inaccessible', 'Unpopulated', 'Out of Scope', 'Out of scope'), stray_max = 0.10, river = NULL) {
  old_s2 <- suppressMessages(sf::sf_use_s2(FALSE)); on.exit(suppressMessages(sf::sf_use_s2(old_s2)))
  suppressWarnings(suppressMessages({
    ctr <- colMeans(matrix(sf::st_bbox(sf::st_transform(canvas, 4326)), 2, byrow = TRUE))
    crs <- (if (ctr[2] < 0) 32700L else 32600L) + as.integer(floor((ctr[1] + 180) / 6) + 1)
    utm <- function(g) { g <- sf::st_geometry(sf::st_transform(g, crs)); sf::st_crs(g) <- NA_crs_; g }
    nm <- unique(as.character(x[[name_col]]))
    areas <- lapply(nm, function(n) .be_union(.be_polys(utm(x[as.character(x[[name_col]]) == n, ]))))
    out <- .be_union(.be_polys(utm(canvas)))
    pts <- if (!is.null(sites) && nrow(sites)) { k <- match(as.character(sites$name), nm); list(g = utm(sites)[!is.na(k)], k = k[!is.na(k)]) }
    rv <- if (!is.null(river)) { l <- sf::st_intersection(sf::st_union(utm(river$lines)), out); l <- l[!sf::st_is_empty(l)]
      if (length(l)) { open <- utm(river$crossings); list(g = l, depth = river$depth, shut = if (length(open)) sf::st_difference(l, sf::st_union(sf::st_buffer(open, RIVER_GAP_M))) else l) } }
    res <- .be_assign(areas, out, nm, pts, scattered, stray_max, split = TRUE, rv = rv)
    if (length(res$extra)) res <- .be_assign(res$extra, out, nm, pts, scattered, stray_max, split = FALSE, rv = rv)

    # Long edges bow slightly on the sphere; add points on the shared lines only if needed
    # (Joining an area's pieces can leave zero-width spikes; they are removed here.)
    build <- function(f, own) { g <- .be_despike(do.call(c, lapply(seq_along(nm), function(k) .be_union(f[own == k])))); sf::st_crs(g) <- crs; sf::st_transform(g, 4326) }
    g4 <- build(res$f, res$own)
    ok <- function(g) all(sf::st_is_valid(g) %in% TRUE) && all(s2::s2_is_valid(g))
    for (step in c(500, 100, 25)) { if (ok(g4)) break
      fc <- .be_faces(sf::st_segmentize(sf::st_boundary(res$f), step), out)
      at <- as.integer(sf::st_intersects(sf::st_point_on_surface(fc$f), res$f) |> vapply(function(v) if (length(v)) v[1] else NA_integer_, 1L))
      if (anyNA(at)) at[is.na(at)] <- sf::st_nearest_feature(fc$f[is.na(at)], res$f)
      g4 <- build(fc$f, res$own[at]) }
  }))
  i <- match(nm, as.character(x[[name_col]])); y <- sf::st_drop_geometry(x)[i, , drop = FALSE]; rownames(y) <- NULL
  g4 <- sf::st_sfc(lapply(g4, function(g) if (inherits(g, 'POLYGON') && length(g)) sf::st_multipolygon(list(unclass(g))) else if (inherits(g, 'MULTIPOLYGON')) g else sf::st_multipolygon()), crs = 4326)
  y <- sf::st_sf(y, geometry = g4); y <- y[!sf::st_is_empty(y), ]
  attr(y, 'report') <- c(res$report, list(valid = ok(sf::st_geometry(y))))
  y
}

.be_assign <- function(areas, out, nm, pts, scattered, stray_max, split, rv = NULL) {
  K <- length(areas)
  has_site <- function(g, k) { if (is.null(pts) || !length(g)) return(rep(FALSE, length(g))); lengths(sf::st_intersects(g, pts$g[pts$k == k])) > 0 }
  spikes <- lapply(seq_len(K), function(k) { if (nm[k] %in% scattered) return(sf::st_sfc()); s <- .be_spikes(areas[[k]]); s[!has_site(s, k)] })
  sp <- do.call(c, c(list(sf::st_sfc()), spikes)); sp_own <- rep(seq_len(K), lengths(spikes))
  all_a <- do.call(c, areas)
  fc <- .be_faces(sf::st_cast(c(sf::st_boundary(all_a), sf::st_boundary(out), if (length(sp)) sf::st_boundary(sp), if (!is.null(rv)) .be_lines(rv$g)), 'MULTILINESTRING'), out)
  n <- length(fc$f); p <- sf::st_point_on_surface(fc$f); P <- fc$pair
  cov <- sf::st_intersects(p, all_a); own <- ifelse(lengths(cov) == 1, vapply(cov, function(v) if (length(v)) v[1] else 0L, 1L), 0L)
  # wet: the two pieces meet on the river, away from a crossing
  P$wet <- if (!is.null(rv) && nrow(P) && length(rv$shut)) lengths(sf::st_intersects(sf::st_as_sf(P[c('x', 'y')], coords = 1:2)$geometry, sf::st_buffer(rv$shut, 0.05))) > 0 else logical(nrow(P))
  before <- own; barred <- integer(n); far <- stay <- logical(n)   # stay: goes back to its area rather than across the river
  parts <- function(k) { f <- which(own == k); s <- P$i %in% f & P$j %in% f
    split(f, .be_groups(length(f), match(P$i[s], f), match(P$j[s], f))) }

  # Spikes: take them off unless that would cut a large part of the area loose
  if (length(sp)) { hit <- sf::st_intersects(p, sp)
    for (k in unique(sp_own)) { mine <- vapply(hit, function(v) any(sp_own[v] == k), TRUE) & own == k; if (!any(mine)) next
      n0 <- length(parts(k)); own[mine] <- 0L; q <- vapply(parts(k), function(f) sum(fc$area[f]), 0)
      if (!length(q) || length(q) > n0 && sort(q, decreasing = TRUE)[2] > 0.01 * sum(q)) own[mine] <- k else { barred[mine] <- k; stay[mine] <- TRUE } } }

  # Detached parts: keep the one with the site, else the largest
  kept <- character()
  for (k in setdiff(seq_len(K), which(nm %in% scattered))) { q <- parts(k); if (length(q) < 2) next
    a <- vapply(q, function(f) sum(fc$area[f]), 0); s <- vapply(q, function(f) any(has_site(fc$f[f], k)), TRUE)
    main <- if (any(s)) which(s)[which.max(a[s])] else which.max(a)
    for (m in setdiff(seq_along(q), main)) if (!s[m] && a[m] <= stray_max * sum(a)) { own[q[[m]]] <- 0L; barred[q[[m]]] <- k } else kept <- c(kept, nm[k]) }

  # River: an area keeps one bank (the one with its site, else the larger part);
  # what it has on the other goes to a neighbour that belongs there (not one that
  # is only reaching across too), unless it goes far from the river or is most of
  # the area
  banks <- character(); minor <- logical(n); over <- list()
  if (any(P$wet)) { zone <- sf::st_buffer(rv$g, rv$depth)
    for (k in setdiff(seq_len(K), which(nm %in% scattered))) for (w in parts(k)) {
      s <- P$i %in% w & P$j %in% w & !P$wet; q <- split(w, .be_groups(length(w), match(P$i[s], w), match(P$j[s], w))); if (length(q) < 2) next
      a <- vapply(q, function(f) sum(fc$area[f]), 0); s <- vapply(q, function(f) any(has_site(fc$f[f], k)), TRUE) & a > stray_max * sum(a)
      main <- if (any(s)) which(s)[which.max(a[s])] else which.max(a)
      for (m in setdiff(seq_along(q), main)) { f <- q[[m]]
        minor[f] <- TRUE; over[[length(over) + 1]] <- list(k = k, f = f, near = a[m] <= .5 * sum(a) && .be_area(.be_polys(sf::st_difference(.be_union(fc$f[f]), zone))) <= .05 * a[m]) } }
    for (z in over) { f <- z$f; e <- P[!P$wet & xor(P$i %in% f, P$j %in% f), ]; o <- ifelse(e$i %in% f, e$j, e$i)
      if (z$near) { own[f] <- 0L; barred[f] <- z$k; far[f] <- stay[f] <- TRUE }
      else if (any(before[o] > 0 & before[o] != z$k & !minor[o] & !nm[pmax(before[o], 1L)] %in% scattered)) banks <- c(banks, nm[z$k]) } }

  # Large gaps bordering several areas: split between them by distance
  if (split && any(own == 0L & barred == 0L)) { fr <- which(own == 0L & barred == 0L & lengths(cov) == 0); s <- P$i %in% fr & P$j %in% fr; extra <- NULL
    for (g in split(fr, .be_groups(length(fr), match(P$i[s], fr), match(P$j[s], fr)))) { if (sum(fc$area[g]) < 5000) next
      e <- P[xor(P$i %in% g, P$j %in% g), ]; e$k <- own[ifelse(e$i %in% g, e$j, e$i)]; e <- e[e$k > 0, ]
      l <- tapply(e$len, e$k, sum); if (length(l) < 2 || max(l) > 0.9 * sum(l)) next
      gap <- .be_union(fc$f[g]); near <- as.integer(names(l)); step <- max(10, sum(l) / 400)
      pp <- lapply(near, function(k) { b <- sf::st_intersection(sf::st_boundary(.be_union(fc$f[own == k])), sf::st_buffer(gap, 0.05))
        b <- sf::st_cast(sf::st_collection_extract(b, 'LINESTRING'), 'LINESTRING', warn = FALSE); z <- sf::st_coordinates(sf::st_segmentize(b, step)); unique(round(z[, 1:2, drop = FALSE], 1)) })
      z <- do.call(rbind, pp); zk <- rep(near, vapply(pp, nrow, 1L)); d <- duplicated(z); z <- z[!d, , drop = FALSE]; zk <- zk[!d]
      zp <- sf::st_as_sf(as.data.frame(z), coords = 1:2)$geometry; if (length(zp) < 3) next
      v <- sf::st_collection_extract(sf::st_voronoi(sf::st_union(zp), sf::st_as_sfc(sf::st_bbox(sf::st_buffer(gap, 1000)))), 'POLYGON')
      vk <- zk[sf::st_nearest_feature(sf::st_centroid(v), zp)]; w <- sf::st_intersects(v, zp); one <- lengths(w) == 1; vk[one] <- zk[unlist(w[one])]
      if (is.null(extra)) extra <- areas
      for (k in unique(vk)) extra[[k]] <- .be_union(c(extra[[k]], .be_polys(sf::st_intersection(.be_union(v[vk == k]), gap)))) }
    if (!is.null(extra)) return(list(extra = extra)) }

  # Everything unassigned goes to the neighbour with the longest shared border
  repeat { fr <- which(own == 0L); if (!length(fr)) break
    e <- rbind(data.frame(f = P$i, to = P$j, len = P$len, wet = P$wet), data.frame(f = P$j, to = P$i, len = P$len, wet = P$wet)); e$o <- own[e$to]; e <- e[own[e$f] == 0L & e$o > 0 & e$o != barred[e$f], ]
    e <- e[!(far[e$f] & (minor[e$to] | nm[e$o] %in% scattered)), ]
    # across the river only when there is no other way
    if (any(e$wet)) { if (any(!e$wet)) e <- e[!e$wet, ] else if (length(b <- intersect(unique(e$f), which(barred > 0 & stay)))) { own[b] <- barred[b]; next } }
    if (!nrow(e)) { for (f in fr) own[f] <- if (barred[f]) barred[f] else sf::st_nearest_feature(fc$f[f], all_a); break }
    b <- stats::aggregate(len ~ f + o, e, sum); b <- b[order(b$f, -b$len), ]; b <- b[!duplicated(b$f), ]; own[b$f] <- b$o; minor[b$f] <- FALSE }

  outside <- character(); if (!is.null(pts)) { h <- sf::st_intersects(pts$g, fc$f); outside <- nm[pts$k[!vapply(seq_along(h), function(i) any(own[h[[i]]] == pts$k[i]), TRUE)]] }
  list(f = fc$f, own = own, report = list(moved_m2 = sum(fc$area[own != before]), kept_parts = unique(kept), river_parts = unique(banks), sites_outside = unique(outside)))
}

# One notice for what the clean-up could not solve. It runs after every drag, so
# the notice only appears when the problems change (closing it keeps it closed)
# and goes away once they are solved.
boundary_notice <- function(r, session = shiny::getDefaultReactiveDomain()) {
  # (A coordination site may lie outside its own area: not reported.)
  part <- function(label, x) if (length(x)) paste(label, paste(sort(x), collapse = ', '))
  txt <- c(part('In more than one part:', r$kept_parts), part('On both sides of the river, with no bridge:', r$river_parts))
  txt <- if (length(txt)) paste(txt, collapse = '. ')
  if (is.null(session) || identical(txt, session$userData$boundary_notice)) return(invisible())
  session$userData$boundary_notice <- txt
  if (is.null(txt)) removeNotification('boundary_notice', session = session)
  else showNotification(txt, id = 'boundary_notice', type = 'warning', duration = 10, session = session)
}

#' Clean a boundary the browser sent back, for the three editing tabs, and move
#' borders onto streets when `streets` (sf lines with `cls`) is given; with
#' `prev` (the map before an edit), only the stretches that moved. If a step
#' fails, the boundary is kept as it was before that step and the user is told.
clean_edited_boundary <- function(parsed, canvas, sites = NULL, streets = NULL, kind = 'ha', prev = NULL, river = NULL) {
  out <- tryCatch(clean_boundaries(parsed, canvas, sites = sites, river = river), error = function(e) { cat('[boundary clean-up] failed:', conditionMessage(e), '\n'); NULL })
  if (is.null(out) || !nrow(out)) {
    showNotification('The automatic boundary clean-up did not work on this map, so it was kept as drawn. Check it for gaps and overlaps.', type = 'warning', id = 'boundary_failed', duration = 10)
    return(parsed)
  }
  if (!is.null(streets)) {
    moved <- tryCatch(follow_streets(out, canvas, streets, sites, kind, prev = prev, river = river), error = function(e) { cat('[streets] failed:', conditionMessage(e), '\n'); NULL })
    if (is.null(moved)) showNotification('Borders could not be moved onto streets for this map; they were kept as drawn.', type = 'warning', id = 'boundary_failed', duration = 8) else out <- moved
  }
  r <- attr(out, 'report')
  boundary_notice(r)
  out
}

#' Painted cells that match an outline, or NULL if a small area would lose all
#' its cells (then the painted cells are kept as they are).
cells_from_outline <- function(grid_sf, outline, current) {
  new <- tryCatch(team_assignments_from_shapes(grid_sf, outline), error = function(e) NULL)
  if (is.null(new) || length(new) != length(current) || length(setdiff(stats::na.omit(unique(as.character(outline$dfa_name))), new))) return(NULL)
  names(new) <- names(current); new
}
