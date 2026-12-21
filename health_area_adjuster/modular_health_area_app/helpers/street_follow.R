# =============================================================================
# Moves borders between areas onto nearby streets, rivers and city-section
# lines. Runs with the boundary clean-up after areas are generated and when
# painted areas are saved. Grew out of scripts/cleanup/street_follow.R, used by
# hand for the November campaign.
#
# Each border between two areas is replaced by the cheapest street route
# between its two ends, staying close to the current line; where there is no such
# route (and after a drag in Refine), only the parts with a street nearby move.
# Routes that
# would make an area worse (split, much thinner, much bigger or smaller, or its
# site left outside) are dropped and the rest tried again.
#
# Street lines: data/streets/<district>.rds, made by scripts/build_street_lines.R.
# =============================================================================

STREET_COST <- c(motorway = .6, trunk = .6, primary = .6, secondary = .7, tertiary = .8, unclassified = 1, residential = 1,
                 living_street = 1, service = 1.3, pedestrian = 1.4, track = 1.2, path = 1.5, river = .8, canal = 1, section = .6)
# corridor half-width (m): share of the border's length between min and max; snap: how far an end may
# move to reach a street; scale: a street costs double every `scale` m from the current border
STREET_SETTINGS <- list(ha   = list(min = 60, max = 300, frac = .15, snap = 150, scale = 50, reach = 100),
                        team = list(min = 40, max = 200, frac = .15, snap = 100, scale = 50, reach = 60))

.street_file <- function(district) file.path('data/streets', paste0(gsub('[^A-Za-z0-9]+', '_', district), '.rds'))
load_street_lines <- function(district) { f <- .street_file(district); if (length(f) == 1 && file.exists(f)) readRDS(f) }

# Share of an area lost when strips narrower than about 60 m (less for small areas) are removed
.thin_share <- function(g) { a <- .be_area(g); if (a == 0) return(1); w <- min(30, .06 * sqrt(a))
  1 - .be_area(sf::st_buffer(sf::st_buffer(g, -w), w)) / a }

# A line that uses streets where there are any within `reach` of it and keeps the
# drawn line in between. Cheapest path between the line's own two ends through
# streets, the drawn line (dearer), and hops between the two. NULL if no street
# is worth using. m: the line's points; st, cls: streets nearby and their class.
.part_street <- function(m, st, cls, reach, scale) {
  g <- sf::st_sfc(sf::st_linestring(m)); buf <- sf::st_buffer(g, reach)
  hit <- lengths(sf::st_intersects(st, buf)) > 0; if (!any(hit)) return(NULL)
  s <- sf::st_intersection(sf::st_union(st[hit]), buf); s <- s[!sf::st_is_empty(s)]; if (!length(s)) return(NULL)
  s <- sf::st_collection_extract(s, 'LINESTRING'); s <- sf::st_cast(sf::st_cast(s, 'MULTILINESTRING', warn = FALSE), 'LINESTRING', warn = FALSE)
  pts <- function(l) { z <- sf::st_coordinates(sf::st_segmentize(l, 20)); list(xy = round(z[, 1:2, drop = FALSE], 2), id = z[, 'L1']) }
  sv <- pts(s); lv <- pts(g); key <- function(m) paste(m[, 1], m[, 2]); n <- nrow(sv$xy); k <- which(sv$id[-1] == sv$id[-n])
  as_pt <- function(m) sf::st_cast(sf::st_sfc(sf::st_multipoint(m)), 'POINT'); d2 <- function(a, b) sqrt(rowSums((a - b)^2))
  a <- sv$xy[k, , drop = FALSE]; b <- sv$xy[k + 1, , drop = FALSE]; mid <- as_pt((a + b) / 2)
  cost <- unname(STREET_COST[cls[hit][sf::st_nearest_feature(mid, st[hit])]]); cost[is.na(cost)] <- 1.5
  # streets and drawn line are separate layers ('s', 'd'), joined by the hops
  nl <- nrow(lv$xy); near <- sf::st_nearest_feature(as_pt(lv$xy), as_pt(sv$xy)); hop <- d2(lv$xy, sv$xy[near, , drop = FALSE]); h <- which(hop <= reach)
  e <- rbind(data.frame(from = paste('s', key(a)), to = paste('s', key(b)), w = d2(a, b) * cost * (1 + as.numeric(sf::st_distance(mid, g)) / scale)),
             data.frame(from = paste('d', seq_len(nl - 1)), to = paste('d', seq_len(nl)[-1]), w = 2.5 * d2(lv$xy[-nl, , drop = FALSE], lv$xy[-1, , drop = FALSE])),
             data.frame(from = paste('d', h), to = paste('s', key(sv$xy[near[h], , drop = FALSE])), w = 3 * hop[h] + 25))
  net <- igraph::graph_from_data_frame(e, directed = FALSE)
  v <- igraph::as_ids(igraph::shortest_paths(net, 'd 1', paste('d', nl), weights = e$w)$vpath[[1]])
  on <- startsWith(v, 's'); if (!any(on)) return(NULL)
  out <- matrix(0, length(v), 2); out[!on, ] <- lv$xy[as.integer(sub('d ', '', v[!on])), ]; out[on, ] <- sv$xy[match(sub('s ', '', v[on]), key(sv$xy)), ]
  out[1, ] <- m[1, 1:2]; out[nrow(out), ] <- m[nrow(m), 1:2]; out <- out[c(TRUE, rowSums(abs(diff(out))) > 0), , drop = FALSE]
  if (nrow(out) < 2) NULL else sf::st_simplify(sf::st_sfc(sf::st_linestring(out)), dTolerance = .5)
}

#' x: cleaned areas (output of clean_boundaries()); streets: sf lines with `cls`.
#' river: see clean_boundaries(); borders that lie on it stay there.
#' prev: the map before an edit; then only the stretches that moved are routed.
#' Returns areas in the same form, with attr "streets" = list(routed, borders).
follow_streets <- function(x, canvas, streets, sites = NULL, kind = 'ha', name_col = 'dfa_name', max_change = 0.35, prev = NULL, river = NULL) {
  if (is.null(streets) || !nrow(streets) || nrow(x) < 2) return(x)
  old_s2 <- suppressMessages(sf::sf_use_s2(FALSE)); on.exit(suppressMessages(sf::sf_use_s2(old_s2)))
  suppressWarnings(suppressMessages({
    P <- STREET_SETTINGS[[kind]]; ctr <- colMeans(matrix(sf::st_bbox(sf::st_transform(canvas, 4326)), 2, byrow = TRUE))
    crs <- (if (ctr[2] < 0) 32700L else 32600L) + as.integer(floor((ctr[1] + 180) / 6) + 1)
    utm <- function(g) { g <- sf::st_geometry(sf::st_transform(g, crs)); sf::st_crs(g) <- NA_crs_; g }
    as_lines <- function(g) { g <- g[!sf::st_is_empty(g)]; if (!length(g)) return(sf::st_sfc()); d <- sf::st_dimension(g) == 1 | sf::st_is(g, 'GEOMETRYCOLLECTION'); g <- g[d]; if (!length(g)) return(sf::st_sfc())
      if (any(sf::st_is(g, 'GEOMETRYCOLLECTION'))) g <- sf::st_collection_extract(g, 'LINESTRING'); sf::st_cast(sf::st_cast(g, 'MULTILINESTRING', warn = FALSE), 'LINESTRING', warn = FALSE) }
    nm <- as.character(x[[name_col]]); cur <- utm(x); out <- .be_union(cur); K <- length(nm)
    pts <- if (!is.null(sites) && nrow(sites)) { k <- match(as.character(sites$name), nm); list(g = utm(sites)[!is.na(k)], k = k[!is.na(k)]) }

    bank <- if (!is.null(river)) sf::st_buffer(sf::st_union(utm(river$lines)), 15)
    # Borders between two areas, from junction to junction
    if (!is.null(prev)) old <- sf::st_union(sf::st_boundary(utm(prev)))
    b <- sf::st_boundary(cur); tch <- sf::st_intersects(cur); arcs <- list()
    for (i in seq_len(K)) for (j in tch[[i]]) if (i < j) { l <- as_lines(sf::st_intersection(b[i], b[j])); if (!length(l)) next
      l <- as_lines(sf::st_line_merge(sf::st_combine(l))); l <- l[as.numeric(sf::st_length(l)) > 0]
      add <- function(m, live) { g <- sf::st_sfc(sf::st_linestring(m)); if (live && !is.null(bank)) live <- sum(as.numeric(sf::st_length(sf::st_intersection(g, bank)))) < .5 * as.numeric(sf::st_length(g)); arcs[[length(arcs) + 1]] <<- list(i = i, j = j, g = g, L = as.numeric(sf::st_length(g)), a = m[1, ], b = m[nrow(m), ], live = live) }
      for (s in seq_along(l)) { m <- unname(sf::st_coordinates(l[s])[, 1:2])
        # tiny pieces are never routed, but the map has holes without them
        if (as.numeric(sf::st_length(l[s])) <= 1) { add(m, FALSE); next }
        if (is.null(prev)) { add(m, TRUE); next }
        # only from about 75 m before to 75 m after the points that moved
        off <- which(as.numeric(sf::st_distance(sf::st_cast(sf::st_sfc(sf::st_multipoint(m)), 'POINT'), old)) > 1); if (!length(off)) { add(m, FALSE); next }
        d <- c(0, cumsum(sqrt(diff(m[, 1])^2 + diff(m[, 2])^2))); p <- max(1, max(which(d <= max(0, d[min(off)] - 75)))); q <- min(which(d >= min(max(d), d[max(off)] + 75)))
        if (p > 1) add(m[1:p, , drop = FALSE], FALSE); add(m[p:q, , drop = FALSE], TRUE); if (q < nrow(m)) add(m[q:nrow(m), , drop = FALSE], FALSE) } }
    if (!length(arcs) || !any(vapply(arcs, `[[`, TRUE, 'live'))) return(x)
    ag <- do.call(c, lapply(arcs, `[[`, 'g')); aL <- vapply(arcs, `[[`, 0, 'L'); cw <- pmin(P$max, pmax(P$min, P$frac * aL)); corr <- sf::st_buffer(ag, cw)

    # Street network near those borders
    live <- vapply(arcs, `[[`, TRUE, 'live')
    st <- utm(streets); near <- lengths(sf::st_intersects(st, sf::st_buffer(ag[live], pmax(cw[live], P$reach)))) > 0; if (!any(near)) return(x)
    st <- st[near]; cls <- as.character(streets$cls)[near]
    if (is.null(prev)) {
    seg <- as_lines(sf::st_union(st)); seg <- seg[as.numeric(sf::st_length(seg)) > .05]
    mid <- sf::st_cast(sf::st_line_sample(seg, sample = .5), 'POINT'); cost <- unname(STREET_COST[cls[sf::st_nearest_feature(mid, st)]]); cost[is.na(cost)] <- 1.5
    len <- as.numeric(sf::st_length(seg)); xy <- sf::st_coordinates(seg); f1 <- !duplicated(xy[, 'L1']); f2 <- !duplicated(xy[, 'L1'], fromLast = TRUE)
    key <- function(m) sprintf('%.2f_%.2f', m[, 1], m[, 2]); from <- key(xy[f1, , drop = FALSE]); to <- key(xy[f2, , drop = FALSE])
    nodes <- unique(c(from, to)); nxy <- rbind(xy[f1, 1:2, drop = FALSE], xy[f2, 1:2, drop = FALSE])[match(nodes, c(from, to)), , drop = FALSE]
    inside <- lengths(sf::st_intersects(sf::st_as_sf(as.data.frame(nxy), coords = 1:2)$geometry, out)) > 0
    # One street node per junction, shared by every border meeting there, so they still meet
    pick <- function(p) { d <- sqrt((nxy[, 1] - p[1])^2 + (nxy[, 2] - p[2])^2); d[!inside] <- Inf; if (min(d) <= P$snap) which.min(d) else NA_integer_ }
    in_corr <- sf::st_covered_by(seg, corr); by_arc <- split(rep(seq_along(seg), lengths(in_corr)), factor(unlist(in_corr), levels = seq_along(arcs)))
    }
    whole <- function(q) { A <- arcs[[q]]; n1 <- pick(A$a); n2 <- pick(A$b); e <- by_arc[[q]]
      if (is.na(n1) || is.na(n2) || n1 == n2 || !length(e)) return(NULL)
      w <- len[e] * cost[e] * (1 + as.numeric(sf::st_distance(mid[e], A$g)) / P$scale)
      g <- igraph::graph_from_data_frame(data.frame(from = from[e], to = to[e]), directed = FALSE); vn <- igraph::V(g)$name
      if (!all(nodes[c(n1, n2)] %in% vn)) return(NULL)
      sp <- igraph::shortest_paths(g, nodes[n1], nodes[n2], weights = w, output = 'epath')$epath[[1]]; if (!length(sp)) return(NULL)
      p <- seg[e[as.integer(sp)]]; if (sum(as.numeric(sf::st_length(p))) > 2 * A$L + 2 * P$snap) return(NULL)
      list(g = p, off = sum(as.numeric(sf::st_area(sf::st_buffer(p, 1))) / 2 * as.numeric(sf::st_distance(p, A$g))), con = sf::st_sfc(sf::st_linestring(rbind(A$a, nxy[n1, ])), sf::st_linestring(rbind(A$b, nxy[n2, ])))) }
    part <- function(q) { p <- .part_street(unname(sf::st_coordinates(ag[q])[, 1:2]), st, cls, P$reach, P$scale); if (is.null(p) || as.numeric(sf::st_length(p)) > 1.25 * aL[q] + 20) return(NULL)   # no walking round a block
      list(g = p, off = sum(as.numeric(sf::st_length(p)) * as.numeric(sf::st_distance(p, ag[q], which = 'Hausdorff'))), con = sf::st_sfc()) }
    route <- lapply(seq_along(arcs), function(q) if (!arcs[[q]]$live) NULL else (if (is.null(prev)) whole(q)) %||% part(q))
    if (all(vapply(route, is.null, TRUE))) return(x)

    a0 <- as.numeric(sf::st_area(cur)); thin0 <- vapply(seq_len(K), function(k) .thin_share(cur[k]), 0); n0 <- vapply(seq_len(K), function(k) length(.be_polys(cur[k])), 1L)
    in0 <- if (!is.null(pts)) lengths(sf::st_intersects(pts$g, cur)) > 0 & vapply(seq_along(pts$k), function(i) sf::st_intersects(pts$g[i], cur[pts$k[i]], sparse = FALSE)[1], TRUE)
    # Areas that come out worse give up the route that strays furthest, then
    # (last rounds) all of theirs.
    best <- NULL; use <- !vapply(route, is.null, TRUE); off <- vapply(route, function(z) z$off %||% 0, 0)
    of <- function(k) which(use & vapply(arcs, function(A) k %in% c(A$i, A$j), TRUE))
    give_up <- function(bad, all) { for (k in bad) { q <- of(k); if (length(q)) use[if (all) q else q[which.max(off[q])]] <<- FALSE } }
    for (round in 1:9) {
      if (!any(use)) break
      n_use <- sum(use)
      ln <- c(ag[!use], do.call(c, lapply(route[use], `[[`, 'g')), do.call(c, lapply(route[use], `[[`, 'con')), as_lines(sf::st_boundary(out)))
      fc <- .be_faces(ln, out); ix <- sf::st_intersection(sf::st_sf(f = seq_along(fc$f), geometry = fc$f), sf::st_sf(o = seq_len(K), geometry = cur))
      ix$a <- as.numeric(sf::st_area(ix)); ix <- sf::st_drop_geometry(ix[order(ix$f, -ix$a), ]); ix <- ix[!duplicated(ix$f), ]
      own <- rep(NA_integer_, length(fc$f)); own[ix$f] <- ix$o; have <- sort(unique(own[!is.na(own)]))
      if (length(have) < K) { give_up(setdiff(seq_len(K), have), round > 5); if (sum(use) == n_use) break; next }
      g <- do.call(c, lapply(seq_len(K), function(k) .be_union(fc$f[own %in% k]))); sf::st_crs(g) <- crs
      y <- x; sf::st_geometry(y) <- sf::st_transform(g, 4326); y <- clean_boundaries(y, canvas, name_col, sites, river = river)
      if (nrow(y) < K) { give_up(which(!nm %in% y[[name_col]]), round > 5); if (sum(use) == n_use) break; next }
      y <- y[match(nm, y[[name_col]]), ]; new <- utm(y)
      chg <- vapply(seq_len(K), function(k) .be_area(.be_polys(sf::st_sym_difference(new[k], cur[k]))) / a0[k], 0)
      bad <- which(chg > max_change | vapply(seq_len(K), function(k) .thin_share(new[k]), 0) > thin0 + .05 | vapply(seq_len(K), function(k) length(.be_polys(new[k])), 1L) > n0)
      if (any(in0)) for (i in which(in0)) if (!sf::st_intersects(pts$g[i], new[pts$k[i]], sparse = FALSE)[1]) bad <- union(bad, pts$k[i])
      if (!length(bad)) { best <- y; break }
      give_up(bad, round > 5); if (sum(use) == n_use) break
    }
    if (is.null(best)) return(x)
    attr(best, 'streets') <- list(routed = sum(use), borders = length(arcs))
    best
  }))
}
