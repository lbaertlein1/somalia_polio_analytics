# =============================================================================
# team_area_helpers.R
#
# The only new generation-side logic Team Areas needs: computing N seed
# points inside a single health area, spread out in proportion to where the
# population actually is. Everything downstream of these seed points (BFS
# propagation, health-area boundary as a hard wall via a grid restricted to
# the health area's own polygon, subdivision penalty, population saturation)
# is handled by the existing initialHealthAreaGenerationServer module — this
# just produces the facility_seed_sf-equivalent input it expects.
#
# This is deliberately self-contained rather than reusing
# initialHealthAreaGenerationServer's internal grid: that module needs
# facility_seed_sf as an input BEFORE it has built its own grid/population
# extraction (seed placement happens early in its scene() pipeline), so
# seed computation can't depend on output that doesn't exist yet. Instead,
# this samples its own coarse population-weighted point grid directly from
# the health area polygon and the WorldPop raster. The result only needs to
# be "reasonable starting locations" — snap_seeds_into_district() (inside
# the main module) places them onto valid cells on ITS finer grid, and the
# actual boundary computation happens there, not here.
#
# Approach: population-weighted Lloyd's algorithm (weighted k-means).
#   1. Sample a coarse grid of candidate points inside the health area.
#   2. Weight each by population (extracted from the WorldPop raster).
#   3. Initial centers: N points sampled with probability proportional to
#      population.
#   4. Assign every candidate point to its nearest current center.
#   5. Recompute each center as the population-weighted centroid of its
#      assigned points.
#   6. Repeat until assignments stop changing or max_iter is reached.
# =============================================================================

#' Population-weighted cluster centers within one health area.
#'
#' @param health_area_sf  sf polygon(s) for a single health area (will be
#'                        unioned to one row if multipart).
#' @param u5_rast         terra SpatRaster of under-5 population (same one
#'                        loaded globally as u5_rast), or NULL to fall back
#'                        to uniform (unweighted) spacing.
#' @param n_teams         integer, number of teams (seed points) to place.
#'                        Minimum 1.
#' @param seed            integer, RNG seed for reproducibility.
#' @param grid_n          integer, resolution of the coarse candidate-point
#'                        grid sampled inside the health area (not the final
#'                        painting grid — just for weighting the clustering).
#' @param max_iter        integer, cap on Lloyd's-algorithm iterations.
#'
#' @return sf POINT object (CRS 3857) with one column `team_name` =
#'   "Team area 1", "Team area 2", etc. — pass this directly as `facility_seed_sf` to
#'   a second initialHealthAreaGenerationServer instance scoped to this
#'   health area, with `facility_name_col = "team_name"`.
compute_team_area_seeds <- function(health_area_sf, u5_rast, n_teams,
                                    seed = 1, grid_n = 60, max_iter = 15) {
  n_teams <- max(1L, as.integer(round(n_teams)))

  ha <- suppressWarnings(sf::st_make_valid(health_area_sf))
  if (nrow(ha) > 1)
    ha <- sf::st_as_sf(sf::st_union(ha))
  ha_3857 <- sf::st_transform(ha, 3857)

  bbox     <- sf::st_bbox(ha_3857)
  max_dim  <- max(bbox$xmax - bbox$xmin, bbox$ymax - bbox$ymin)
  cellsize <- max(30, max_dim / grid_n)

  cand_pts <- sf::st_make_grid(ha_3857, cellsize = cellsize, what = "centers")
  cand_sf  <- sf::st_sf(geometry = cand_pts, crs = sf::st_crs(ha_3857))
  inside   <- lengths(sf::st_within(cand_sf, ha_3857)) > 0
  cand_sf  <- cand_sf[inside, ]

  # Very small health areas can yield too few grid points for n_teams —
  # fall back to a denser random sample inside the polygon.
  if (nrow(cand_sf) < max(n_teams * 3L, 10L)) {
    pts     <- sf::st_sample(ha_3857, size = max(n_teams * 20L, 200L), exact = TRUE)
    cand_sf <- sf::st_sf(geometry = pts, crs = sf::st_crs(ha_3857))
  }

  coords  <- sf::st_coordinates(cand_sf)
  n_cand  <- nrow(coords)

  w <- rep(1, n_cand)
  if (!is.null(u5_rast)) {
    cand_ll <- sf::st_transform(cand_sf, sf::st_crs(terra::crs(u5_rast)))
    w_ext <- tryCatch(
      as.numeric(terra::extract(u5_rast, terra::vect(cand_ll))[, 2]),
      error = function(e) NULL
    )
    if (!is.null(w_ext) && length(w_ext) == n_cand) {
      w_ext[is.na(w_ext)] <- 0
      if (sum(w_ext) > 0) w <- w_ext
    }
  }

  # Efficient squared-Euclidean distance between a small set of centers (k)
  # and all candidate points (n) — O(k*n), avoids a full n x n matrix.
  sq_dist_to_centers <- function(centers, pts) {
    cc <- rowSums(centers^2)
    pp <- rowSums(pts^2)
    cp <- centers %*% t(pts)
    outer(cc, pp, "+") - 2 * cp   # k x n
  }

  set.seed(seed)
  n_init     <- min(n_teams, n_cand)
  n_positive <- sum(w > 0)
  if (n_positive >= n_init) {
    init_idx <- sample.int(n_cand, size = n_init, prob = w)
  } else {
    # Fewer population-weighted candidates than seeds needed -- a mostly
    # unpopulated health area with only a couple of small population
    # clusters can easily have fewer positive-weight cells than n_teams.
    # sample.int() errors ("too few positive probabilities") rather than
    # degrading gracefully when asked for more draws than there are
    # positive weights. Take every positively-weighted candidate first,
    # then fill the remaining slots with an UNWEIGHTED draw from the rest
    # of the candidate pool, so every team still gets a starting location
    # somewhere inside the health area rather than crashing the scene.
    # (Indexing via sample.int(length(...)) rather than sample(pool, ...)
    # directly avoids the classic R footgun where sample() on a
    # length-1 vector samples from 1:x instead of treating x as the
    # single candidate.)
    positive_idx   <- which(w > 0)
    remaining_pool <- setdiff(seq_len(n_cand), positive_idx)
    remaining_n    <- n_init - length(positive_idx)
    fill_idx <- remaining_pool[
      sample.int(length(remaining_pool), size = remaining_n,
                 replace = length(remaining_pool) < remaining_n)
    ]
    init_idx <- c(positive_idx, fill_idx)
  }
  centers  <- coords[init_idx, , drop = FALSE]
  if (nrow(centers) < n_teams) {
    extra <- n_teams - nrow(centers)
    pad   <- coords[sample.int(n_cand, extra, replace = TRUE), , drop = FALSE]
    pad   <- pad + matrix(stats::rnorm(extra * 2, sd = cellsize * 0.25), ncol = 2)
    centers <- rbind(centers, pad)
  }

  assign_vec <- rep(1L, n_cand)
  for (iter in seq_len(max_iter)) {
    d          <- sq_dist_to_centers(centers, coords)   # n_teams x n_cand
    new_assign <- apply(d, 2, which.min)
    converged  <- identical(new_assign, assign_vec) && iter > 1L
    assign_vec <- new_assign
    if (converged) break

    for (k in seq_len(n_teams)) {
      idx <- which(assign_vec == k)
      if (length(idx) == 0) next   # empty cluster — leave its center where it was
      wk <- w[idx]
      if (sum(wk) <= 0) wk <- rep(1, length(wk))
      centers[k, 1] <- stats::weighted.mean(coords[idx, 1], wk)
      centers[k, 2] <- stats::weighted.mean(coords[idx, 2], wk)
    }
  }

  pts_sfc <- sf::st_sfc(
    lapply(seq_len(n_teams), function(k) sf::st_point(centers[k, ])),
    crs = 3857
  )
  sf::st_sf(team_name = paste("Team area", seq_len(n_teams)), geometry = pts_sfc)
}

# ---- Names and numbers -------------------------------------------------------
# Team areas are called "Team area 1", "Team area 2", ... (not "Team 1", which
# supervisors confused with the teams in GTS). Maps from before January 2027
# still say "Team 1"; both forms count as numbered here.

#' Number in "Team area 3" / "Team 3"; NA for any other name
team_area_number <- function(x) suppressWarnings(as.integer(sub('^\\s*team\\s*(area\\s*)?0*([0-9]+)\\s*$', '\\2', tolower(x))))

#' What the user typed as a name: "5", "team 5" and "Team area 5" all mean the
#' numbered name; anything else is kept as typed.
team_area_name <- function(x) { x <- trimws(x); n <- if (grepl('^[0-9]+$', x)) as.integer(x) else team_area_number(x); if (is.na(n)) x else paste('Team area', n) }

#' Names in number order, others after
sort_team_areas <- function(x) x[order(is.na(team_area_number(x)), team_area_number(x), x)]

#' New numbers for the numbered team areas, along a path so that each number is
#' next door to the one before where the map allows it, starting in the north-west.
#' Areas with a name of their own keep it. Returns c(old name = new name).
number_team_areas <- function(team_sf, name_col = 'dfa_name', keep = extra_dfa_names) {
  nm <- as.character(team_sf[[name_col]]); use <- !nm %in% keep & !is.na(team_area_number(nm)); nm <- nm[use]; n <- length(nm)
  if (!n) return(character())
  if (n == 1) return(stats::setNames('Team area 1', nm))
  old <- suppressMessages(sf::sf_use_s2(FALSE)); on.exit(suppressMessages(sf::sf_use_s2(old)))
  g <- suppressWarnings(sf::st_transform(sf::st_geometry(team_sf)[use], 3857)); xy <- suppressWarnings(sf::st_coordinates(sf::st_centroid(g)))
  d <- as.matrix(stats::dist(xy)); d <- d / mean(d[upper.tri(d)]); b <- sf::st_boundary(g); near <- sf::st_is_within_distance(g, dist = 1)
  # neighbours share at least 10 m of border; touching at a corner doesn't count
  cost <- d + 100
  for (i in seq_len(n)) for (j in near[[i]]) if (j > i) { l <- suppressWarnings(sf::st_intersection(sf::st_buffer(b[i], 1), b[j])); if (length(l) && sum(as.numeric(sf::st_length(l))) >= 10) cost[i, j] <- cost[j, i] <- d[i, j] }
  len <- function(p) sum(cost[cbind(p[-n], p[-1])])
  improve <- function(p) { best <- len(p)
    repeat { found <- FALSE
      for (i in seq_len(n)) for (j in seq_len(n)) { if (i == j) next
        tries <- list(append(p[-i], p[i], j - 1)); if (i < j) tries[[2]] <- { q <- p; q[i:j] <- rev(q[i:j]); q }   # move one, or turn a stretch round
        for (q in tries) if (len(q) < best - 1e-9) { p <- q; best <- len(q); found <- TRUE } }
      if (!found) return(p) } }
  paths <- lapply(seq_len(n), function(s) { p <- s; while (length(p) < n) { r <- setdiff(seq_len(n), p); p <- c(p, r[which.min(cost[p[length(p)], r])]) }; p })
  paths <- lapply(paths[order(vapply(paths, len, 0))][seq_len(min(5, n))], improve); p <- paths[[which.min(vapply(paths, len, 0))]]
  nw <- xy[, 2] - xy[, 1]; if (nw[p[n]] > nw[p[1]]) p <- rev(p)
  free <- setdiff(seq_len(n + sum(!use)), team_area_number(as.character(team_sf[[name_col]])[!use]))
  stats::setNames(paste('Team area', free[seq_len(n)]), nm[p])
}

#' Number of teams for a health area, from admin-configured generation
#' settings (target_pop_per_team), falling back to a sane default if the
#' setting is missing.
#'
#' @param area_pop     numeric, total under-5 population of the health area.
#' @param campaign_id  integer or NULL — per-campaign override if set.
#' @param setting_key  which generation setting to read as the target --
#'                      defaults to 'target_pop_per_team' (unchanged
#'                      behavior for every existing caller). Pass
#'                      'target_pop_per_team_urban'/'_rural' for a
#'                      stratified recommendation from an already-split
#'                      urban or rural population figure.
compute_n_teams <- function(area_pop, campaign_id = NULL, setting_key = "target_pop_per_team") {
  target <- tryCatch(
    db_get_generation_setting(pool, setting_key, campaign_id = campaign_id),
    error = function(e) NA_real_
  )
  if (is.na(target) || target <= 0) target <- 400
  max(1L, as.integer(ceiling(area_pop / target)))
}

# =============================================================================
# NOTE: automatic reconciliation (re-rasterizing a stale team-area version
# onto a health area's changed boundary via weighted BFS) was removed —
# the model is deliberately simpler now: a team-area version stays
# permanently pinned to the health-area version it was drawn against
# (based_on_health_area_version_id). Once any team-area version is
# current for a district, the health-area track locks unconditionally —
# there is no admin override that swaps the current health-area version
# out from under existing team-area work. To work on a health area whose
# pinned version isn't current, that health-area version has to be made
# current again (see db_publish_version() / mod_admin_tab_v2.R's District
# review section) — nothing here tries to reconcile a mismatch
# automatically.
# =============================================================================

#' Cell-by-cell team painting rebuilt from stored team boundaries: each grid
#' cell goes to the team whose shape contains the cell's centre, or the
#' nearest team when the centre falls in no shape (edge cells). Used when a
#' stored painting no longer fits the grid (see .apply_restore() in
#' mod_team_area_tab.R).
#'
#' @param grid_sf  the team paint grid (make_paint_grid()$grid_sf), with
#'                 centroid_lon / centroid_lat
#' @param team_sf  sf with dfa_name (team name) -- smoothed_team_sf or
#'                 saved_team_sf
#' @return character vector, one team name per grid row
team_assignments_from_shapes <- function(grid_sf, team_sf) {
  old <- sf::sf_use_s2(FALSE); on.exit(suppressMessages(sf::sf_use_s2(old)), add = TRUE)
  ts  <- safe_make_valid(sf::st_transform(team_sf, 4326))
  ts  <- ts[!sf::st_is_empty(ts), , drop = FALSE]
  pts <- sf::st_as_sf(data.frame(x = grid_sf$centroid_lon, y = grid_sf$centroid_lat), coords = c('x', 'y'), crs = 4326)
  hit <- sf::st_intersects(pts, ts)
  out <- vapply(hit, function(k) if (length(k)) as.character(ts$dfa_name[k[1]]) else NA_character_, character(1))
  miss <- is.na(out)
  if (any(miss)) out[miss] <- as.character(ts$dfa_name[sf::st_nearest_feature(pts[miss, ], ts)])
  out
}
