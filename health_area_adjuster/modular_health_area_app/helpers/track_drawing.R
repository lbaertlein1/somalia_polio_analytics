# Drawing health areas and team areas from where teams went in an earlier
# campaign (GPS tracks). The tracks sit in the campaign_tracks table on the VM,
# put there once by scripts/store_campaign_tracks.R -- the app never calls GTS
# or Vaccine Buddy.
#
#   1. A place goes to the area whose teams clearly led there (LEAD_SHARE).
#   2. Travel and population (propagate_assignments) fills in the rest.
#   3. Every area is one connected piece with its site inside.
# An area without tracks (a new site) gets what travel and population gives it.
# Tracks of areas no longer on the map are ignored.

# Campaign days whose tracks are stored, by campaign ID: leave out catch-up
# days, when teams may have been sent to support nearby health areas (day 5 on
# in November 2026). Add a line for each new campaign, then run
# scripts/store_campaign_tracks.R; the app offers it from then on.
TRACK_DAYS <- list(`10` = as.Date(c('2026-11-29', '2026-11-30', '2026-12-01', '2026-12-02')))

TRACK_SETTINGS <- list(
  reach_m    = 75,    # a point counts for places within this distance
  bin_m      = 25,
  bin_cap    = 3,     # most points a team can add per day in one 25 m square (standing still)
  min_points = 2,     # fewer than this near a place: no track information there
  lead_share = 0.6,   # share of the points an area needs to have clearly led
  max_link_m = 1000   # longest strip added to join a site to the places its teams went
)

#' Tracks that may be used for drawing.
#' points: data.frame with team (code), day (Date), valid (TRUE/FALSE), lon, lat.
#' homes: data.frame with team, district, health_area, team_no: each team
#'   code's assigned health area.
#' Keeps valid points, on the allowed days, from teams with an assigned
#' health area. Teams with "FETP" in the name are always dropped (monitors).
usable_tracks <- function(points, homes, days) {
  keep <- points$valid %in% TRUE & as.Date(points$day) %in% days & !grepl('FETP', points$team, ignore.case = TRUE)
  p <- points[keep, , drop = FALSE]
  i <- match(p$team, homes$team[!is.na(homes$health_area)])
  h <- homes[!is.na(homes$health_area), , drop = FALSE][i, c('district', 'health_area', 'team_no'), drop = FALSE]
  out <- cbind(p, h)[!is.na(i), , drop = FALSE]
  rownames(out) <- NULL
  out
}

.track_key <- function(x) tolower(gsub('\\s+', ' ', trimws(as.character(x))))

# Points per area in 25 m squares (web mercator metres; Banadir is on the
# equator, so these are true metres to within 0.1%).
.track_bins <- function(tracks, area_names, s = TRACK_SETTINGS) {
  a <- match(.track_key(tracks$area), .track_key(area_names)); ok <- !is.na(a) & is.finite(tracks$lon) & is.finite(tracks$lat)
  if (!any(ok)) return(NULL)
  xy <- sf::sf_project('EPSG:4326', 'EPSG:3857', cbind(tracks$lon, tracks$lat)[ok, , drop = FALSE])
  d <- data.frame(area = a[ok], bx = floor(xy[, 1] / s$bin_m), by = floor(xy[, 2] / s$bin_m))
  n <- stats::aggregate(list(n = rep(1L, nrow(d))), c(d, list(team = tracks$team_no[ok], src = tracks$health_area[ok], day = as.character(tracks$day[ok]))), sum)
  n$n <- pmin(n$n, s$bin_cap)
  stats::aggregate(n['n'], n[c('area', 'bx', 'by')], sum)
}

# Points near each cell, one column per area
.track_near <- function(bins, xy, size, n_areas, s = TRACK_SETTINGS) {
  out <- matrix(0, nrow(xy), n_areas); r <- pmax(s$reach_m, size / 2)
  for (rr in unique(round(r))) {
    k <- which(round(r) == rr); q <- ceiling(rr / s$bin_m)
    o <- expand.grid(dx = -q:q, dy = -q:q); o <- o[sqrt(o$dx^2 + o$dy^2) * s$bin_m <= rr, ]
    cx <- floor(xy[k, 1] / s$bin_m); cy <- floor(xy[k, 2] / s$bin_m)
    e <- data.frame(cell = rep(k, nrow(o)), bx = rep(cx, nrow(o)) + rep(o$dx, each = length(k)), by = rep(cy, nrow(o)) + rep(o$dy, each = length(k)))
    m <- merge(e, bins, by = c('bx', 'by')); if (!nrow(m)) next
    t <- stats::aggregate(m['n'], m[c('cell', 'area')], sum); out[cbind(t$cell, t$area)] <- t$n
  }
  out
}

#' Busiest spot of each team: seeds for team areas, like compute_team_area_seeds().
#' tracks$area = the team area's name.
track_team_seeds <- function(tracks, health_area_sf, s = TRACK_SETTINGS) {
  g <- suppressWarnings(sf::st_transform(sf::st_union(sf::st_geometry(health_area_sf)), 4326))
  nm <- unique(tracks$area); b <- .track_bins(tracks, nm, s); if (is.null(b)) return(NULL)
  xy <- as.matrix((b[c('bx', 'by')] + 0.5) * s$bin_m); near <- .track_near(b, xy, rep(0, nrow(b)), length(nm), s)
  p <- sf::st_as_sf(as.data.frame(sf::sf_project('EPSG:3857', 'EPSG:4326', xy)), coords = 1:2, crs = 4326)
  inside <- lengths(suppressMessages(sf::st_intersects(p, g))) > 0
  best <- vapply(seq_along(nm), function(i) { v <- ifelse(inside & b$area == i, near[, i], -1); if (max(v) <= 0) NA_integer_ else which.max(v) }, 1L)
  if (anyNA(best)) return(NULL)
  sf::st_sf(team_name = nm, geometry = sf::st_geometry(p)[best])
}

#' Tracks inside a health area as team tracks: area = "Team area <number in the campaign>"
team_tracks <- function(tracks, health_area_name, health_area_sf) {
  if (is.null(tracks)) return(NULL)
  t <- tracks[.track_key(tracks$health_area) == .track_key(health_area_name) & !is.na(tracks$team_no), , drop = FALSE]
  if (!nrow(t)) return(NULL)
  g <- suppressWarnings(sf::st_transform(sf::st_union(sf::st_geometry(health_area_sf)), 4326))
  p <- sf::st_as_sf(t[c('lon', 'lat')], coords = c('lon', 'lat'), crs = 4326)
  t <- t[lengths(suppressMessages(sf::st_intersects(p, g))) > 0, , drop = FALSE]
  if (!nrow(t)) return(NULL)
  t$area <- paste('Team area', t$team_no); t
}

#' Starting areas from tracks. `grow(starters)` runs propagate_assignments with
#' the given starting cells (a list, one per area) or, with NULL, on travel and
#' population alone; it returns list(assignments, cumulative_cost, ...).
#' Returns the last grow() result plus from_tracks (per cell: did tracks decide
#' it?), clear_share (share of the walked cells with a clear leader) and
#' unlinked (areas whose site is too far from where their teams went).
draw_from_tracks <- function(grid_sf, neighbors_list, tracks, area_names, seed_cells, base, grow, s = TRACK_SETTINGS) {
  n <- nrow(grid_sf); k <- length(area_names); g <- sf::st_transform(sf::st_geometry(grid_sf), 3857)
  xy <- suppressWarnings(sf::st_coordinates(sf::st_centroid(g))); size <- sqrt(as.numeric(sf::st_area(sf::st_set_crs(g, NA))))
  bins <- .track_bins(tracks, area_names, s); if (is.null(bins)) return(NULL)
  near <- .track_near(bins, xy, size, k, s); tot <- rowSums(near); top <- max.col(near, ties.method = 'first')
  walked <- tot >= s$min_points; clear <- walked & near[cbind(seq_len(n), top)] >= s$lead_share * tot
  lead <- ifelse(clear, top, NA_integer_)
  # An area without tracks keeps what travel and population gives it
  none <- setdiff(seq_len(k), unique(bins$area)); b <- match(base, area_names); lead[b %in% none] <- b[b %in% none]
  lead[seed_cells] <- seq_len(k)

  # Neighbours sharing an edge (a corner doesn't join an area up)
  nb <- unname(neighbors_list); i <- rep(seq_len(n), lengths(nb)); j <- unlist(nb); f <- j > i; i <- i[f]; j <- j[f]
  dx <- abs(xy[i, 1] - xy[j, 1]); dy <- abs(xy[i, 2] - xy[j, 2]); half <- (size[i] + size[j]) / 2
  e <- pmin(dx, dy) < half * 0.98; i <- i[e]; j <- j[e]; len <- sqrt(dx^2 + dy^2)[e]
  G <- igraph::graph_from_data_frame(data.frame(i, j, weight = len), directed = FALSE, vertices = data.frame(name = seq_len(n)))
  pieces <- function(a) { same <- !is.na(a[i]) & !is.na(a[j]) & a[i] == a[j]; igraph::components(igraph::graph_from_edgelist(rbind(cbind(i, j)[same, , drop = FALSE], cbind(seq_len(n), seq_len(n))), directed = FALSE))$membership }
  starters <- function(a) lapply(seq_len(k), function(x) { c0 <- which(a == x); c(seed_cells[x], setdiff(c0, seed_cells)) })
  r <- grow(starters(lead)); unlinked <- character()
  for (round in 1:6) {
    a <- match(r$assignments, area_names); m <- pieces(a); keep <- rep(NA_integer_, n); link <- rep(NA_integer_, n); changed <- FALSE
    for (x in seq_len(k)) {
      cx <- which(a == x); if (!length(cx)) { keep[seed_cells[x]] <- x; changed <- TRUE; next }
      w <- tapply(near[cx, x] + 1e-6, m[cx], sum); main <- as.integer(names(w)[which.max(w)]); site <- m[seed_cells[x]]
      if (a[seed_cells[x]] != x) site <- -1L
      if (main != site) {
        if (round > 3) main <- if (site > 0) site else main
        else {
          ok <- setdiff(seq_len(n), seed_cells[-x]); sg <- igraph::induced_subgraph(G, ok); to <- match(cx[m[cx] == main], ok); from <- match(seed_cells[x], ok)
          d <- igraph::distances(sg, from, to); h <- which.min(d)
          if (is.finite(d[h]) && d[h] <= s$max_link_m) link[ok[as.integer(igraph::shortest_paths(sg, from, to[h])$vpath[[1]])]] <- x
          else { unlinked <- union(unlinked, area_names[x]); main <- if (site > 0) site else main }
          changed <- TRUE
        }
      }
      if (length(w) > 1) changed <- TRUE
      keep[cx[m[cx] == main]] <- x
    }
    if (!changed) break
    keep[!is.na(link)] <- link[!is.na(link)]; keep[seed_cells] <- seq_len(k)
    r <- grow(starters(keep))
  }
  final <- match(r$assignments, area_names)
  r$from_tracks <- clear & !is.na(final) & final == top & !(b %in% none & final %in% none)
  r$clear_share <- if (any(walked)) sum(clear) / sum(walked) else 0
  r$unlinked <- unlinked
  r$rounds <- round
  r
}

# ---- Database ----------------------------------------------------------------

# Label of a campaign's tracks: "SIA 2026 Round 1 (November 2026)"
.TRACK_SOURCE_COLS <- "mv.version_id, mv.campaign_id, mv.district_name, c.campaign_name,
  (SELECT to_char(min(k.track_day), 'FMMonth YYYY') FROM campaign_tracks k WHERE k.campaign_id = mv.campaign_id AND k.district_name = mv.district_name) AS month"
.track_sources <- function(r) lapply(seq_len(nrow(r)), function(i) list(version_id = as.integer(r$version_id[i]), campaign_id = as.integer(r$campaign_id[i]),
  district_name = r$district_name[i], label = sprintf('%s (%s)', r$campaign_name[i], r$month[i]), method = paste0('c', r$campaign_id[i])))

#' Campaigns whose tracks a district can be drawn from, newest first: another
#' campaign with tracks there and a published map, and the same district
#' boundary (same rule as db_get_carry_forward_source()). list() if none.
db_track_starts <- function(pool, campaign_id, district_name) {
  r <- tryCatch(.db_query(pool, sprintf("
      SELECT %s FROM mapping_versions mv
      JOIN campaigns c ON c.campaign_id = mv.campaign_id
      JOIN campaigns t ON t.campaign_id = ?t
      JOIN boundary_set_districts td ON td.set_label = t.boundary_set AND td.district_name = ?d
      LEFT JOIN boundary_set_districts sd ON sd.set_label = c.boundary_set AND sd.dist_uid = td.dist_uid
      WHERE mv.dist_uid = td.dist_uid AND mv.is_shared AND mv.archived_at IS NULL AND mv.campaign_id <> ?t
        AND (c.boundary_set = t.boundary_set OR (sd.shape_key IS NOT NULL AND sd.shape_key = td.shape_key))
        AND EXISTS (SELECT 1 FROM campaign_tracks k WHERE k.campaign_id = mv.campaign_id AND k.district_name = mv.district_name)
      ORDER BY c.start_date DESC, c.campaign_id DESC", .TRACK_SOURCE_COLS), list(t = as.integer(campaign_id), d = district_name)),
    error = function(e) { cat('[tracks] none available:', conditionMessage(e), '\n'); NULL })
  if (is.null(r)) list() else .track_sources(r)
}

#' The earlier campaign a health-area version took its scope and coordination
#' sites from, if it has tracks (NULL if not). direct = TRUE: it was started
#' from that campaign itself, not copied from another version of this campaign.
db_version_track_source <- function(pool, version_id) {
  if (is.null(version_id)) return(NULL)
  r <- tryCatch(.db_query(pool, sprintf("
      WITH RECURSIVE up AS (
        SELECT version_id, branched_from_id, campaign_id, 0 AS depth FROM mapping_versions WHERE version_id = ?v
        UNION ALL SELECT m.version_id, m.branched_from_id, m.campaign_id, up.depth + 1 FROM mapping_versions m JOIN up ON m.version_id = up.branched_from_id WHERE up.depth < 50)
      SELECT %s, up.depth FROM up JOIN mapping_versions mv ON mv.version_id = up.version_id JOIN campaigns c ON c.campaign_id = mv.campaign_id
      WHERE mv.campaign_id <> (SELECT campaign_id FROM up WHERE depth = 0)
        AND EXISTS (SELECT 1 FROM campaign_tracks k WHERE k.campaign_id = mv.campaign_id AND k.district_name = mv.district_name)
      ORDER BY up.depth LIMIT 1", .TRACK_SOURCE_COLS), list(v = as.integer(version_id))),
    error = function(e) { cat('[tracks] source not found:', conditionMessage(e), '\n'); NULL })
  if (is.null(r) || !nrow(r)) return(NULL)
  c(.track_sources(r)[[1]], list(direct = r$depth[1] == 1))
}

#' A campaign's tracks (one health area, or the whole district). district_name:
#' as that campaign spells it (a source's district_name).
db_get_tracks <- function(pool, campaign_id, district_name, health_area_name = NULL) {
  tryCatch({
    r <- .db_query(pool, paste("SELECT health_area_name AS health_area, team_no, track_day AS day, lon, lat FROM campaign_tracks WHERE campaign_id = ?c AND district_name = ?d",
                               if (!is.null(health_area_name)) "AND lower(trim(health_area_name)) = lower(trim(?h))"),
                   c(list(c = as.integer(campaign_id), d = district_name), if (!is.null(health_area_name)) list(h = health_area_name)))
    if (nrow(r)) r else NULL
  }, error = function(e) { cat('[tracks] could not be read:', conditionMessage(e), '\n'); NULL })
}

# ---- Controls shared by the two tabs -----------------------------------------

# Choices of how to draw: 'travel', or 'c<campaign_id>' for a campaign's tracks
track_method_choices <- function(sources) c(c('Travel and population' = 'travel'), stats::setNames(vapply(sources, `[[`, '', 'method'), sprintf('Where teams went: %s', vapply(sources, `[[`, '', 'label'))))

#' "Starting map" box: Draw Again, and what to show for comparison. The method is
#' chosen here only on a health area map started from an earlier campaign (team
#' areas choose it in the planning window). source: that campaign, or NULL.
starting_map_ui <- function(ns, source, method = NULL, from_tracks = FALSE, show_prev = FALSE, show_filled = FALSE) {
  div(style = 'background:#f8fafc;border:1px solid #e2e8f0;border-radius:8px;padding:10px 12px;margin-bottom:10px;',
    div(style = 'font-size:11px;font-weight:700;color:#475569;text-transform:uppercase;letter-spacing:.05em;margin-bottom:4px;', 'Starting map'),
    if (!is.null(method)) radioButtons(ns('draw_method'), NULL, choices = track_method_choices(list(source)), selected = method, width = '100%'),
    actionButton(ns('draw_again_btn'), 'Draw Again', class = 'btn btn-default btn-sm', width = '100%', icon = icon('wand-magic-sparkles')),
    if (!is.null(source)) checkboxInput(ns('show_prev'), sprintf('Show boundaries of %s', source$label), value = show_prev),
    if (from_tracks) checkboxInput(ns('show_filled'), 'Show places not decided by team tracks', value = show_filled))
}

#' What to tell the user after drawing from tracks (NULL: nothing special)
track_draw_note <- function(clear_share, unlinked, what = 'health area') {
  c(if (isTRUE(clear_share < 0.5)) sprintf('In most places several teams worked, with no clear leader (clear in %.0f%%). Travel and population may give a better starting map: use Draw Again to compare.', 100 * clear_share),
    if (length(unlinked)) sprintf('%s: teams worked too far from the site to join up, so part of the %s comes from travel and population.', paste(unlinked, collapse = ', '), what))
}

#' Outline of the places tracks didn't decide, for the map
filled_places <- function(grid_sf, from_tracks) {
  if (is.null(from_tracks) || length(from_tracks) != nrow(grid_sf) || all(from_tracks)) return(NULL)
  g <- suppressWarnings(suppressMessages(sf::st_union(sf::st_buffer(sf::st_transform(sf::st_geometry(grid_sf)[!from_tracks], 3857), 0.5, endCapStyle = 'SQUARE', joinStyle = 'MITRE'))))
  sf::st_sf(id = 1L, geometry = sf::st_transform(g, 4326))
}
