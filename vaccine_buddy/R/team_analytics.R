# =============================================================================
# team_analytics.R -- daily team checks for one district, from GTS tracks
#
# Five questions, answered per health area, team and campaign day:
#   1. reporting  Did every expected team report (send GPS) each day?
#   2. progress   Did geo and population coverage grow as planned? Days
#                 1..plan_days are planned at an equal share each (4 days:
#                 25% a day); later days are mop-up, with no target.
#   3. location   Did each team work in its own health area (primarily)
#                 and its own team area (secondarily)?
#   4. activity   Was each team active for as long as other teams that day?
#   5. route      Anything odd about a team's route that day (driving, long
#                 gaps, GPS jumps, long stops, little ground covered,
#                 many points GTS marked invalid)?
#
# Inputs: GTS track points (gts_points(), R/gts.R), the round's targeted-area
# grid (gts_grid()), and the campaign's health and team areas (adjuster).
# Cells are given to the campaign's health / team areas by where they lie,
# so a round can use a grid drawn for other boundaries (August 2026 uses the
# November grid). Points get their cell from GTS (tgt_id) or, when GTS has
# none (August had no grid), by location.
#
# Teams: the code gives the health area and team number ("ELDAS_HC_T2",
# "GBY_DALSAN_CS_T1" with a district prefix, "KDA_MANDEQ_HC-T2"); repeats
# from a re-registered phone ("BASAR_HC_T1_1") count as the same team. The
# Admin > Teams choices apply (ignored teams, e.g. FETP monitors, are left
# out; teams in no health area, e.g. Surge, count for coverage only).
# Expected teams: the health area's team areas ("Team 1".."Team n"), else
# (no team areas drawn) every team number seen in the round.
#
# Result: team_analytics() returns tables per check plus `flags`, one row
# per finding, ready for reports and (later) messages.
# =============================================================================

# Limits for the checks (starting values, set from the August 2026 round)
TA_PARAMS <- list(
  behind_pts      = 10,    # progress: flagged when this many points below plan
  own_ha_min      = 0.80,  # location: share of a team's valid points in its own health area
  own_ta_min      = 0.50,  # location: share in its own team area
  active_gap_min  = 10,    # activity: time between points counts as active up to this gap (min)
  active_low      = 0.50,  # activity: flagged below this share of the day's median active time
  late_start_min  = 90,    # activity: first point this much later than the day's median start
  early_end_min   = 90,    # activity: last point this much earlier than the day's median end
  drive_kmh       = 12,    # route: faster than this is driving
  drive_max_min   = 60,    # route: flagged when driving longer than this (min)
  gap_max_min     = 90,    # route: flagged when a gap between points within the day is longer than this (Aug: 7% of team-days)
  jump_kmh        = 150,   # route: a step faster than this is a GPS jump
  jump_max        = 3,     # route: flagged at this many jumps
  stop_m          = 50,    # route: a stop = staying within this distance...
  stop_max_min    = 240,   # ...flagged when longer than this (min; Aug median longest stop ~2 h, 10% over 4 h)
  cells_low       = 0.25,  # route: flagged when visiting fewer cells than this share of the day's median
  invalid_max     = 0.25,  # route: flagged when GTS marked more than this share of points invalid
  min_points      = 10,    # team-days with fewer points: reported, but too few for activity / route checks
  spike_kmh       = 150,   # outliers: a point reached AND left faster than this is a GPS spike (dropped)
  jump_km         = 0.3,   # outliers: a point this far from both neighbours, which are close to each other, is a jump (dropped)
  far_km          = 5,     # outliers: a point this far from its phone's median position that day is dropped
  under_min_per_u5 = 1     # inadequate coverage: a visited targeted area with less total time to date (all teams) than this many minutes per under-5 (its est_pop)
)

#' GPS outliers removed before any check: points outside Somalia (0,0 and
#' the like), spikes (reached and left faster than spike_kmh), and points
#' more than far_km from the phone's median position that day (a phone at
#' home, in another town). Returns pts without them.
ta_clean_points <- function(pts, p = TA_PARAMS) {
  if (is.null(pts) || nrow(pts) == 0) return(pts)
  b <- SOMALIA_BBOX
  pts <- pts[!is.na(pts$lon) & !is.na(pts$lat) & pts$lon >= b[['xmin']] & pts$lon <= b[['xmax']] &
               pts$lat >= b[['ymin']] & pts$lat <= b[['ymax']], ]
  pts <- pts[order(pts$device_id, pts$ts), ]
  # spikes (equirectangular distances are plenty at these scales): a point
  # far from both neighbours while they are close to each other -- an
  # out-and-back jump, whatever the speed -- or reached and left faster than
  # spike_kmh. Twice, for two-point jumps.
  km <- function(a, b) 111.32 * sqrt(((pts$lon[a] - pts$lon[b]) * cos(pts$lat[a] * pi / 180))^2 + (pts$lat[a] - pts$lat[b])^2)
  h <- function(a, b) pmax(abs(as.numeric(difftime(pts$ts[a], pts$ts[b], units = 'hours'))), 1 / 3600)
  for (pass in 1:2) {
    n <- nrow(pts); if (n < 3) break
    i <- 2:(n - 1)
    same <- pts$device_id[i] == pts$device_id[i - 1] & pts$device_id[i] == pts$device_id[i + 1]
    d1 <- km(i, i - 1); d2 <- km(i, i + 1); d0 <- km(i - 1, i + 1)
    jump <- d1 > p$jump_km & d2 > p$jump_km & d0 < 0.5 * pmin(d1, d2)
    fast <- d1 / h(i, i - 1) > p$spike_kmh & d2 / h(i, i + 1) > p$spike_kmh
    spike <- same & (jump | fast)
    if (!any(spike)) break
    pts <- pts[-(i[which(spike)]), , drop = FALSE]
  }
  # far from the phone's day (by phone, not team code: blank or shared test codes cover many phones)
  day <- as.Date(pts$ts, tz = ODK_TZ)
  key <- paste(pts$device_id, day)
  mlon <- stats::ave(pts$lon, key, FUN = stats::median); mlat <- stats::ave(pts$lat, key, FUN = stats::median)
  d_km <- 111.32 * sqrt(((pts$lon - mlon) * cos(mlat * pi / 180))^2 + (pts$lat - mlat)^2)
  pts[d_km <= p$far_km, ]
}

#' The checks for every district of the campaign with health areas.
#' list(results = named list of team_analytics() per district with GPS,
#' no_data = districts without, and the tables of every district bound
#' together: summary, progress, reporting, location, activity, route, flags).
ta_round <- function(pts, grid, areas, day1, plan_days, roles, p = TA_PARAMS, progress = function(i, n, d) NULL, team_counts = NULL) {
  pts <- ta_clean_points(pts, p)
  ds <- base::sort(base::unique(areas$health_areas$district_name))
  # Codes with no district in them ("MUBARAK_HC_T1", Aug 2026) can match a
  # same-named health area in two districts: such a team belongs to the
  # district where most of its points are.
  ha_all <- areas$health_areas
  home_d <- dplyr::bind_rows(lapply(ds, function(d) {
    h <- ta_team_homes(pts$team_name, ha_all$health_area[ha_all$district_name == d], roles, d)
    h <- h[h$role == 'area', ]; if (nrow(h)) data.frame(team_name = h$team_name, district = d) else NULL }))
  multi <- base::unique(home_d$team_name[duplicated(home_d$team_name)])
  exclude <- setNames(lapply(ds, function(d) character(0)), ds)
  if (length(multi)) {
    bb <- sf::st_bbox(ha_all); epsg <- .utm_epsg(mean(bb[c('xmin', 'xmax')]), mean(bb[c('ymin', 'ymax')]))
    q <- pts[pts$team_name %in% multi, ]
    q$district <- ha_all$district_name[.in_poly(q$lon, q$lat, ha_all, epsg)]
    for (tn in multi) {
      cand <- home_d$district[home_d$team_name == tn]
      n <- table(factor(q$district[q$team_name == tn], levels = cand))
      best <- names(n)[which.max(n)]
      for (d in setdiff(cand, best)) exclude[[d]] <- c(exclude[[d]], tn)
    }
  }
  res <- list(); no_data <- character(0)
  for (k in seq_along(ds)) {
    progress(k, length(ds), ds[k])
    r <- tryCatch(team_analytics(pts, grid, areas$health_areas, areas$team_areas, ds[k], day1, plan_days, roles, p, exclude[[ds[k]]], team_counts),
                  error = function(e) { message('[analytics] ', ds[k], ': ', conditionMessage(e)); NULL })
    if (is.null(r) || !any(r$reporting$reported)) no_data <- c(no_data, ds[k]) else res[[ds[k]]] <- r
  }
  if (!length(res)) stop('No team GPS in any district of this campaign yet.')
  tabs <- c('summary', 'progress', 'reporting', 'location', 'activity', 'route', 'flags')
  out <- lapply(setNames(nm = tabs), function(t) dplyr::bind_rows(lapply(names(res), function(d) { x <- res[[d]][[t]]; if (nrow(x)) x$district <- d; x })))
  days <- res[[1]]$days
  for (r in res) if (nrow(r$days) > nrow(days)) days <- r$days
  # inadequate coverage: a visited area whose total time to date (all teams) is under
  # under_min_per_u5 minutes per under-5 of the area (from 2026-11-30; before, a share of the round's median rate)
  c(list(results = res, no_data = no_data, days = days, day1 = as.Date(day1), plan_days = plan_days, params = p,
         under_rate = p$under_min_per_u5), out)
}

CHECKS <- c(reporting = 'Teams reporting', progress = 'Coverage progress', location = 'Working in own area',
            activity = 'Time active', route = 'Route')

# --- Teams ----------------------------------------------------------------------

#' Team codes parsed: data.frame(team_name, code (tidied), team_no, ha_part).
#' "BASAR_HC_T1_1" -> team 1 of BASAR_HC; "KDA_MANDEQ_HC-T2" -> team 2 of KDA_MANDEQ_HC.
ta_parse_codes <- function(team_name) {
  code <- toupper(gsub('\\s+', '', team_name))
  m <- regmatches(code, regexec('^(.*?)[_-]T([0-9]+)(?:_[0-9]+)*$', code))
  ha_part <- vapply(m, function(x) if (length(x)) x[2] else NA_character_, '')
  no <- vapply(m, function(x) if (length(x)) as.integer(x[3]) else NA_integer_, 1L)
  data.frame(team_name = team_name, code = code, team_no = no, ha_part = ha_part, stringsAsFactors = FALSE)
}

#' Each team code's home in the district: data.frame(team_name, role, health_area,
#' team_no, team (one name per real team: "<health area> T<n>")). Only teams
#' of this district (by name or Admin > Teams) and Surge-type teams are kept.
ta_team_homes <- function(team_names, ha_names, roles, district = NULL) {
  tc <- ta_parse_codes(base::unique(team_names[!is.na(team_names) & nzchar(trimws(team_names))]))
  r <- roles[match(tc$team_name, roles$team_name), ]
  tc$role <- r$role %||% rep('area', nrow(tc))
  tc$role[is.na(tc$role)] <- 'area'
  home <- r$health_area
  # a code whose prefix names another district is not this district's (HJB_HORSEED vs Hamar Weyn's Horseed)
  dc <- team_code_district(tc$team_name)
  other <- !is.null(district) & !is.na(dc) & dc != (district %||% '')
  for (i in which(tc$role == 'area' & is.na(home) & !other)) {
    part <- tc$ha_part[i] %||% tc$code[i]
    if (is.na(part)) part <- tc$code[i]
    hit <- .name_match(paste0(part, '_T1'), ha_names)
    if (length(hit) != 1 && grepl('_', part)) hit <- .name_match(paste0(sub('^[^_]*_', '', part), '_T1'), ha_names)   # district prefix
    if (length(hit) == 1) home[i] <- ha_names[hit]
  }
  tc$health_area <- ifelse(tc$role == 'area', home, NA_character_)
  tc <- tc[tc$role == 'no_area' | (tc$role == 'area' & tc$health_area %in% ha_names), ]
  tc$team <- ifelse(tc$role == 'no_area', team_label(tc$team_name),
                    ifelse(is.na(tc$team_no), team_label(tc$team_name), sprintf('%s T%d', tc$health_area, tc$team_no)))
  tc[, c('team_name', 'role', 'health_area', 'team_no', 'team')]
}

# --- Geometry helpers ---------------------------------------------------------------

.in_poly <- function(lon, lat, polys, epsg) {
  if (is.null(polys) || nrow(polys) == 0 || !length(lon)) return(rep(NA_integer_, length(lon)))
  p <- sf::st_transform(sf::st_as_sf(data.frame(lon = lon, lat = lat), coords = c('lon', 'lat'), crs = 4326), epsg)
  hit <- sf::st_intersects(p, sf::st_transform(sf::st_make_valid(polys), epsg))
  vapply(hit, function(i) if (length(i)) i[1] else NA_integer_, integer(1))
}

# "Team 3" or "Team area 3" -> 3 (NA for other names)
.ta_no <- function(x) suppressWarnings(as.integer(sub('^\\s*team\\s*(area\\s*)?0*([0-9]+)\\s*$', '\\2', tolower(x))))

# --- Main ----------------------------------------------------------------------------

#' Daily team checks for one district.
#' pts: gts_points() rows (any area; ignored teams already flagged in roles);
#' grid: gts_grid(); ha / ta: the district's health / team areas (sf; ta may be NULL);
#' day1: Date of campaign day 1; plan_days: days with a coverage target;
#' roles: team_roles(); p: TA_PARAMS; team_counts: field corrections to the
#' number of teams per health area (vb_get_team_counts(); NULL = none).
#' list(days, teams, cells, reporting, progress, location, activity, route, flags, summary)
team_analytics <- function(pts, grid, ha, ta, district, day1, plan_days, roles, p = TA_PARAMS, exclude_teams = character(0),
                           team_counts = NULL) {
  ha <- ha[ha$district_name == district, ]
  if (nrow(ha) == 0) stop('No health areas for ', district, ' in this campaign.')
  ta <- if (!is.null(ta)) ta[ta$district_name == district & ta$health_area %in% ha$health_area, ] else NULL
  bb <- sf::st_bbox(ha)
  epsg <- .utm_epsg(mean(bb[c('xmin', 'xmax')]), mean(bb[c('ymin', 'ymax')]))
  day1 <- as.Date(day1)

  # Cells: those whose inside point lies in a health area of the district
  g <- grid[grid$lon >= bb[['xmin']] - 0.01 & grid$lon <= bb[['xmax']] + 0.01 & grid$lat >= bb[['ymin']] - 0.01 & grid$lat <= bb[['ymax']] + 0.01, ]
  hi <- .in_poly(g$lon, g$lat, ha, epsg)
  cells <- sf::st_drop_geometry(g)[!is.na(hi), c('tgt_id', 'lon', 'lat', 'u5_pop')]
  cells$health_area <- ha$health_area[hi[!is.na(hi)]]
  ti <- .in_poly(cells$lon, cells$lat, ta, epsg)
  cells$team_area <- if (is.null(ta)) NA_character_ else ta$team_area[ti]
  if (nrow(cells) == 0) stop('No targeted areas inside the health areas of ', district, '.')

  # Teams of this district
  homes <- ta_team_homes(pts$team_name, ha$health_area, roles, district)
  homes <- homes[!homes$team_name %in% exclude_teams, ]          # (teams of another district with a same-named health area)
  if (!any(homes$role == 'area')) stop('No GPS from teams of ', district, ' on these days.')
  ignore <- roles$team_name[roles$role == 'ignore']
  P <- pts[!is.na(pts$lon) & !is.na(pts$lat) & !pts$team_name %in% ignore, ]
  P$day <- as.Date(P$ts, tz = ODK_TZ)
  P$day_no <- as.integer(P$day - day1) + 1L
  P <- P[P$day_no >= 1, ]
  in_box <- P$lon >= bb[['xmin']] - 0.02 & P$lon <= bb[['xmax']] + 0.02 & P$lat >= bb[['ymin']] - 0.02 & P$lat <= bb[['ymax']] + 0.02
  P <- P[P$team_name %in% homes$team_name | in_box, ]
  if (!any(P$team_name %in% homes$team_name[homes$role == 'area'])) stop('No GPS from teams of ', district, ' on these days.')
  P$ha_at <- ha$health_area[.in_poly(P$lon, P$lat, ha, epsg)]
  P$ta_at <- if (is.null(ta)) NA_character_ else ta$team_area[.in_poly(P$lon, P$lat, ta, epsg)]
  # cell: GTS's, else by location (rounds with no grid in GTS)
  P$cell <- ifelse(P$tgt_id %in% cells$tgt_id, P$tgt_id, NA_character_)
  no_cell <- which(is.na(P$tgt_id) & !is.na(P$ha_at))
  if (length(no_cell)) {
    gc <- g[g$tgt_id %in% cells$tgt_id, ]
    k <- .in_poly(P$lon[no_cell], P$lat[no_cell], gc, epsg)
    P$cell[no_cell] <- gc$tgt_id[k]
  }
  P <- dplyr::left_join(P, homes, by = 'team_name')
  days <- seq(day1, max(P$day), by = 'day')
  day_tbl <- data.frame(day = days, day_no = seq_along(days),
                        target = ifelse(seq_along(days) <= plan_days, pmin(1, seq_along(days) / plan_days), NA_real_))

  # ---- 1. Reporting -------------------------------------------------------------
  seen <- homes[homes$role == 'area' & !is.na(homes$team_no), ]
  ta_nos <- if (!is.null(ta) && nrow(ta)) split(.ta_no(ta$team_area), ta$health_area) else list()
  tc <- if (!is.null(team_counts) && nrow(team_counts)) team_counts[team_counts$district_name == district, ] else NULL
  expected <- dplyr::bind_rows(lapply(ha$health_area, function(h) {
    n <- base::sort(base::unique(stats::na.omit(ta_nos[[h]])))
    src <- 'team areas'
    k <- if (!is.null(tc)) which(tc$health_area_name == h) else integer(0)
    if (length(k)) { n <- seq_len(tc$n_teams[k[1]]); src <- 'field correction' }   # field count replaces the team areas
    else if (!length(n)) { n <- base::sort(base::unique(seen$team_no[seen$health_area == h])); src <- 'teams seen in the round' }
    if (length(n)) data.frame(health_area = h, team_no = n, team = sprintf('%s T%d', h, n), expected_from = src) else NULL
  }))
  rep_pts <- dplyr::count(P[P$role %in% 'area' & !is.na(P$team), ], team, day, name = 'points')
  reporting <- if (nrow(expected)) merge(expected, data.frame(day = days), by = NULL) else
    data.frame(health_area = character(0), team_no = integer(0), team = character(0), expected_from = character(0), day = as.Date(character(0)))
  reporting <- dplyr::left_join(reporting, rep_pts, by = c('team', 'day'))
  reporting$points[is.na(reporting$points)] <- 0L
  reporting$reported <- reporting$points > 0
  reporting <- dplyr::left_join(reporting, day_tbl[, c('day', 'day_no')], by = 'day')
  # codes of the district's health areas not among the expected teams (extra team numbers)
  extra <- dplyr::distinct(P[P$role %in% 'area' & !is.na(P$team) & !P$team %in% expected$team, c('health_area', 'team', 'team_name')])
  # codes with points in the district that match no health area here (unknown / test teams)
  unknown <- P[is.na(P$role) & !is.na(P$ha_at), ]
  unknown <- dplyr::summarise(dplyr::group_by(unknown, team_name = ifelse(is.na(team_name) | !nzchar(team_name), '(no code)', team_name)),
                              points = dplyr::n(), days = dplyr::n_distinct(day), .groups = 'drop')

  # ---- 2. Progress -------------------------------------------------------------------
  # each point's time: half the gap to the phone's previous point + half to its next (gaps capped at active_gap_min)
  P <- P[order(P$device_id, P$ts), ]
  n_p <- nrow(P)
  gp <- c(NA, as.numeric(diff(P$ts), units = 'mins')); gp[c(TRUE, P$device_id[-1] != P$device_id[-n_p])] <- NA
  gp <- pmin(gp, p$active_gap_min)
  P$minutes <- (ifelse(is.na(gp), 0, gp) + ifelse(is.na(c(gp[-1], NA)), 0, c(gp[-1], NA))) / 2
  vis <- P[P$valid & !is.na(P$cell) & (P$role %in% c('area', 'no_area') | is.na(P$role)), ]
  cell_time <- dplyr::summarise(dplyr::group_by(vis, tgt_id = cell, day_no), minutes = sum(minutes), .groups = 'drop')   # time in each area each day
  # a cell is visited on the day its GTS_VISIT_MIN_POINTS-th valid point (all teams, in time order) falls
  vo <- vis[order(vis$cell, vis$ts), c('cell', 'day_no')]
  nth <- vo[stats::ave(seq_len(nrow(vo)), vo$cell, FUN = seq_along) == GTS_VISIT_MIN_POINTS, ]
  cells$first_day <- as.integer(nth$day_no[match(cells$tgt_id, nth$cell)])
  cell_days <- base::unique(data.frame(tgt_id = vis$cell, day_no = vis$day_no))   # every day each cell had a valid point
  progress <- dplyr::bind_rows(lapply(base::split(cells, cells$health_area), function(c_h) {
    data.frame(health_area = c_h$health_area[1], day_no = day_tbl$day_no, day = day_tbl$day,
               cells = nrow(c_h), u5 = sum(c_h$u5_pop),
               geo = vapply(day_tbl$day_no, function(d) mean(!is.na(c_h$first_day) & c_h$first_day <= d), 0),
               pop = vapply(day_tbl$day_no, function(d) sum(c_h$u5_pop[!is.na(c_h$first_day) & c_h$first_day <= d]) / max(sum(c_h$u5_pop), 1e-9), 0))
  }))
  progress <- dplyr::left_join(progress, day_tbl[, c('day_no', 'target')], by = 'day_no')
  progress$behind_geo <- !is.na(progress$target) & 100 * progress$geo < 100 * progress$target - p$behind_pts
  progress$behind_pop <- !is.na(progress$target) & 100 * progress$pop < 100 * progress$target - p$behind_pts

  # ---- Per team-day tracks (area teams) --------------------------------------------------
  A <- P[P$role %in% 'area' & !is.na(P$team), ]
  A <- A[order(A$team, A$ts), ]
  xy <- sf::st_coordinates(sf::st_transform(sf::st_as_sf(A[, c('lon', 'lat')], coords = c('lon', 'lat'), crs = 4326), epsg))
  A$x <- xy[, 1]; A$y <- xy[, 2]
  td <- base::split(seq_len(nrow(A)), paste(A$team, A$day))
  own_ta_no <- function(team_no, h) if (is.na(team_no) || is.null(ta) || !nrow(ta)) NA_character_ else {
    k <- which(ta$health_area == h & .ta_no(ta$team_area) == team_no); if (length(k)) ta$team_area[k[1]] else NA_character_ }
  per <- dplyr::bind_rows(lapply(td, function(i) {
    a <- A[i, ]; n <- nrow(a)
    dt <- c(NA, as.numeric(diff(a$ts), units = 'mins'))
    dd <- c(NA, sqrt(diff(a$x)^2 + diff(a$y)^2))
    kmh <- ifelse(!is.na(dt) & dt > 0, dd / (dt * 60) * 3.6, NA)
    same_dev <- c(FALSE, a$device_id[-1] == a$device_id[-n])
    dt[!same_dev] <- NA; kmh[!same_dev] <- NA
    act <- !is.na(dt) & dt <= p$active_gap_min
    # longest stop: run of points within stop_m of the run's first point
    stop_min <- 0; s <- 1; stop_from <- stop_to <- a$ts[1]
    if (n > 1) for (j in 2:n) {
      if (sqrt((a$x[j] - a$x[s])^2 + (a$y[j] - a$y[s])^2) > p$stop_m || !same_dev[j]) s <- j
      else { m <- as.numeric(difftime(a$ts[j], a$ts[s], units = 'mins')); if (m > stop_min) { stop_min <- m; stop_from <- a$ts[s]; stop_to <- a$ts[j] } }
    }
    # longest gap between points (when)
    g <- if (n > 1 && any(!is.na(dt))) which.max(replace(dt, is.na(dt), -1)) else NA_integer_
    v <- a$valid
    own_ta <- own_ta_no(a$team_no[1], a$health_area[1])
    data.frame(team = a$team[1], health_area = a$health_area[1], team_no = a$team_no[1], day = a$day[1], day_no = a$day_no[1],
               codes = paste(base::sort(base::unique(a$team_name)), collapse = ', '), devices = length(base::unique(a$device_id)),
               points = n, valid_points = sum(v), invalid_share = 1 - mean(v),
               first = min(a$ts), last = max(a$ts),
               active_min = sum(dt[act], na.rm = TRUE),
               own_ha = if (sum(v)) mean(a$ha_at[v] %in% a$health_area[1]) else NA_real_,
               own_ta = if (sum(v) && !is.na(own_ta)) mean(a$ta_at[v] %in% own_ta) else NA_real_,
               outside_district = if (sum(v)) mean(is.na(a$ha_at[v])) else NA_real_,
               other_ha = { o <- a$ha_at[v & !is.na(a$ha_at) & a$ha_at != a$health_area[1]]
                            if (length(o)) names(base::sort(table(o), decreasing = TRUE))[1] else NA_character_ },
               drive_min = sum(dt[!is.na(kmh) & kmh > p$drive_kmh & kmh <= p$jump_kmh & act], na.rm = TRUE),
               walk_km = sum(dd[!is.na(kmh) & kmh <= p$drive_kmh], na.rm = TRUE) / 1000,
               max_gap_min = if (n > 1) max(c(0, dt), na.rm = TRUE) else NA_real_,
               gap_from = if (is.na(g)) a$ts[1] else a$ts[g - 1], gap_to = if (is.na(g)) a$ts[1] else a$ts[g],
               jumps = sum(!is.na(kmh) & kmh > p$jump_kmh),
               longest_stop_min = stop_min, stop_from = stop_from, stop_to = stop_to,
               stop_ha = { k <- which(a$ts == stop_from)[1]; a$ha_at[k] },
               cells_visited = sum(table(a$cell[v]) >= GTS_VISIT_MIN_POINTS),   # cells with enough of this team's valid points that day
               stringsAsFactors = FALSE)
  }))
  per$enough <- per$points >= p$min_points
  per$first_min <- as.numeric(format(per$first, '%H', tz = ODK_TZ)) * 60 + as.numeric(format(per$first, '%M', tz = ODK_TZ))
  per$last_min  <- as.numeric(format(per$last, '%H', tz = ODK_TZ)) * 60 + as.numeric(format(per$last, '%M', tz = ODK_TZ))
  med <- dplyr::summarise(dplyr::group_by(per[per$enough, ], day), med_active = stats::median(active_min),
                          med_first = stats::median(first_min), med_last = stats::median(last_min),
                          med_cells = stats::median(cells_visited), med_walk = stats::median(walk_km), .groups = 'drop')
  per <- dplyr::left_join(per, med, by = 'day')

  # ---- 3. Location ----------------------------------------------------------------------
  location <- per[, c('team', 'health_area', 'day', 'day_no', 'valid_points', 'own_ha', 'own_ta', 'other_ha', 'outside_district')]
  location$flag_ha <- !is.na(location$own_ha) & location$own_ha < p$own_ha_min
  location$flag_ta <- !is.na(location$own_ta) & location$own_ta < p$own_ta_min

  # ---- 4. Activity -----------------------------------------------------------------------
  activity <- per[, c('team', 'health_area', 'day', 'day_no', 'points', 'first', 'last', 'active_min', 'med_active', 'first_min', 'last_min',
                      'med_first', 'med_last', 'enough')]
  planned <- activity$enough & activity$day_no <= plan_days
  activity$flag_low   <- planned & activity$active_min < p$active_low * activity$med_active
  activity$flag_late  <- planned & activity$first_min > activity$med_first + p$late_start_min
  activity$flag_early <- planned & activity$last_min < activity$med_last - p$early_end_min

  # ---- 5. Route ----------------------------------------------------------------------------
  route <- per[, c('team', 'health_area', 'day', 'day_no', 'points', 'valid_points', 'drive_min', 'walk_km', 'med_walk', 'max_gap_min', 'gap_from', 'gap_to',
                   'jumps', 'longest_stop_min', 'stop_from', 'stop_to', 'stop_ha', 'cells_visited', 'med_cells', 'invalid_share', 'enough')]
  route$flag_drive   <- route$enough & route$drive_min > p$drive_max_min
  route$flag_gap     <- route$enough & !is.na(route$max_gap_min) & route$max_gap_min > p$gap_max_min
  route$flag_jumps   <- route$enough & route$jumps >= p$jump_max
  route$flag_stop    <- route$enough & route$longest_stop_min > p$stop_max_min
  route$flag_cells   <- route$enough & route$cells_visited < p$cells_low * route$med_cells
  route$flag_invalid <- route$enough & route$invalid_share > p$invalid_max

  # ---- Flags (one row per finding) ------------------------------------------------------------
  pct <- function(x) sprintf('%.0f%%', 100 * x)
  hm <- function(m) sprintf('%02d:%02d', m %/% 60, round(m %% 60))
  tm <- function(t) format(t, '%H:%M', tz = ODK_TZ)
  dur <- function(m) ifelse(m < 60, sprintf('%.0f min', m), sprintf('%dh%02d', as.integer(m %/% 60), as.integer(round(m %% 60))))
  short_ha <- function(x) sub(' (Health Center|Health Centre|Coordination Site|HC)$', '', x)
  # detail: what happened, concretely (times, durations, numbers) -- the note is the team + detail;
  # sev: how bad, to show the worst first in summaries
  f <- list()
  add <- function(d, check, indicator, value, limit, detail, sev, team = d$team) if (nrow(d)) f[[length(f) + 1]] <<- data.frame(
    district = district, health_area = d$health_area, team = team %||% NA_character_, day = d$day, day_no = d$day_no,
    check = check, indicator = indicator, value = value, limit = limit, detail = detail,
    note = ifelse(is.na(team), detail, paste0(team, ': ', detail)), sev = sev, stringsAsFactors = FALSE)
  # Missing teams and short days are findings on planned days only (mop-up teams are chosen day by day)
  r <- reporting[!reporting$reported & reporting$day_no <= plan_days, ]
  add(r, 'reporting', 'no GPS', '0 points', '> 0', rep('no GPS', nrow(r)), rep(1, nrow(r)))
  b <- progress[progress$behind_geo | progress$behind_pop, ]
  add(b, 'progress', 'coverage behind plan', sprintf('geo %s, population %s', pct(b$geo), pct(b$pop)), sprintf('plan %s', pct(b$target)),
      sprintf('pop %s, geo %s (plan %s)', pct(b$pop), pct(b$geo), pct(b$target)),
      b$target - pmin(b$geo, b$pop), team = rep(NA_character_, nrow(b)))
  l <- location[location$flag_ha, ]
  add(l, 'location', 'outside own HA', pct(l$own_ha), sprintf('>= %s', pct(p$own_ha_min)),
      sprintf('%s%s', pct(l$own_ha),
              ifelse(is.na(l$other_ha), '', paste0(', mostly ', short_ha(l$other_ha)))), 1 - l$own_ha)
  l <- location[location$flag_ta & !location$flag_ha, ]
  add(l, 'location', 'outside own TA', pct(l$own_ta), sprintf('>= %s', pct(p$own_ta_min)),
      pct(l$own_ta), 1 - l$own_ta)
  a <- activity[activity$flag_low, ]
  add(a, 'activity', 'short day', dur(a$active_min), sprintf('>= %s (half the median)', dur(p$active_low * a$med_active)),
      sprintf('%s active, %s–%s (median %s)', dur(a$active_min), tm(a$first), tm(a$last), dur(a$med_active)),
      1 - a$active_min / a$med_active)
  a <- activity[activity$flag_late, ]
  add(a, 'activity', 'late start', hm(a$first_min), sprintf('<= %s', hm(a$med_first + p$late_start_min)),
      sprintf('%s (median %s)', hm(a$first_min), hm(a$med_first)),
      a$first_min - a$med_first)
  a <- activity[activity$flag_early, ]
  add(a, 'activity', 'early stop', hm(a$last_min), sprintf('>= %s', hm(a$med_last - p$early_end_min)),
      sprintf('%s (median %s)', hm(a$last_min), hm(a$med_last)),
      a$med_last - a$last_min)
  x <- route[route$flag_drive, ]
  add(x, 'route', 'driving', dur(x$drive_min), sprintf('<= %s', dur(p$drive_max_min)),
      dur(x$drive_min), x$drive_min)
  x <- route[route$flag_gap, ]
  add(x, 'route', 'GPS gap', dur(x$max_gap_min), sprintf('<= %s', dur(p$gap_max_min)),
      sprintf('%s–%s (%s)', tm(x$gap_from), tm(x$gap_to), dur(x$max_gap_min)), x$max_gap_min)
  x <- route[route$flag_jumps, ]
  add(x, 'route', 'GPS jumps', as.character(x$jumps), sprintf('< %d', p$jump_max),
      as.character(x$jumps), x$jumps)
  x <- route[route$flag_stop, ]
  add(x, 'route', 'long stop', dur(x$longest_stop_min), sprintf('<= %s', dur(p$stop_max_min)),
      sprintf('%s–%s (%s)%s', tm(x$stop_from), tm(x$stop_to), dur(x$longest_stop_min),
              ifelse(is.na(x$stop_ha), ', outside district', ifelse(x$stop_ha == x$health_area, '', paste0(', in ', short_ha(x$stop_ha))))),
      x$longest_stop_min)
  x <- route[route$flag_cells, ]
  add(x, 'route', 'little ground', as.character(x$cells_visited), 'quarter of the median',
      sprintf('%d %s, %.1f km (median %.0f, %.1f km)', x$cells_visited,
              ifelse(x$cells_visited == 1, 'area', 'areas'), x$walk_km, x$med_cells, x$med_walk),
      1 - x$cells_visited / pmax(x$med_cells, 1))
  x <- route[route$flag_invalid, ]
  add(x, 'route', 'invalid GPS', pct(x$invalid_share), sprintf('<= %s', pct(p$invalid_max)),
      sprintf('%s of %d points', pct(x$invalid_share), x$points), x$invalid_share)
  flags <- dplyr::bind_rows(f)
  if (!nrow(flags)) flags <- data.frame(district = character(0), health_area = character(0), team = character(0), day = as.Date(character(0)),
                                        day_no = integer(0), check = character(0), indicator = character(0), value = character(0),
                                        limit = character(0), detail = character(0), note = character(0), sev = numeric(0))
  flags <- flags[order(flags$day_no, flags$health_area, match(flags$check, names(CHECKS)), flags$team), ]

  # ---- Summary: per health area and day, the number of findings per check ----------------------
  grid_hd <- expand.grid(health_area = base::sort(ha$health_area), day_no = day_tbl$day_no, stringsAsFactors = FALSE)
  for (k in names(CHECKS)) {
    n <- dplyr::count(flags[flags$check == k, ], health_area, day_no)
    grid_hd[[k]] <- n$n[match(paste(grid_hd$health_area, grid_hd$day_no), paste(n$health_area, n$day_no))] %|0% 0L
  }
  rp <- dplyr::summarise(dplyr::group_by(reporting, health_area, day_no), expected = dplyr::n(), reported = sum(reported), .groups = 'drop')
  grid_hd <- dplyr::left_join(grid_hd, rp, by = c('health_area', 'day_no'))
  grid_hd <- dplyr::left_join(grid_hd, progress[, c('health_area', 'day_no', 'geo', 'pop', 'target')], by = c('health_area', 'day_no'))
  grid_hd$day <- day_tbl$day[grid_hd$day_no]

  list(district = district, day1 = day1, plan_days = plan_days, days = day_tbl, params = p, teams = homes, expected = expected,
       extra_teams = extra, unknown_teams = unknown, cells = cells, cell_days = cell_days, cell_time = cell_time, reporting = reporting, progress = progress,
       location = location, activity = activity, route = route, flags = flags, summary = grid_hd,
       points = P[, c('point_id', 'device_id', 'team_name', 'team', 'health_area', 'ts', 'day', 'day_no', 'lon', 'lat', 'accuracy_m', 'valid', 'cell', 'ha_at', 'ta_at')])
}

`%|0%` <- function(a, b) ifelse(is.na(a), b, a)

# --- District message (Admin > Send) ---------------------------------------------------
SEND_MIN_POINTS <- 30    # teams with fewer valid points to date are not listed as working outside
SEND_MOSTLY     <- 0.5   # "mostly outside": more than this share of a team's valid points to date

#' Per health area of one district's checks (`r`, an element of
#' ta_round()$results), days 1..`upto` (campaign day number): data.frame(
#' health_area, cells, visited, geo_pct (cumulative), has_data,
#' teams_expected, teams_all_days (reported every planned day so far),
#' missing ("T3 (day 2); T7 (days 1, 2)"), out_district, out_ha (teams with
#' more than SEND_MOSTLY of their valid points to date outside the district /
#' their health area, among those with SEND_MIN_POINTS or more)). Text
#' columns are '' when there is none.
ta_send_summary <- function(r, upto) {
  upto <- min(as.integer(upto), max(r$days$day_no))
  short <- function(team) sub('^.* (T[0-9]+)$', '\\1', team)
  days_txt <- function(d) if (length(d) == 1) sprintf('day %d', d) else sprintf('days %s', paste(d, collapse = ', '))
  rep <- r$reporting[r$reporting$day_no <= min(upto, r$plan_days), ]
  loc <- r$location[r$location$day_no <= upto & r$location$valid_points > 0, ]
  # each team's share of valid points to date in its own health area / outside the district
  w <- loc$valid_points
  tl <- dplyr::summarise(dplyr::group_by(data.frame(team = loc$team, health_area = loc$health_area, w = w,
                                                    own = loc$own_ha * w, outd = loc$outside_district * w,
                                                    other = loc$other_ha, ow = (1 - loc$own_ha - loc$outside_district) * w),
                                         team, health_area),
                         vp = sum(w), own = sum(own) / vp, outd = sum(outd) / vp,
                         other = { o <- tapply(ow, other, sum); if (length(o)) names(o)[which.max(o)] else NA_character_ }, .groups = 'drop')
  tl <- tl[tl$vp >= SEND_MIN_POINTS, ]
  pct <- function(x) sprintf('%.0f%%', 100 * x)
  short_ha <- function(x) sub(' (Health Center|Health Centre|Coordination Site|HC)$', '', x)
  dplyr::bind_rows(lapply(base::sort(base::unique(r$progress$health_area)), function(h) {
    pr <- r$progress[r$progress$health_area == h & r$progress$day_no == upto, ]
    rh <- rep[rep$health_area == h, ]
    miss <- rh[!rh$reported, ]
    mt <- base::sort(base::unique(miss$team_no))
    miss_txt <- paste(sprintf('T%d (%s)', mt, vapply(mt, function(n) days_txt(base::sort(miss$day_no[miss$team_no == n])), '')),
                      collapse = '; ')
    th <- tl[tl$health_area %in% h, ]
    th <- th[order(suppressWarnings(as.integer(sub('^.*T([0-9]+)$', '\\1', th$team))), th$team), ]   # T2 before T10
    od <- th[th$outd > SEND_MOSTLY, ]
    oh <- th[!th$team %in% od$team & 1 - th$own > SEND_MOSTLY, ]
    data.frame(health_area = h, cells = pr$cells[1] %||% 0L, visited = round((pr$geo[1] %||% 0) * (pr$cells[1] %||% 0)),
               geo_pct = 100 * (pr$geo[1] %||% NA_real_), has_data = any(rh$reported),
               teams_expected = length(base::unique(rh$team)),
               teams_all_days = sum(tapply(rh$reported, rh$team, all)),
               missing = miss_txt,
               out_district = paste(sprintf('%s (%s)', short(od$team), pct(od$outd)), collapse = '; '),
               out_ha = paste(sprintf('%s (%s)', short(oh$team), pct(1 - oh$own)), collapse = '; '),
               stringsAsFactors = FALSE)
  }))
}
