# =============================================================================
# gts.R -- missed places from GTS (Geospatial Tracking System) data
#
# Vaccine Buddy GPS comes straight from the GTS OData API
# (https://gts.health/fastapi/odata/v1/, GTS_USER / GTS_PASSWORD in .env):
#   track/<round>      every GPS point, with the GTS targeted area (grid
#                      cell) it falls in (Targeted_Area_ID)
#   raw_track/<round>  the same points (same id) with GTS's Valid flag:
#                      1 = within the round's speed rules, not suspicious
# Both are read in windows of one Somalia day (raw_track allows <= 24 h)
# and joined on the point id.
#
# Missed places are the GTS targeted areas themselves -- the grid uploaded
# to GTS for the round (data/gts_grids/, linked to a campaign in
# rounds.csv). A cell is visited once teams have recorded at least
# GTS_VISIT_MIN_POINTS (2) valid track points inside it, all teams and days
# together (from 2026-11-30; it was 1 before, GTS's own rule, which has no
# minimum time in a cell). Every unvisited cell is a missed place, with the
# grid's own under-5 estimate (est_pop), health area and team area. Points
# from ignored teams (Admin > Teams, e.g. FETP monitors) don't count.
#
# Days: the app asks for Somalia local days; GTS's own dashboard counts
# UTC days, so the two can differ by the 3 hours either side of midnight.
# =============================================================================

GTS_ODATA    <- 'https://gts.health/fastapi/odata/v1/'
GTS_GRID_DIR <- Sys.getenv('GTS_GRID_DIR', 'data/gts_grids')
GTS_CACHE_AFTER_H <- 48   # a day read from GTS this long after it ended is final: saved copy used from then on (late uploads before then)
GTS_VISIT_MIN_POINTS <- 2L   # a targeted area (cell) is visited once it has this many valid track points (all teams, cumulative)

.gts_req <- function(url) {
  user <- Sys.getenv('GTS_USER'); pw <- Sys.getenv('GTS_PASSWORD')
  if (!nzchar(user) || !nzchar(pw)) stop('GTS_USER / GTS_PASSWORD are not set in .env.')
  httr2::request(url) |>
    httr2::req_auth_basic(user, pw) |>
    httr2::req_headers(Prefer = 'odata.maxpagesize=50000') |>
    httr2::req_timeout(900) |>
    httr2::req_retry(max_tries = 4, backoff = function(i) 5 * i,
                     is_transient = function(r) httr2::resp_status(r) %in% c(429, 500, 502, 503, 504)) |>
    httr2::req_error(body = function(r) if (httr2::resp_status(r) == 401)
      'GTS refused the login: the account needs "API access" and must belong to the organization that owns the round.')
}

#' GET an OData entity set, following @odata.nextLink. A data.frame (0 rows
#' if empty).
gts_get <- function(path, query = list()) {
  req <- .gts_req(paste0(GTS_ODATA, path))
  if (length(query)) req <- httr2::req_url_query(req, !!!query)
  pages <- list()
  repeat {
    b <- httr2::resp_body_json(httr2::req_perform(req), simplifyVector = TRUE)
    if (NROW(b$value) > 0) pages[[length(pages) + 1]] <- as.data.frame(b$value)
    nxt <- b[['@odata.nextLink']]
    if (is.null(nxt)) break
    req <- .gts_req(nxt)
  }
  dplyr::bind_rows(pages)
}

# GTS times: 2026-11-22T13:51:01.0000000+00:00 (track) or ...000000Z (raw_track), UTC
.gts_time <- function(x) as.POSIXct(sub('(Z|[+-]00:?00)$', '', x), format = '%Y-%m-%dT%H:%M:%OS', tz = 'UTC')
.iso_utc  <- function(t) format(t, '%Y-%m-%dT%H:%M:%SZ', tz = 'UTC')

# --- Campaign -> GTS round and grid ------------------------------------------

#' The GTS round and grid linked to a campaign (data/gts_grids/rounds.csv:
#' campaign_id, tracking_round_id, grid_file, gts_guid, day1 = campaign day 1,
#' plan_days = days with a coverage target, the rest being mop-up), or NULL.
#' A grid can serve another round's boundaries (Aug 2026 uses the Nov grid).
gts_round_for <- function(campaign_id) {
  f <- file.path(GTS_GRID_DIR, 'rounds.csv')
  if (!file.exists(f)) return(NULL)
  r <- utils::read.csv(f, stringsAsFactors = FALSE, colClasses = 'character')
  r <- r[r$campaign_id %in% campaign_id, ]
  if (nrow(r) == 0) return(NULL)
  val <- function(k) if (!is.null(r[[k]]) && !is.na(r[[k]][1]) && nzchar(r[[k]][1])) r[[k]][1]
  list(round_id = as.integer(r$tracking_round_id[1]), grid_file = file.path(GTS_GRID_DIR, r$grid_file[1]),
       guid = val('gts_guid'), day1 = if (!is.null(val('day1'))) as.Date(val('day1')),
       plan_days = as.integer(val('plan_days') %||% 4L))
}

# --- GTS map links, one per health area ------------------------------------------
# The round's public map (no sign-in; `guid` is its public link key, in
# rounds.csv -- anyone with it can view the whole round), opened on one
# health area, cumulative over the round so far: tracks, and targeted areas
# visited / not visited. The same link shows the latest picture every day.
# Each health area's GTS ID can't be worked out from the grid (GTS numbers
# its areas in its own order), so they are kept in
# data/gts_grids/gts_area_ids_<round>.csv (district, health_area, gts_id):
# filled from a GTS export, and added to from the track points, which carry
# their health area's ID.

gts_area_ids_file <- function(round_id) file.path(GTS_GRID_DIR, sprintf('gts_area_ids_%d.csv', as.integer(round_id)))

#' data.frame(district, health_area, gts_id) for the round (0 rows if none).
gts_area_ids <- function(round_id) {
  f <- gts_area_ids_file(round_id)
  if (!file.exists(f)) return(data.frame(district = character(0), health_area = character(0), gts_id = character(0)))
  utils::read.csv(f, stringsAsFactors = FALSE, colClasses = 'character')
}

#' Add the health area IDs that GTS track points carry (gts_get('track/..')
#' rows, or anything with BanadirDistrictsNov2026_Label-style columns) to
#' the round's file. Returns the number added. (On shinyapps.io the file is
#' rewritten only until the app restarts -- the deployed copy is the base.)
gts_learn_area_ids <- function(round_id, track) {
  dcol <- grep('^Banadir?District.*_Label$|District.*_Label$', names(track), value = TRUE)[1]
  hcol <- grep('HealthArea.*_Label$', names(track), value = TRUE)[1]
  icol <- grep('HealthArea.*_ID$', names(track), value = TRUE)[1]
  if (anyNA(c(dcol, hcol, icol))) return(0L)
  new <- unique(data.frame(district = track[[dcol]], health_area = track[[hcol]], gts_id = as.character(track[[icol]])))
  new <- new[!is.na(new$gts_id) & nzchar(new$gts_id), ]
  old <- gts_area_ids(round_id)
  add <- new[!paste(new$district, new$health_area) %in% paste(old$district, old$health_area), ]
  if (nrow(add)) tryCatch(utils::write.csv(rbind(old, add), gts_area_ids_file(round_id), row.names = FALSE),
                          error = function(e) message('[gts ids] ', conditionMessage(e)))
  nrow(add)
}

# --- GTS's own geocoverage per health area ------------------------------------------
# The same figures the GTS map shows: for each health area, the targeted
# areas visited at least once so far (cumulative over the round) / all its
# targeted areas, and whether any team reported there. Read the way the GTS
# map reads them -- signed in with our own account (GTS_USER), from GTS's
# internal map API (not the documented OData one, whose health area table
# times out for this round), so it may change:
#   GraphQL trackingRound -> stack and base layers; layerFeatures -> the
#   districts; /api/stacks/<stack>/layers/<health area layer>/features/
#   indicators?parent_feature_id=<district> -> each health area's indicators
# Indicator 1 is geocoverage: per-day rows with operand 1 and f_d (first
# visit) TRUE count newly visited areas; the row with no day and operand 2
# is the number of areas. Indicator 19 is teams reporting.

.gts_api <- new.env()
.gts_token <- function() {
  if (!is.null(.gts_api$tok) && Sys.time() < .gts_api$tok_until) return(.gts_api$tok)
  r <- httr2::request('https://gts.health/auth/realms/gts/protocol/openid-connect/token') |>
    httr2::req_body_form(client_id = 'dashboard', grant_type = 'password',
                         username = Sys.getenv('GTS_USER'), password = Sys.getenv('GTS_PASSWORD')) |>
    httr2::req_error(is_error = function(r) FALSE) |> httr2::req_perform()
  if (httr2::resp_status(r) != 200) stop('GTS sign-in failed (HTTP ', httr2::resp_status(r), ').')
  b <- httr2::resp_body_json(r)
  .gts_api$tok <- b$access_token
  .gts_api$tok_until <- Sys.time() + (b$expires_in %||% 300) - 30
  .gts_api$tok
}
.gts_gql <- function(q) {
  x <- httr2::resp_body_json(httr2::request('https://gts.health/graphql') |> httr2::req_auth_bearer_token(.gts_token()) |>
                               httr2::req_body_json(list(query = q)) |> httr2::req_timeout(120) |> httr2::req_perform(), simplifyVector = TRUE)
  if (!is.null(x$errors)) stop('GTS: ', paste(x$errors$message, collapse = '; '))
  x$data
}
#' A round's first and last day as set in GTS: list(start, end) (dates), kept per app process.
gts_round_dates <- function(round_id) {
  key <- paste0('dates_', round_id)
  if (is.null(.gts_api[[key]])) {
    tr <- .gts_gql(sprintf('{ trackingRound(id: %d) { startDate endDate } }', as.integer(round_id)))$trackingRound
    if (is.null(tr)) stop('GTS tracking round ', round_id, ' is not visible to this GTS account.')
    .gts_api[[key]] <- list(start = as.Date(substr(tr$startDate, 1, 10)), end = as.Date(substr(tr$endDate, 1, 10)))
  }
  .gts_api[[key]]
}

#' The round's stack: list(stack, district_layer, ha_layer, districts = data.frame(id, label)), kept per app process.
.gts_layers <- function(round_id) {
  key <- paste0('layers_', round_id)
  if (!is.null(.gts_api[[key]])) return(.gts_api[[key]])
  tr <- .gts_gql(sprintf('{ trackingRound(id: %d) { stack { id baseLayers { id name } } } }', as.integer(round_id)))$trackingRound
  if (is.null(tr)) stop('GTS tracking round ', round_id, ' is not visible to this GTS account.')
  bl <- tr$stack$baseLayers
  k <- grep('health area', bl$name, ignore.case = TRUE)[1]
  if (is.na(k) || k < 2) stop('No health area layer found in GTS round ', round_id, '.')
  d <- .gts_gql(sprintf('{ layerFeatures(layerId: %s) { features { id label } } }', bl$id[k - 1]))$layerFeatures$features
  .gts_api[[key]] <- list(stack = tr$stack$id, district_layer = bl$id[k - 1], ha_layer = bl$id[k], districts = d)
  .gts_api[[key]]
}

#' GTS's geocoverage for every health area of a district, cumulative over the
#' round so far (or up to the Somalia date `to`): data.frame(health_area, gts_id,
#' visited, cells, geo_pct, teams, has_data). `round`: gts_round_for().
gts_geocoverage <- function(round, district, to = NULL) {
  L <- .gts_layers(round$round_id)
  did <- L$districts$id[match(district, L$districts$label)]
  if (is.na(did)) stop('District "', district, '" not found in GTS round ', round$round_id, '.')
  x <- httr2::resp_body_json(
    httr2::request(sprintf('https://gts.health/api/stacks/%s/layers/%s/features/indicators', L$stack, L$ha_layer)) |>
      httr2::req_url_query(parent_feature_id = did) |> httr2::req_auth_bearer_token(.gts_token()) |>
      httr2::req_timeout(120) |> httr2::req_perform(), simplifyVector = TRUE)
  if (NROW(x) == 0) stop('GTS returned no health areas for ', district, '.')
  ind_val <- function(inds, id, rows) {
    k <- which(inds$id == id); if (!length(k)) return(0)
    d <- inds$days[[k]]; if (NROW(d) == 0) return(0)
    keep <- rows(d)
    if (!is.null(to)) keep <- keep & (is.na(d$d) | as.Date(substr(d$d, 1, 10)) <= as.Date(to))   # daily rows up to `to`
    sum(d$val[keep], na.rm = TRUE)
  }
  out <- do.call(rbind, lapply(seq_along(x$f_id), function(i) {
    inds <- x$inds[[i]]
    data.frame(gts_id = as.character(x$f_id[i]),
               visited = ind_val(inds, 1, function(d) !is.na(d$d) & d$o_id == 1 & d$f_d %in% TRUE & d$acc %in% TRUE),
               cells   = ind_val(inds, 1, function(d) is.na(d$d) & d$o_id == 2),
               teams   = max(0, ind_val(inds, 19, function(d) !is.na(d$d) & d$o_id == 1 & d$f_d %in% TRUE & d$acc %in% TRUE)))
  }))
  ids <- gts_area_ids(round$round_id)
  ids <- ids[ids$district == district, ]
  out$health_area <- ids$health_area[match(out$gts_id, ids$gts_id)]
  miss <- is.na(out$health_area)   # an area not in the ID file (run scripts/fetch_gts_area_ids.R)
  if (any(miss)) out$health_area[miss] <- paste('GTS area', out$gts_id[miss])
  out$geo_pct <- ifelse(out$cells > 0, 100 * out$visited / out$cells, NA_real_)
  out$has_data <- out$teams > 0 | out$visited > 0
  out[order(out$health_area), c('health_area', 'gts_id', 'visited', 'cells', 'geo_pct', 'teams', 'has_data')]
}

#' A health area's GTS map link, or NA if its GTS ID (or the round's public
#' key) isn't known yet.
gts_map_link <- function(round, district, health_area) {
  ids <- gts_area_ids(round$round_id)
  id <- ids$gts_id[match(paste(district, health_area), paste(ids$district, ids$health_area))]
  if (is.null(round$guid)) return(rep(NA_character_, length(health_area)))
  ifelse(is.na(id), NA_character_,
         sprintf('https://gts.health/map?tr=%d&guid=%s&lvl=2&area_parent_id=%s&view_by=Areas', round$round_id, round$guid, id))
}

.grid_cache <- new.env()
#' A round's targeted-area grid (the shapefile zip uploaded to GTS), read
#' once per app process: sf (EPSG:4326) with tgt_id, tgt_name, district,
#' health_area, team_area, cell_no, u5_pop (= est_pop), lon/lat (a point
#' inside the cell, for directions).
gts_grid <- function(grid_file) {
  if (!is.null(.grid_cache[[grid_file]])) return(.grid_cache[[grid_file]])
  if (!file.exists(grid_file)) stop('Targeted-area grid not found: ', grid_file)
  g <- sf::st_read(if (grepl('[.]zip$', grid_file)) paste0('/vsizip/', grid_file) else grid_file, quiet = TRUE)
  g <- sf::st_zm(sf::st_transform(g, 4326))
  bad <- !sf::st_is_valid(g)   # repair only the few that need it (all 15k at once takes ~30 s)
  if (any(bad)) sf::st_geometry(g)[bad] <- sf::st_make_valid(sf::st_geometry(g)[bad])
  g <- sf::st_sf(tgt_id = g$tgt_id, tgt_name = g$tgt_name, district = g$district, health_area = g$ha_name,
                 team_area = g$ta_name, cell_no = sub('^.*/\\s*', '', g$tgt_name), u5_pop = as.numeric(g$est_pop),
                 geometry = sf::st_cast(sf::st_geometry(g), 'MULTIPOLYGON'))
  pt <- sf::st_coordinates(suppressWarnings(sf::st_point_on_surface(sf::st_geometry(g))))
  g$lon <- pt[, 1]; g$lat <- pt[, 2]
  .grid_cache[[grid_file]] <- g
  g
}

# --- Track points --------------------------------------------------------------

.day_cache <- new.env()
.gts_db_ok <- function() exists('vb_pool', inherits = TRUE) && !is.null(get('vb_pool', inherits = TRUE))

#' Whether this process reads track points from GTS itself. Only the VM's
#' scripts/gts_sync.R does (GTS_FETCH=1); the app never calls GTS for
#' points -- it reads what the VM saved in the database.
.gts_fetch_on <- function() identical(Sys.getenv('GTS_FETCH'), '1')

#' One Somalia local day of a round's track points, joined to GTS's Valid
#' flag.
#' In the app: read from the database (gts_points), as saved by the VM's
#' cron job (scripts/gts_sync.R); NULL if nothing is saved for the day.
#' With GTS_FETCH=1 (the VM; scripts): saved in the database the first
#' time it is read from GTS; a day read GTS_CACHE_AFTER_H or more after it
#' ended is final and comes from the database from then on; a more recent
#' one is read from GTS again (late uploads) and its saved copy replaced;
#' force = TRUE always reads GTS. Without the database every day is read
#' from GTS. Final days are kept in memory either way.
.gts_day <- function(round_id, day, force = FALSE, raw = FALSE) {
  key <- paste(round_id, day)
  if (!force && !is.null(.day_cache[[key]])) return(.day_cache[[key]])
  from <- as.POSIXct(format(day), tz = ODK_TZ); to <- as.POSIXct(format(day + 1), tz = ODK_TZ)
  final_after <- to + GTS_CACHE_AFTER_H * 3600
  keep <- function(out) { if (Sys.time() > final_after) .day_cache[[key]] <- out %||% data.frame(); out }
  db <- .gts_db_ok()
  if (!.gts_fetch_on() && !force) {
    if (!db) stop('No database connection: team GPS can\'t be loaded.')
    st <- vb_gts_day_status(round_id, day)
    if (is.null(st)) return(NULL)                       # the VM hasn't saved this day (yet)
    out <- vb_gts_load_points(round_id, from, to)
    if (st$pulled_at >= final_after) .day_cache[[key]] <- out   # final: the VM won't change it again
    return(if (nrow(out)) out else NULL)
  }
  if (db && !force) {
    st <- tryCatch(vb_gts_day_status(round_id, day), error = function(e) { message('[gts db] ', conditionMessage(e)); db <<- FALSE; NULL })
    if (!is.null(st) && st$pulled_at >= final_after) {
      out <- tryCatch(vb_gts_load_points(round_id, from, to), error = function(e) { message('[gts db] ', conditionMessage(e)); NULL })
      if (!is.null(out)) return(keep(if (nrow(out)) out else NULL))
    }
  }
  w <- sprintf('GPS_Timestamp_UTC ge %s and GPS_Timestamp_UTC lt %s', .iso_utc(from), .iso_utc(to))
  # every field: the area-layer fields are named after each round's layers
  # (BanadirHealthAreasNov2026_ID in Nov 2026, SOMBenadirGarasbaleyHealthAreas_ID in Aug)
  tr <- gts_get(sprintf('track/%d', round_id), list(`$filter` = w))
  # the health areas' GTS IDs, for the GTS map links
  if (nrow(tr)) tryCatch(gts_learn_area_ids(round_id, tr), error = function(e) message('[gts ids] ', conditionMessage(e)))
  # raw_track: only id + Valid (its other fields repeat track's), unless raw = TRUE (gts_archive_day: all fields kept)
  rw <- gts_get(sprintf('raw_track/%d', round_id), if (raw) list(`$filter` = w) else list(`$filter` = w, `$select` = 'id,Valid'))
  # every track point is kept with all its fields (gts_raw); raw_track too when raw = TRUE
  if (db) for (s in if (raw) list(list('track', tr), list('raw_track', rw)) else list(list('track', tr)))
    tryCatch(vb_gts_save_raw(round_id, s[[1]], s[[2]], 'GPS_Timestamp_UTC'),
             error = function(e) message('[gts db] could not save ', s[[1]], ' ', key, ': ', conditionMessage(e)))
  out <- if (nrow(tr) == 0) NULL else {
    data.frame(point_id = tr$id, device_id = tr$IMEI, team_name = tr$Team_Code,
               ts = lubridate::with_tz(.gts_time(tr$GPS_Timestamp_UTC), ODK_TZ),
               lon = as.numeric(tr$Lon), lat = as.numeric(tr$Lat), accuracy_m = as.numeric(tr$Accuracy),
               speed_mps = as.numeric(tr$Speed_mps),
               tgt_id = { t <- as.character(tr$Targeted_Area_ID %||% rep(NA, nrow(tr)))   # (none in rounds with no grid)
                          ifelse(is.na(t) | t == '', NA_character_, t) },
               valid = tr$id %in% rw$id[as.integer(rw$Valid) %in% 1L],
               stringsAsFactors = FALSE)
  }
  # GTS can return the same point twice (paging overlap)
  if (!is.null(out)) out <- out[!duplicated(out$point_id), ]
  if (db) tryCatch(vb_gts_save_day(round_id, day, from, to, out), error = function(e) message('[gts db] could not save ', key, ': ', conditionMessage(e)))
  keep(out)
}

#' Save everything GTS has for one Somalia local day of a round into the
#' database: track and raw_track (via .gts_day, which also refreshes
#' gts_points) and every ODK form of the round (Vaccine Buddy events and
#' temperature), all fields, in gts_raw. Forms are read in 3-hour blocks.
#' Form times (Submitted_at_localized) are UTC despite the name.
gts_archive_day <- function(round_id, day, say = function(...) { cat(..., '\n', sep = ''); flush.console() }) {
  day <- as.Date(day)

  say(format(day), ': track + raw_track ...')
  pts <- .gts_day(round_id, day, force = TRUE, raw = TRUE)
  say(format(day), ': track ', NROW(pts), ' points saved')
  forms <- gts_get('odk_table_names')
  forms <- forms[as.integer(forms$tracking_round_id) == as.integer(round_id), ]
  from <- as.POSIXct(format(day), tz = ODK_TZ)
  blocks <- from + (0:7) * 3 * 3600
  for (f in seq_len(nrow(forms))) {
    path <- sprintf('odk/%d_%d', as.integer(round_id), as.integer(forms$form_id[f])); n <- 0
    for (b in seq_along(blocks)) {
      x <- gts_get(path, list(`$filter` = sprintf('Submitted_at_localized ge %s and Submitted_at_localized lt %s',
                                                    .iso_utc(blocks[b]), .iso_utc(blocks[b] + 3 * 3600))))
      n <- n + vb_gts_save_raw(round_id, paste0('odk_', forms$form_id[f]), x, 'Submitted_at_localized')
      say(format(day), ': ', forms$form_name[f], ' block ', b, '/8, ', NROW(x), ' rows (', n, ' so far)')
    }
  }
  invisible(TRUE)
}

#' A round's track points for Somalia local days date_from..date_to:
#' point_id, device_id, team_name, ts (ODK_TZ), lon, lat, accuracy_m,
#' speed_mps, tgt_id (GTS targeted area, NA outside them), valid (GTS).
gts_points <- function(round_id, date_from, date_to, progress = function(i, n, day) NULL) {
  days <- seq(as.Date(date_from), as.Date(date_to), by = 'day')
  parts <- lapply(seq_along(days), function(i) { progress(i, length(days), days[i]); .gts_day(round_id, days[i]) })
  out <- dplyr::bind_rows(Filter(function(x) !is.null(x) && nrow(x) > 0, parts))
  if (nrow(out) == 0) return(out)
  out[order(out$device_id, out$ts), ]
}

#' A campaign's GTS track points inside `bb` (sf bbox, already padded) for the
#' days, ready for track_lines() / add_tracks(): valid and accurate only
#' (map_points), ignored teams left out. NULL if the campaign has no GTS round
#' or there are no points.
gts_area_tracks <- function(campaign_id, date_from, date_to, bb, ignore = character(0)) {
  r <- gts_round_for(campaign_id)
  if (is.null(r)) return(NULL)
  pts <- gts_points(r$round_id, date_from, date_to)
  if (!nrow(pts)) return(NULL)
  pts <- pts[!is.na(pts$lon) & !is.na(pts$lat) & pts$lon >= bb[['xmin']] & pts$lon <= bb[['xmax']] &
               pts$lat >= bb[['ymin']] & pts$lat <= bb[['ymax']] & !pts$team_name %in% ignore, ]
  if (!nrow(pts)) NULL else gts_track_points(pts)
}

#' Points as tracks for the map (add_tracks() in map_helpers.R wants
#' device_id, ts, lon, lat, team_name, gap_min, step_m).
gts_track_points <- function(pts) {
  if (is.null(pts) || nrow(pts) == 0) return(pts)
  pts <- map_points(pts[!is.na(pts$lon) & !is.na(pts$lat), ])
  .add_steps(pts[order(pts$device_id, pts$ts), ])
}

# --- Visited / missed -----------------------------------------------------------

#' The district's cells, visited or missed by GTS's rule. `cells`: gts_grid()
#' rows of the district; `ignore`: team names whose points don't count.
#' list(missed = tgt_ids, coverage = one row per health area, counts).
gts_find_missed <- function(cells, pts, ignore = character(0)) {
  use <- if (nrow(pts)) pts[pts$valid & !is.na(pts$tgt_id) & pts$tgt_id %in% cells$tgt_id & !pts$team_name %in% ignore, ] else pts
  n_in <- table(use$tgt_id)
  visited <- names(n_in)[n_in >= GTS_VISIT_MIN_POINTS]
  ha_of <- cells$health_area[match(use$tgt_id, cells$tgt_id)]
  cov <- lapply(base::sort(base::unique(cells$health_area)), function(h) {
    c_h <- cells[cells$health_area == h, ]; u <- use[ha_of %in% h, ]
    v <- c_h$tgt_id %in% visited
    data.frame(district_name = c_h$district[1], health_area = h, team_area = '',
               populated_cells = nrow(c_h), visited_cells = sum(v), u5_pop = sum(c_h$u5_pop),
               u5_pop_visited = sum(c_h$u5_pop[v]), n_places = sum(!v), n_fixes = nrow(u),
               n_devices = length(base::unique(u$device_id)),
               teams = paste(base::sort(base::unique(u$team_name)), collapse = ', '),
               has_data = nrow(u) > 0, stringsAsFactors = FALSE)
  })
  list(missed = setdiff(cells$tgt_id, visited), coverage = dplyr::bind_rows(cov),
       report = data.frame(step = c('GTS track points', 'valid (GTS)', 'counted (valid, in a cell here, team not ignored)'),
                           remaining = c(nrow(pts), sum(pts$valid), nrow(use))))
}

#' Which team each missed cell is for: its team area -- every cell of the
#' grid has one -- except in health areas with no team areas drawn, where
#' the grid repeats the health area's name as the team area (e.g. Hamar
#' Weyn): there, the team whose valid GPS points came closest to the cell,
#' among the teams with valid points in that health area (none if no team
#' had any). `ha_cells`: every cell (tgt_id) of each health area.
#' data.frame(assigned_team, team_source, team_dist_m).
.cell_teams <- function(m, ha_cells, pts, ignore = character(0)) {
  out <- data.frame(assigned_team = m$team_area, team_source = 'team area', team_dist_m = NA_integer_, stringsAsFactors = FALSE)
  no_ta <- which(m$team_area == m$health_area)
  if (length(no_ta) == 0 || is.null(pts) || nrow(pts) == 0) {
    out$assigned_team[no_ta] <- NA_character_; out$team_source[no_ta] <- NA_character_
    return(out)
  }
  ok <- pts[pts$valid & !is.na(pts$lon) & !is.na(pts$lat) & !pts$team_name %in% ignore & !is.na(pts$tgt_id), ]
  for (h in base::unique(m$health_area[no_ta])) {
    i <- no_ta[m$health_area[no_ta] == h]
    teams <- base::unique(ok$team_name[ok$tgt_id %in% ha_cells[[h]]])   # teams with valid points in the health area
    cand <- ok[ok$team_name %in% teams, ]
    if (nrow(cand) == 0) { out$assigned_team[i] <- NA_character_; out$team_source[i] <- NA_character_; next }
    epsg <- .utm_epsg(mean(m$lon[i]), mean(m$lat[i]))
    a <- sf::st_transform(sf::st_as_sf(sf::st_drop_geometry(m[i, ])[, c('lon', 'lat')], coords = c('lon', 'lat'), crs = 4326), epsg)
    b <- sf::st_transform(sf::st_as_sf(cand[, c('lon', 'lat', 'team_name')], coords = c('lon', 'lat'), crs = 4326), epsg)
    nn <- sf::st_nearest_feature(a, b)
    out$assigned_team[i] <- b$team_name[nn]
    out$team_source[i] <- 'nearest carrier'
    out$team_dist_m[i] <- as.integer(round(as.numeric(sf::st_distance(a, b[nn, ], by_element = TRUE))))
  }
  out
}

#' The missed cells as missed places, in the shape vb_save_run() and the
#' Send tab's files take: sf points (lon/lat) with an `outline` column,
#' numbered within each health area in grid order (team area, then cell).
#' Labels: the cell's team area and number, plus a nearby landmark if any.
#' `cells`: all the district's cells; `pts`, `ignore`: GPS points and
#' ignored teams, for health areas with no team areas (.cell_teams()).
gts_places <- function(cells, missed, coverage, landmarks = NULL, params = DEFAULT_PARAMS, pts = NULL, ignore = character(0)) {
  m <- cells[cells$tgt_id %in% missed, ]
  if (nrow(m) == 0) return(NULL)
  m <- m[order(m$health_area, m$tgt_id), ]
  tm <- .cell_teams(m, split(cells$tgt_id, cells$health_area), pts, ignore)
  pts_m <- sf::st_as_sf(sf::st_drop_geometry(m)[, c('lon', 'lat')], coords = c('lon', 'lat'), crs = 4326)
  near <- describe_position(pts_m, landmarks, params$label_max_m)
  base_label <- ifelse(m$team_area == m$health_area, sprintf('cell %s', m$cell_no), sprintf('%s, cell %s', m$team_area, m$cell_no))
  out <- sf::st_sf(
    district_name = m$district, health_area = m$health_area,
    team_area = ifelse(m$team_area == m$health_area, NA_character_, m$team_area),
    assigned_team = tm$assigned_team, team_source = tm$team_source, team_dist_m = tm$team_dist_m,
    place_no = stats::ave(seq_len(nrow(m)), m$health_area, FUN = seq_along),
    lon = m$lon, lat = m$lat, n_cells = 1L, u5_pop = m$u5_pop, tgt_id = m$tgt_id,
    label = ifelse(is.na(near), base_label, paste(base_label, '–', near)), near_idp = NA_character_,
    geometry = sf::st_geometry(pts_m))
  out$outline <- sf::st_geometry(m)
  out
}
