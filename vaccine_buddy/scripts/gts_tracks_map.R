# gts_tracks_map.R
# Pull Vaccine Buddy data for one GTS tracking round and map it per team
# (points + paths) on a standalone HTML leaflet map.
#
# Data pulled from the GTS OData API (https://gts.health/fastapi/odata/v1/):
#   * odk/<round>_<form>  Vaccine Buddy ODK forms attached to the round
#                         (temperature every ~2 min, lid/button events), each
#                         with a GPS position. Forms are found automatically
#                         from odk_table_names.
#   * raw_track/<round>   raw GPS tracks, if the round has any
#                         (https://help.gts.health/docs/Downloads/50RawTrackExport.html;
#                         must be queried in windows of <= 24 h).
#
# Credentials: GTS_USER / GTS_PASSWORD in vaccine_buddy/.env (read below).
# The account needs "API access" (GTS Admin > Dashboard Accounts > Role(s)).
#
# Usage (from vaccine_buddy/):
#   Rscript scripts/gts_tracks_map.R                        # round start to today
#   Rscript scripts/gts_tracks_map.R 2026-11-22 2026-11-23  # start and end date, inclusive
#   Rscript scripts/gts_tracks_map.R 2026-11-22             # a single day
# Dates are Somalia local days (LOCAL_TZ).

env_file <- c(".env", "../.env")[file.exists(c(".env", "../.env"))][1]
if (is.na(env_file)) stop("No .env found: run from vaccine_buddy/ (or scripts/).")
dotenv::load_dot_env(env_file)

suppressPackageStartupMessages({
  library(httr2)
  library(dplyr)
  library(leaflet)
  library(htmlwidgets)
})

# ---- Settings ---------------------------------------------------------------
TRACKING_ROUND_ID  <- 1256
INCLUDE_RAW_TRACKS <- TRUE               # also pull raw_track (slow for long ranges)
VALID_ONLY     <- FALSE                  # raw tracks: drop those GTS flags invalid (Valid = 0)
MAX_ACCURACY_M <- 100                    # raw tracks: drop worse GPS fixes; NA = keep all
PATH_GAP_MIN   <- 30                     # break a path when a device is silent this long
LOCAL_TZ       <- "Africa/Mogadishu"
OUT_DIR        <- "gts_output"
PAGE_SIZE      <- 10000                  # GTS default; max 50000 (bigger pages risk 502 timeouts)
WINDOW_HOURS   <- 6                      # raw_track query window (GTS allows <= 24)

GTS_USER     <- Sys.getenv("GTS_USER")
GTS_PASSWORD <- Sys.getenv("GTS_PASSWORD")
if (!nzchar(GTS_USER) || !nzchar(GTS_PASSWORD)) stop("GTS_USER / GTS_PASSWORD are empty in ", env_file)

ODATA_ROOT <- "https://gts.health/fastapi/odata/v1/"

# ---- API helpers ------------------------------------------------------------
gts_request <- function(url) {
  request(url) |>
    req_auth_basic(GTS_USER, GTS_PASSWORD) |>
    req_headers(Prefer = sprintf("odata.maxpagesize=%d", PAGE_SIZE)) |>
    req_timeout(300) |>
    req_retry(max_tries = 5, backoff = function(i) 10 * i,
              is_transient = function(resp) resp_status(resp) %in% c(429, 500, 502, 503, 504)) |>
    req_error(body = function(resp) {
      b <- tryCatch(resp_body_string(resp), error = function(e) "")
      if (resp_status(resp) == 401) {
        c(b, "i" = paste("GTS: check the account has 'API access' (Admin > Dashboard Accounts > Role(s)),",
                         "belongs to the Organization that owns this tracking round, and allow up to 1 h after changes."))
      } else b
    })
}

# GET an OData entity set, following @odata.nextLink until done.
odata_get <- function(path, query = list()) {
  req <- gts_request(paste0(ODATA_ROOT, path))
  if (length(query)) req <- req_url_query(req, !!!query)
  pages <- list()
  repeat {
    body <- req |> req_perform() |> resp_body_json(simplifyVector = TRUE)
    if (NROW(body$value) > 0) pages[[length(pages) + 1]] <- as_tibble(body$value)
    nxt <- body[["@odata.nextLink"]]
    if (is.null(nxt)) break
    req <- gts_request(nxt)
  }
  bind_rows(pages)
}

# GTS timestamps look like 2026-11-22T13:51:01.0000000+00:00 (UTC).
parse_utc <- function(x) {
  as.POSIXct(sub("(Z|[+-]00:?00)$", "", x), format = "%Y-%m-%dT%H:%M:%OS", tz = "UTC")
}
iso_utc <- function(t) format(t, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

# ---- Round info and date range ----------------------------------------------
rounds <- odata_get("track_table_names")
round  <- rounds[rounds$tracking_round_id == TRACKING_ROUND_ID, ]
if (nrow(round) == 0) stop("Tracking round ", TRACKING_ROUND_ID, " is not visible to this GTS account.")
round_start <- as.Date(parse_utc(round$tracking_round_start[1]), tz = LOCAL_TZ)
round_end   <- as.Date(parse_utc(round$tracking_round_end[1]), tz = LOCAL_TZ)

args <- commandArgs(trailingOnly = TRUE)
START_DATE <- if (length(args) >= 1) as.Date(args[1]) else round_start
END_DATE   <- if (length(args) >= 2) as.Date(args[2]) else if (length(args) == 1) START_DATE else
  min(Sys.Date(), round_end)
stopifnot(!is.na(START_DATE), !is.na(END_DATE), END_DATE >= START_DATE, WINDOW_HOURS > 0, WINDOW_HOURS <= 24)

range_from <- as.POSIXct(format(START_DATE), tz = LOCAL_TZ)
range_to   <- as.POSIXct(format(END_DATE + 1), tz = LOCAL_TZ)
attr(range_from, "tzone") <- attr(range_to, "tzone") <- "UTC"   # same instants, compared with UTC data
message(sprintf("Round %s '%s' (%s to %s); pulling %s to %s (%s)", TRACKING_ROUND_ID,
                round$tracking_round_name[1], round_start, round_end, START_DATE, END_DATE, LOCAL_TZ))

dir.create(OUT_DIR, showWarnings = FALSE, recursive = TRUE)
stub <- sprintf("gts_round%s_%s_%s", TRACKING_ROUND_ID, START_DATE, END_DATE)
out_file <- function(suffix) file.path(OUT_DIR, paste0(stub, suffix))

# ---- ODK forms (Vaccine Buddy) ----------------------------------------------
odk_tables <- odata_get("odk_table_names")
odk_tables <- odk_tables[odk_tables$tracking_round_id == TRACKING_ROUND_ID, ]

# Standard GTS columns; everything else is form content shown in popups.
odk_std <- c("id", "Submitted_at_localized", "Imei", "User_id", "User_username", "Team_code", "Form_id",
             "Form_name", "Long", "Lat", "Filename", "Uploaded_at_utc", "meta_instanceID")

popup_fields <- function(d) {
  if (ncol(d) == 0) return(rep("", nrow(d)))
  parts <- lapply(names(d), function(nm) {
    v <- as.character(d[[nm]])
    ifelse(is.na(v) | v == "", "", sprintf("<b>%s:</b> %s<br>", htmltools::htmlEscape(nm), htmltools::htmlEscape(v)))
  })
  do.call(paste0, parts)
}

odk_pts <- bind_rows(lapply(seq_len(nrow(odk_tables)), function(i) {
  form_id <- odk_tables$form_id[i]
  form    <- odk_tables$form_name[i]
  d <- odata_get(sprintf("odk/%s_%s", TRACKING_ROUND_ID, form_id))
  message(sprintf("  ODK form %s (%s): %s submissions in round", form_id, form, format(nrow(d), big.mark = ",")))
  if (nrow(d) == 0) return(NULL)
  d$time <- parse_utc(d$Submitted_at_localized)
  d <- d[!is.na(d$time) & d$time >= range_from & d$time < range_to, ]
  write.csv(select(d, -time), out_file(sprintf("_odk_%s.csv", form)), row.names = FALSE, na = "")
  if (nrow(d) == 0) return(NULL)
  tibble(
    source = sub("_GTS$", "", sub("^Vaccine_Buddy_", "", form)),
    team = d$Team_code, device = d$Imei, user = d$User_username, time = d$time,
    lat = as.numeric(d$Lat), lon = as.numeric(d$Long), valid = NA_integer_,
    details = popup_fields(d[, setdiff(names(d), c(odk_std, "time")), drop = FALSE])
  )
}))

# ---- Raw GPS tracks ---------------------------------------------------------
track_pts <- NULL
if (INCLUDE_RAW_TRACKS) {
  window_starts <- seq(range_from, range_to - 1, by = WINDOW_HOURS * 3600)
  raw <- bind_rows(lapply(window_starts, function(s) {
    e <- min(s + WINDOW_HOURS * 3600, range_to)
    odata_get(sprintf("raw_track/%s", TRACKING_ROUND_ID), list(
      `$filter` = sprintf("GPS_Timestamp_UTC ge %s and GPS_Timestamp_UTC lt %s", iso_utc(s), iso_utc(e))))
  }))
  message(sprintf("  raw GPS tracks: %s", format(nrow(raw), big.mark = ",")))
  if (nrow(raw) > 0) {
    write.csv(raw, out_file("_raw_track.csv"), row.names = FALSE, na = "")
    raw <- mutate(raw, Accuracy = as.numeric(Accuracy), Valid = as.integer(Valid))
    if (VALID_ONLY) raw <- filter(raw, Valid == 1)
    if (!is.na(MAX_ACCURACY_M)) raw <- filter(raw, is.na(Accuracy) | Accuracy <= MAX_ACCURACY_M)
    track_pts <- tibble(
      source = "gps track", team = raw$Team_Code, device = raw$IMEI, user = raw$Username,
      time = parse_utc(raw$GPS_Timestamp_UTC), lat = as.numeric(raw$Lat), lon = as.numeric(raw$Lon),
      valid = raw$Valid,
      details = sprintf("<b>accuracy:</b> %s m<br><b>speed:</b> %s m/s<br><b>valid:</b> %s<br>",
                        round(raw$Accuracy), round(as.numeric(raw$Speed_mps), 1), raw$Valid)
    )
  }
}

# ---- Combine ----------------------------------------------------------------
pts <- bind_rows(odk_pts, track_pts) |>
  filter(!is.na(lat), !is.na(lon), lat != 0 | lon != 0, !is.na(time)) |>
  mutate(team = ifelse(is.na(team) | team == "", "(no team)", team),
         local_time = format(time, "%Y-%m-%d %H:%M:%S", tz = LOCAL_TZ),
         local_day  = as.Date(time, tz = LOCAL_TZ)) |>
  arrange(team, device, time)
if (nrow(pts) == 0) stop("No Vaccine Buddy data with coordinates for that date range.")

# Path segments: per team + device + local day, split on long silences, so
# lines don't jump between phones, days or overnight gaps.
pts <- pts |>
  group_by(team, device, local_day) |>
  mutate(gap = as.numeric(difftime(time, lag(time), units = "mins")),
         seg = cumsum(is.na(gap) | gap > PATH_GAP_MIN)) |>
  ungroup() |>
  mutate(segment_id = paste(team, device, local_day, seg, sep = "|"),
         popup = sprintf("<b>Team:</b> %s<br><b>Type:</b> %s<br><b>User:</b> %s<br><b>Device:</b> %s<br><b>Time:</b> %s<br>%s",
                         htmltools::htmlEscape(team), source, htmltools::htmlEscape(user),
                         htmltools::htmlEscape(device), local_time, details))

write.csv(select(pts, -popup, -details, -gap, -seg), out_file("_points.csv"), row.names = FALSE, na = "")

summary_tbl <- pts |>
  group_by(team) |>
  summarise(devices = n_distinct(device), points = n(),
            by_type = paste(sprintf("%s: %d", names(table(source)), as.integer(table(source))), collapse = "; "),
            first = min(local_time), last = max(local_time), .groups = "drop")
write.csv(summary_tbl, out_file("_team_summary.csv"), row.names = FALSE)
message(sprintf("%s points across %d teams", format(nrow(pts), big.mark = ","), nrow(summary_tbl)))

# ---- Map --------------------------------------------------------------------
teams <- sort(unique(pts$team))
team_cols <- setNames(hcl.colors(length(teams), "Dark 3"), teams)
is_event <- function(src) !src %in% c("temperature", "gps track")

m <- leaflet(options = leafletOptions(preferCanvas = TRUE)) |>
  addProviderTiles(providers$Esri.WorldGrayCanvas, group = "Light") |>
  addProviderTiles(providers$Esri.WorldImagery, group = "Satellite") |>
  addProviderTiles(providers$Esri.WorldStreetMap, group = "Streets")

for (tm in teams) {
  d <- pts[pts$team == tm, ]
  col <- team_cols[[tm]]
  for (s in unique(d$segment_id)) {
    ds <- d[d$segment_id == s, ]
    if (nrow(ds) < 2) next
    m <- addPolylines(m, lng = ds$lon, lat = ds$lat, group = tm, color = col, weight = 3, opacity = 0.8,
                      label = sprintf("%s | %s | %s", tm, ds$device[1], ds$local_day[1]))
  }
  dp <- d[!is_event(d$source), ]   # temperature / GPS: small dots
  if (nrow(dp)) m <- addCircleMarkers(m, data = dp, lng = ~lon, lat = ~lat, group = tm,
                                      radius = 3, stroke = FALSE, fillColor = col,
                                      fillOpacity = ifelse(is.na(dp$valid) | dp$valid == 1, 0.9, 0.35),
                                      popup = ~popup, label = ~paste(team, source, local_time))
  de <- d[is_event(d$source), ]    # events: larger ringed markers on top
  if (nrow(de)) m <- addCircleMarkers(m, data = de, lng = ~lon, lat = ~lat, group = tm,
                                      radius = 7, stroke = TRUE, color = "#000000", weight = 2,
                                      fillColor = col, fillOpacity = 1,
                                      popup = ~popup, label = ~paste(team, source, local_time))
}

title_txt <- sprintf("GTS %s (round %s) | %s to %s | %s points, %d teams", round$tracking_round_name[1],
                     TRACKING_ROUND_ID, START_DATE, END_DATE, format(nrow(pts), big.mark = ","), length(teams))

m <- m |>
  addLayersControl(baseGroups = c("Light", "Satellite", "Streets"), overlayGroups = teams,
                   options = layersControlOptions(collapsed = length(teams) > 15)) |>
  addLegend("bottomright", colors = unname(team_cols), labels = teams, title = "Team", opacity = 1) |>
  addControl(htmltools::HTML(paste0(
    "<div style='font:12px sans-serif'><b>", htmltools::htmlEscape(title_txt), "</b><br>",
    "small dot = temperature / GPS fix &nbsp; ringed dot = event (lid, button)<br>",
    "click a point for details; times are ", LOCAL_TZ, "</div>")), position = "topleft") |>
  addScaleBar("bottomleft") |>
  fitBounds(min(pts$lon), min(pts$lat), max(pts$lon), max(pts$lat))

html_path <- normalizePath(out_file("_map.html"), mustWork = FALSE)
has_pandoc <- nzchar(Sys.which("pandoc")) || nzchar(Sys.getenv("RSTUDIO_PANDOC"))
saveWidget(m, html_path, selfcontained = has_pandoc, title = sprintf("GTS round %s", TRACKING_ROUND_ID))
if (!has_pandoc) message("pandoc not found: map saved with a '_files' folder next to it; keep them together.")
message("Map: ", html_path)
