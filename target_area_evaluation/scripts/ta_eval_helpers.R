# Shared inputs for the target-area evaluation (Nov 2026 SNID, Banadir).
# Device points: valid Vaccine Buddy points, all days (campaign + mop-up), same selection as the monitoring app.
# Path pieces: straight line between consecutive points of one device, 90-150 s apart, that moved <= 30 m.
suppressMessages({library(sf); library(dplyr)})
sf_use_s2(FALSE)
TA_ROOT <- "../"
TA_GD   <- paste0(TA_ROOT, "vaccine_buddy/data/gts_data/")
TA_UTM  <- 32638
TA_FOOTPRINTS <- paste0(TA_GD, "footprints_2026_11/2026-11 Banadir - building footprints.gpkg")
TA_V9   <- paste0(TA_GD, "derived_v9/banadir_targeted_grid_revised_v9_final_2026-11-25/banadir_targeted_grid_revised_v9_final_2026-11-25.shp")
TA_OSM  <- paste0(TA_ROOT, "health_area_adjuster/modular_health_area_app/data/osm_inputs/cache/geofabrik_somalia-latest.gpkg")
# progress lines go to stderr (unbuffered), so a log file shows them as the run goes
msg <- function(...) message(format(Sys.time(), "%H:%M:%S"), " ", paste(...))
# run f(idx) over 1..n in chunks, printing progress; f returns a vector/list for those indices
chunked <- function(n, f, size = 25000, label = "") {
  out <- vector("list", ceiling(n / size)); st <- Sys.time()
  for (k in seq_along(out)) { i <- ((k - 1) * size + 1):min(k * size, n); out[[k]] <- f(i)
    el <- as.numeric(difftime(Sys.time(), st, units = "mins"))
    msg(sprintf("  %s %s/%s (%.1f min, ~%.1f min left)", label, format(max(i), big.mark = ","), format(n, big.mark = ","), el, el / max(i) * (n - max(i)))) }
  do.call(c, out)
}

load_vb <- function(box = NULL, pieces = TRUE) {   # box: optional UTM bbox (xmin, ymin, xmax, ymax); pieces = FALSE skips the path pieces
  vb <- paste0(TA_GD, "pull_1256/")
  rv <- readRDS(paste0(vb, "raw_track_all.rds")); okid <- rv$id[as.integer(rv$Valid) %in% 1L]
  old <- readRDS(paste0(vb, "track_all.rds")) %>% filter(id %in% okid) %>% select(id, IMEI, GPS_Timestamp_UTC, Lon, Lat, Accuracy)
  new <- bind_rows(lapply(list.files(paste0(vb, "pull_20261214"), "^track_valid_.*rds$", full.names = TRUE), readRDS)) %>%
    filter(valid) %>% select(id, IMEI, GPS_Timestamp_UTC, Lon, Lat, Accuracy)
  tsx <- function(v) as.POSIXct(sub("(Z|[+-]00:?00)$", "", v), format = "%Y-%m-%dT%H:%M:%OS", tz = "UTC")
  g <- suppressWarnings(bind_rows(old %>% filter(tsx(GPS_Timestamp_UTC) < as.POSIXct("2026-12-03", tz = "Africa/Mogadishu")), new)) %>%
    filter(!is.na(Lon), !is.na(Lat)) %>% distinct(id, .keep_all = TRUE) %>%
    mutate(lon = as.numeric(Lon), lat = as.numeric(Lat), ts = as.numeric(tsx(GPS_Timestamp_UTC))) %>% arrange(IMEI, ts)
  xy <- sf_project("EPSG:4326", paste0("EPSG:", TA_UTM), cbind(g$lon, g$lat)); g$x <- xy[, 1]; g$y <- xy[, 2]
  if (!is.null(box)) g <- g[g$x >= box[1] & g$y >= box[2] & g$x <= box[3] & g$y <= box[4], ]
  pts <- st_geometry(st_as_sf(g, coords = c("x", "y"), crs = TA_UTM))
  if (!pieces) { msg("device points loaded:", nrow(g)); return(list(g = g, pts = pts, seg30 = NULL)) }
  msg("device points loaded:", nrow(g), "- building path pieces")
  s <- g %>% group_by(IMEI) %>% mutate(x0 = lag(x), y0 = lag(y), dt = ts - lag(ts)) %>% ungroup() %>%
    filter(!is.na(dt), dt >= 90, dt <= 150) %>% mutate(d = sqrt((x - x0)^2 + (y - y0)^2)) %>% filter(d > 0.5, d <= 30)
  seg30 <- st_sfc(lapply(seq_len(nrow(s)), function(i) st_linestring(matrix(c(s$x0[i], s$x[i], s$y0[i], s$y[i]), 2))), crs = TA_UTM)
  list(g = g, pts = pts, seg30 = seg30)
}
