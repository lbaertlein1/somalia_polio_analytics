# Stage 1 review of the building labels (label_buildings_vb_nov2026.R):
#   tidy columns, Banadir totals, LQAS / RCA household sense check, sample satellite maps.
# Outputs in ../vaccine_buddy/data/gts_data/building_labels_nov2026/: building_labels.rds (tidied), stage1_*.csv, stage1_map_*.png
suppressMessages({library(sf); library(dplyr); library(maptiles); library(terra)})
sf_use_s2(FALSE)
root <- "../"
gd <- paste0(root, "vaccine_buddy/data/gts_data/"); od <- paste0(gd, "building_labels_nov2026/"); UTM <- 32638
tiles <- "../vaccine_buddy/data/gts_data/tiles_cache"

# ---- tidy: computed footprint area vs the file's own area_m2 ----
lab <- readRDS(paste0(od, "building_labels.rds"))
if ("area_m2...4" %in% names(lab)) {
  lab <- lab %>% rename(area_m2 = `area_m2...4`, fp_area_m2 = `area_m2...6`) %>% relocate(source, fp_area_m2, perim_m, .after = area_m2)
  saveRDS(lab, paste0(od, "building_labels.rds"))
}
tot <- lab %>% summarise(buildings = n(), across(c(visited, v15, v20), ~ round(100 * mean(.), 1)))
cat("Banadir:\n"); print(as.data.frame(tot))
cat("in v9 grid:\n"); print(as.data.frame(lab %>% filter(!is.na(tgt_id)) %>% summarise(buildings = n(), across(c(visited, v15, v20), ~ round(100 * mean(.), 1)))))

# ---- device points and slow path pieces (as in the labelling script) ----
vb <- paste0(gd, "pull_1256/")
rv <- readRDS(paste0(vb, "raw_track_all.rds")); okid <- rv$id[as.integer(rv$Valid) %in% 1L]
old <- readRDS(paste0(vb, "track_all.rds")) %>% filter(id %in% okid) %>% select(id, IMEI, GPS_Timestamp_UTC, Lon, Lat)
new <- bind_rows(lapply(list.files(paste0(vb, "pull_20261214"), "^track_valid_.*rds$", full.names = TRUE), readRDS)) %>% filter(valid) %>% select(id, IMEI, GPS_Timestamp_UTC, Lon, Lat)
tsx <- function(v) as.POSIXct(sub("(Z|[+-]00:?00)$", "", v), format = "%Y-%m-%dT%H:%M:%OS", tz = "UTC")
g <- suppressWarnings(bind_rows(old %>% filter(tsx(GPS_Timestamp_UTC) < as.POSIXct("2026-12-03", tz = "Africa/Mogadishu")), new)) %>%
  filter(!is.na(Lon), !is.na(Lat)) %>% distinct(id, .keep_all = TRUE) %>%
  mutate(lon = as.numeric(Lon), lat = as.numeric(Lat), ts = as.numeric(tsx(GPS_Timestamp_UTC))) %>% arrange(IMEI, ts)
xy <- sf_project("EPSG:4326", paste0("EPSG:", UTM), cbind(g$lon, g$lat)); g$x <- xy[, 1]; g$y <- xy[, 2]
s <- g %>% group_by(IMEI) %>% mutate(x0 = lag(x), y0 = lag(y), dt = ts - lag(ts)) %>% ungroup() %>%
  filter(!is.na(dt), dt >= 90, dt <= 150) %>% mutate(d = sqrt((x - x0)^2 + (y - y0)^2)) %>% filter(d > 0.5, d <= 30)
seg30 <- st_sfc(lapply(seq_len(nrow(s)), function(i) st_linestring(matrix(c(s$x0[i], s$x[i], s$y0[i], s$y[i]), 2))), crs = UTM)
pts <- st_geometry(st_as_sf(g, coords = c("x", "y"), crs = UTM))

# ---- LQAS / RCA sense check: household point distance to device data (categories as stored) ----
D <- readRDS(paste0(root, "snid_nov2026_monitoring_app/data/app_data.rds"))
hh_d <- function(h) {
  p <- st_transform(st_as_sf(h, coords = c("lon", "lat"), crs = 4326), UTM)
  dp <- as.numeric(st_distance(p, pts[st_nearest_feature(p, pts)], by_element = TRUE))
  ds <- as.numeric(st_distance(p, seg30[st_nearest_feature(p, seg30)], by_element = TRUE))
  pmin(dp, ds)
}
# household visit status (categories as stored): not visited = any child not finger-marked because the team did not visit
#   (LQAS reason 'team did not visit the house' = cat tdnv; RCA 'house not visited' count >= 1); else visited; RCA households with no under-5 excluded
lq <- D$lqas_h %>% filter(region == "BAN") %>% transmute(src = "LQAS", lon, lat, visited_hh = cat != "tdnv")
rc <- D$rca_h %>% filter(region == "BAN") %>% mutate(ch = as.integer(sub(".*Children 0-59 m: ([0-9]+).*", "\\1", hover))) %>%
  filter(ch > 0) %>% transmute(src = "RCA", lon, lat, visited_hh = !grepl("house not visited [1-9]", hover))
h <- bind_rows(lq, rc); h$d <- hh_d(h)
wil <- function(x, n) { ci <- prop.test(x, n, correct = FALSE)$conf.int * 100; sprintf("%d/%d %.0f%% (%.0f-%.0f)", x, n, 100 * x / n, ci[1], ci[2]) }
sc <- do.call(rbind, lapply(c("LQAS", "RCA", "Both"), function(sv) { z <- if (sv == "Both") h else h[h$src == sv, ]
  do.call(rbind, lapply(c(5, 10, 15, 20, 30), function(r) { nn <- sum(!z$visited_hh); a <- sum(!z$visited_hh & z$d > r); nv <- sum(z$visited_hh); b <- sum(z$visited_hh & z$d <= r)
    data.frame(source = sv, radius_m = r, not_visited_hh_labelled_not_visited = wil(a, nn), visited_hh_labelled_visited = wil(b, nv), youden_J = round(a / nn + b / nv - 1, 2)) })) }))
print(sc, row.names = FALSE); write.csv(sc, paste0(od, "stage1_lqas_rca_sense_check.csv"), row.names = FALSE)

# ---- sample maps ----
v9 <- st_read(paste0(gd, "derived_v9/banadir_targeted_grid_revised_v9_final_2026-11-25/banadir_targeted_grid_revised_v9_final_2026-11-25.shp"), quiet = TRUE) %>% st_transform(UTM)
pick <- function(dist) {   # v9 cell with the most buildings whose 20 m visited share is 40-70% (kept from the first review so the areas match)
  z <- lab %>% filter(district == dist, !is.na(tgt_id)) %>% group_by(tgt_id) %>% summarise(n = n(), p = mean(v20), lon = mean(lon), lat = mean(lat), .groups = "drop") %>%
    filter(p >= 0.4, p <= 0.7) %>% arrange(desc(n)); c(z$lon[1], z$lat[1])
}
wins <- list(Dharkenly = c(45.27741, 2.01254), Darusalam = pick("Darusalam"), `Hamar Jabjab` = pick("Hamar Jabjab"))
gp <- paste0(gd, "footprints_2026_11/2026-11 Banadir - building footprints.gpkg")
for (nm in names(wins)) {
  ctr <- sf_project("EPSG:4326", paste0("EPSG:", UTM), matrix(wins[[nm]], 1))
  box <- st_as_sfc(st_bbox(c(xmin = ctr[1] - 150, xmax = ctr[1] + 150, ymin = ctr[2] - 150, ymax = ctr[2] + 150), crs = st_crs(UTM)))
  b <- st_read(gp, layer = "predictions", fid_column_name = "fid", quiet = TRUE, wkt_filter = st_as_text(st_transform(box, 4326))) %>%
    st_transform(UTM) %>% inner_join(lab %>% select(fid, d_vb, visited), by = "fid")
  b3 <- st_transform(b, 3857); box3 <- st_transform(box, 3857)
  tl <- get_tiles(box3, provider = "Esri.WorldImagery", zoom = 19, crop = TRUE, cachedir = tiles)
  pp <- st_transform(st_crop(pts, box), 3857); ss <- st_transform(st_crop(seg30, box), 3857)
  vv <- st_transform(st_intersection(st_geometry(v9), box), 3857)
  f <- paste0(od, "stage1_map_", gsub(" ", "_", tolower(nm)), ".png")
  png(f, 1400, 1450, res = 130); par(mar = c(0, 0, 2.5, 0))
  plotRGB(tl, axes = FALSE, mar = c(0, 0, 2.5, 0))
  plot(st_geometry(b3), col = ifelse(b3$visited, "#22DD22AA", "#FF2222BB"), border = ifelse(b3$visited, "#00FF00", "#FF4040"), lwd = 1.2, add = TRUE)
  plot(vv, border = "#FFFFFF99", lwd = 1, lty = 3, add = TRUE)
  plot(ss, col = "#00E5FF", lwd = 2, add = TRUE)
  plot(pp, col = "black", bg = "#FFFF00", pch = 21, cex = 0.7, add = TRUE)
  title(sprintf("%s: %d buildings, %.0f%% visited (10 m)", nm, nrow(b3), 100 * mean(b3$visited)), cex.main = 1.2)
  legend("bottomleft", c("Building visited (within 10 m)", "Building not visited", "Device point (every 2 min)", "Slow path piece (<= 30 m in 2 min)", "v9 target area"),
         fill = c("#22DD22", "#FF2222", NA, NA, NA), border = c("#00FF00", "#FF4040", NA, NA, NA), pch = c(NA, NA, 21, NA, NA), pt.bg = c(NA, NA, "#FFFF00", NA, NA),
         lty = c(NA, NA, NA, 1, 3), col = c(NA, NA, "black", "#00E5FF", "white"), lwd = c(NA, NA, NA, 2, 1), bg = "#FFFFFFDD", cex = 0.85)
  dev.off(); cat("map", nm, nrow(b3), "buildings ->", f, "\n")
}
