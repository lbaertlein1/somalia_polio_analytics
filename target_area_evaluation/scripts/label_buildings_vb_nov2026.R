# Label Banadir buildings visited / not visited from Nov 2026 Vaccine Buddy device tracks (all days, campaign + mop-up).
# Visited = footprint edge within r m of a valid device point, or of a 2-minute path piece slow enough for house visits.
#   Path piece = straight line between consecutive points of one device, 90-150 s apart (points every ~120 s),
#   that moved <= 30 m in 2 min (~0.25 m/s; faster pieces are passing, not visiting).
# Radius: main 10 m (visited), sensitivity 15 / 20 m (v15, v20); chosen 2026-12-17 from device GPS scatter and
#   LQAS/RCA 'team did not visit' households. d_vb (distance to nearest point or path piece) is stored for any other radius.
# Output: ../vaccine_buddy/data/gts_data/building_labels_nov2026/building_labels.rds (one row per footprint, centroid lon/lat, no polygons;
#   join back to the footprint gpkg by fid).
suppressMessages({library(sf); library(dplyr)})
sf_use_s2(FALSE)
root <- "../vaccine_buddy/data/gts_data/"
vb <- paste0(root, "pull_1256/")
out_dir <- paste0(root, "building_labels_nov2026/"); dir.create(out_dir, showWarnings = FALSE)
UTM <- 32638
t0 <- Sys.time(); msg <- function(...) cat(format(Sys.time(), "%H:%M:%S"), ..., "\n")

# ---- device points (same valid-point selection as the monitoring app) ----
rv <- readRDS(paste0(vb, "raw_track_all.rds")); okid <- rv$id[as.integer(rv$Valid) %in% 1L]
old <- readRDS(paste0(vb, "track_all.rds")) %>% filter(id %in% okid) %>% select(id, IMEI, GPS_Timestamp_UTC, Lon, Lat)
new <- bind_rows(lapply(list.files(paste0(vb, "pull_20261214"), "^track_valid_.*rds$", full.names = TRUE), readRDS)) %>%
  filter(valid) %>% select(id, IMEI, GPS_Timestamp_UTC, Lon, Lat)
tsx <- function(v) as.POSIXct(sub("(Z|[+-]00:?00)$", "", v), format = "%Y-%m-%dT%H:%M:%OS", tz = "UTC")
g <- bind_rows(old %>% filter(tsx(GPS_Timestamp_UTC) < as.POSIXct("2026-12-03", tz = "Africa/Mogadishu")), new) %>%
  filter(!is.na(Lon), !is.na(Lat)) %>% distinct(id, .keep_all = TRUE) %>%
  mutate(lon = as.numeric(Lon), lat = as.numeric(Lat), ts = as.numeric(tsx(GPS_Timestamp_UTC))) %>% arrange(IMEI, ts)
xy <- sf_project("EPSG:4326", paste0("EPSG:", UTM), cbind(g$lon, g$lat)); g$x <- xy[, 1]; g$y <- xy[, 2]
msg("points", nrow(g), "devices", n_distinct(g$IMEI))

# ---- 2-minute path pieces ----
s <- g %>% group_by(IMEI) %>% mutate(x0 = lag(x), y0 = lag(y), dt = ts - lag(ts)) %>% ungroup() %>%
  filter(!is.na(dt), dt >= 90, dt <= 150) %>% mutate(d = sqrt((x - x0)^2 + (y - y0)^2)) %>% filter(d > 0.5)
mk_lines <- function(z) st_sfc(lapply(seq_len(nrow(z)), function(i) st_linestring(matrix(c(z$x0[i], z$x[i], z$y0[i], z$y[i]), 2))), crs = UTM)
seg30 <- mk_lines(s %>% filter(d <= 30))
pts <- st_geometry(st_as_sf(data.frame(x = g$x, y = g$y), coords = c("x", "y"), crs = UTM))
pts <- pts[!duplicated(round(cbind(g$x, g$y), 1))]
msg("path pieces <=30 m:", length(seg30), "| distinct points:", length(pts))

# ---- buildings ----
gp <- paste0(root, "footprints_2026_11/2026-11 Banadir - building footprints.gpkg")
b <- st_read(gp, layer = "predictions", fid_column_name = "fid", quiet = TRUE) |> dplyr::rename(fp_area_m2 = area_m2)
msg("buildings", nrow(b), "| fields:", paste(setdiff(names(b), attr(b, "sf_column")), collapse = ", "))
b <- st_transform(st_make_valid(b), UTM)

near_d <- function(x, y) { i <- st_nearest_feature(x, y); as.numeric(st_distance(x, y[i], by_element = TRUE)) }
d_pt <- near_d(b, pts);   msg("distance to points done")
d_s30 <- near_d(b, seg30); msg("distance to <=30 m pieces done")

# ---- area tags from the v9 GTS grid (centroid in cell) ----
v9 <- st_read(paste0(root, "derived_v9/banadir_targeted_grid_revised_v9_final_2026-11-25/banadir_targeted_grid_revised_v9_final_2026-11-25.shp"), quiet = TRUE) %>%
  st_make_valid() %>% st_transform(UTM) %>% select(tgt_id, dist_id, district, ha_id, ha_name, ta_id, ta_name)
cen <- st_centroid(st_geometry(b))
ii <- st_intersects(cen, v9); ii <- vapply(ii, function(k) if (length(k)) k[1] else NA_integer_, 1L)
ll <- st_coordinates(st_transform(cen, 4326))

lab <- tibble(fid = b$fid, lon = ll[, 1], lat = ll[, 2], area_m2 = round(as.numeric(st_area(b)), 1)) %>%
  bind_cols(st_drop_geometry(b) %>% select(-fid)) %>%
  bind_cols(st_drop_geometry(v9)[ii, ]) %>%
  mutate(d_pt = round(d_pt, 1), d_seg30 = round(d_s30, 1), d_vb = pmin(d_pt, d_seg30),
         visited = d_vb <= 10, v15 = d_vb <= 15, v20 = d_vb <= 20)
saveRDS(lab, paste0(out_dir, "building_labels.rds"))
msg("saved", nrow(lab), "buildings | outside v9 grid:", sum(is.na(lab$tgt_id)))

sm <- lab %>% group_by(district) %>% summarise(buildings = n(), across(c(visited, v15, v20), ~ round(100 * mean(.), 1)), .groups = "drop") %>%
  arrange(district)
print(as.data.frame(sm)); write.csv(sm, paste0(out_dir, "visited_share_by_district.csv"), row.names = FALSE)
msg("done in", round(difftime(Sys.time(), t0, units = "mins"), 1), "min")
