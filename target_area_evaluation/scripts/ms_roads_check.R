# Do Microsoft Road Detections (2025-04-28 release, ODbL, from Bing/Maxar/Airbus imagery) fill the OSM street gaps?
# Input:  ../vaccine_buddy/data/gts_data/ms_road_detections/som_roads.tsv (Somalia rows of Eastern_Africa.zip)
# Output: ../vaccine_buddy/data/gts_data/ms_road_detections/ms_roads_banadir.gpkg
#         ../vaccine_buddy/data/gts_data/ta_eval_stage2/s2_ms_roads_*.csv, s2_check_nostreet_ms_<district>.png
source("scripts/ta_eval_helpers.R")
suppressMessages({library(geojsonsf); library(maptiles); library(terra)})
md <- paste0(TA_GD, "ms_road_detections/"); od <- paste0(TA_GD, "ta_eval_stage2/")
lab <- readRDS(paste0(TA_GD, "building_labels_nov2026/building_labels.rds"))
# test mode: TA_TEST_HA=<health area> runs parts 1-2 on one health area (outputs to test_ files), no maps
TEST <- Sys.getenv("TA_TEST_HA")
if (nzchar(TEST)) { lab <- lab %>% filter(ha_name == TEST); od <- paste0(od, "test_ms_"); msg("TEST MODE:", TEST, "| buildings", nrow(lab)) }

# ---- 1. Somalia rows -> Banadir ----
msg("1: parsing Microsoft Somalia roads")
x <- readLines(paste0(md, "som_roads.tsv"))
ms <- geojson_sf(paste0('{"type":"FeatureCollection","features":[', paste(sub("^[A-Z]{3}\t", "", x), collapse = ","), ']}')); rm(x)
bb <- st_as_sfc(st_bbox(c(xmin = min(lab$lon) - 0.01, ymin = min(lab$lat) - 0.01, xmax = max(lab$lon) + 0.01, ymax = max(lab$lat) + 0.01), crs = st_crs(4326)))
ms <- ms[lengths(st_intersects(ms, bb)) > 0, ] %>% transmute(width_m = round(as.numeric(WidthMeters), 1))
ms <- st_transform(ms, TA_UTM)
if (!nzchar(TEST)) st_write(ms, paste0(md, "ms_roads_banadir.gpkg"), delete_dsn = TRUE, quiet = TRUE)
msg("1: Microsoft roads in Banadir box:", nrow(ms), "| km", round(sum(as.numeric(st_length(ms))) / 1000))

# ---- 2. missed buildings: nearest OSM street vs nearest Microsoft road ----
segs <- readRDS(paste0(TA_GD, "ta_eval_stage2/s2_street_segments.rds"))
m <- lab %>% filter(!visited)
xy <- sf_project("EPSG:4326", paste0("EPSG:", TA_UTM), cbind(m$lon, m$lat))
pc <- st_as_sf(data.frame(x = xy[, 1], y = xy[, 2]), coords = c("x", "y"), crs = TA_UTM)
d_osm <- chunked(nrow(pc), function(i) as.numeric(st_distance(pc[i, ], segs[st_nearest_feature(pc[i, ], segs), ], by_element = TRUE)), size = 25000, label = "2: nearest OSM")
d_ms  <- chunked(nrow(pc), function(i) as.numeric(st_distance(pc[i, ], ms[st_nearest_feature(pc[i, ], ms), ], by_element = TRUE)), size = 25000, label = "2: nearest Microsoft")
m$d_osm <- d_osm; m$d_ms <- d_ms
saveRDS(m %>% select(fid, district, d_osm, d_ms), paste0(od, "s2_ms_roads_missed_distances.rds"))
ns <- m %>% filter(d_osm > 40)
tot <- ns %>% summarise(no_osm_street_40m = n(), ms_road_within_40m = sum(d_ms <= 40), pct = round(100 * mean(d_ms <= 40), 1),
                        still_no_road_40m = sum(d_ms > 40))
cat("\nMissed buildings with no OSM street within 40 m:\n"); print(as.data.frame(tot))
cat("All missed buildings with no road within 40 m: OSM only", sum(m$d_osm > 40), "| OSM + Microsoft", sum(pmin(m$d_osm, m$d_ms) > 40), "\n")
byd <- ns %>% group_by(district) %>% summarise(no_osm_street_40m = n(), pct_ms_within_40m = round(100 * mean(d_ms <= 40), 1), .groups = "drop") %>% arrange(desc(no_osm_street_40m))
print(as.data.frame(byd)); write.csv(tot, paste0(od, "s2_ms_roads_fill.csv"), row.names = FALSE); write.csv(byd, paste0(od, "s2_ms_roads_fill_by_district.csv"), row.names = FALSE)

if (nzchar(TEST)) { msg("test done"); quit(save = "no") }
# ---- 3. maps: same windows as s2_check_nostreet_<district>.png, Microsoft roads added ----
for (dname in c("Kahda", "Danyile", "Garasbaley")) {
  z <- m %>% filter(district == dname); zx <- sf_project("EPSG:4326", paste0("EPSG:", TA_UTM), cbind(z$lon, z$lat)); k <- z$d_osm > 40
  cell <- paste(floor(zx[k, 1] / 300), floor(zx[k, 2] / 300)); ij <- as.numeric(strsplit(names(sort(table(cell), decreasing = TRUE))[1], " ")[[1]]) * 300
  box <- st_as_sfc(st_bbox(c(xmin = ij[1], ymin = ij[2], xmax = ij[1] + 300, ymax = ij[2] + 300), crs = st_crs(TA_UTM)))
  b <- st_read(TA_FOOTPRINTS, layer = "predictions", fid_column_name = "fid", quiet = TRUE, wkt_filter = st_as_text(st_transform(box, 4326))) %>%
    st_transform(TA_UTM) %>% inner_join(lab %>% select(fid, visited), by = "fid")
  b3 <- st_transform(b, 3857); box3 <- st_transform(box, 3857)
  so <- st_transform(st_intersection(st_geometry(segs), box), 3857); sm <- st_transform(st_intersection(st_geometry(ms), box), 3857)
  tl <- get_tiles(box3, provider = "Esri.WorldImagery", zoom = 19, crop = TRUE, cachedir = "../vaccine_buddy/data/gts_data/tiles_cache")
  f <- paste0(od, "s2_check_nostreet_ms_", tolower(dname), ".png")
  png(f, 1300, 1360, res = 125); par(mar = c(0, 0, 2, 0)); plotRGB(tl, axes = FALSE, mar = c(0, 0, 2, 0))
  plot(st_geometry(b3), col = ifelse(b3$visited, "#22DD2288", "#FF202088"), border = ifelse(b3$visited, "#00FF00", "#FF4040"), add = TRUE)
  if (length(sm)) { plot(sm, col = "black", lwd = 6, add = TRUE); plot(sm, col = "#FF9900", lwd = 3, add = TRUE) }
  if (length(so)) { plot(so, col = "black", lwd = 6, add = TRUE); plot(so, col = "#00E5FF", lwd = 3, add = TRUE) }
  title(sprintf("%s: OSM streets (blue) and Microsoft road detections (orange)", dname))
  legend("bottomleft", c("OSM street", "Microsoft road detection", "Visited building", "Missed building"), col = c("#00E5FF", "#FF9900", "#22DD22", "#FF2020"),
         lty = c(1, 1, NA, NA), lwd = c(3, 3, NA, NA), pch = c(NA, NA, 15, 15), pt.cex = 1.8, bg = "#FFFFFFDD", cex = 0.85)
  dev.off(); msg("3: map", dname, "| Microsoft km in window", round(sum(as.numeric(st_length(sm))) / 1000, 1), "| OSM km", round(sum(as.numeric(st_length(so))) / 1000, 1))
}
msg("done")
