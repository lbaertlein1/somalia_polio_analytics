# Total km of OSM streets and Microsoft road detections inside Banadir, and their overlap
# (share of each network's length within 10 m of the other; sample points every 10 m).
source("scripts/ta_eval_helpers.R")
D <- readRDS(paste0(TA_ROOT, "snid_nov2026_monitoring_app/data/app_data.rds"))
bd <- D$dist %>% filter(region == "BAN")
TEST <- Sys.getenv("TA_TEST_DIST"); if (nzchar(TEST)) bd <- bd[bd$key == TEST, ]
area <- st_union(st_make_valid(st_transform(bd, TA_UTM))); msg("area km2", round(as.numeric(st_area(area)) / 1e6, 1), if (nzchar(TEST)) TEST else "Banadir")
osm <- st_geometry(readRDS(paste0(TA_GD, "ta_eval_stage2/s2_street_segments.rds")))
ms <- st_geometry(st_read(paste0(TA_GD, "ms_road_detections/ms_roads_banadir.gpkg"), quiet = TRUE))
clip <- function(x) st_collection_extract(st_intersection(x[lengths(st_intersects(x, area)) > 0], area), "LINESTRING")
osm <- clip(osm); ms <- clip(ms); msg("clipped")
km <- function(x) sum(as.numeric(st_length(x))) / 1000
share_near <- function(a, b, lab) {   # share of a's length within 10 m of b
  v <- as.data.frame(st_coordinates(st_segmentize(a, 10)))      # vertices every <= 10 m (st_line_sample is unreliable here)
  v <- v %>% group_by(L1) %>% filter(row_number() > 1, row_number() < n()) %>% ungroup()
  p <- st_geometry(st_as_sf(v, coords = c("X", "Y"), crs = TA_UTM))
  stopifnot("sampling failed" = length(p) > 0.08 * km(a) * 1000)
  hit <- chunked(length(p), function(i) lengths(st_intersects(st_buffer(p[i], 10, nQuadSegs = 2), b)) > 0, size = 100000, label = lab)
  mean(hit)
}
o_km <- km(osm); m_km <- km(ms); msg(sprintf("OSM %.0f km | Microsoft %.0f km", o_km, m_km))
s_ms <- share_near(ms, osm, "Microsoft points near OSM"); s_osm <- share_near(osm, ms, "OSM points near Microsoft")
res <- data.frame(area = if (nzchar(TEST)) TEST else "Banadir", osm_km = round(o_km), ms_km = round(m_km),
                  pct_ms_length_in_osm = round(100 * s_ms, 1), pct_osm_length_in_ms = round(100 * s_osm, 1),
                  ms_only_km = round(m_km * (1 - s_ms)), osm_only_km = round(o_km * (1 - s_osm)))
print(res); if (!nzchar(TEST)) write.csv(res, paste0(TA_GD, "ta_eval_stage2/s2_osm_vs_microsoft_km.csv"), row.names = FALSE)
