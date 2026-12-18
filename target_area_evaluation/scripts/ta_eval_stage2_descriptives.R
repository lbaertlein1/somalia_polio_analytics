# Stage 2 of the target-area evaluation: where and at what scale were buildings missed (10 m building labels).
#   1. Missed patches       not-visited buildings joined when footprints are within 10 m of each other
#   2. Spatial correlogram  same-status probability and Moran's I by distance band (20,000-building sample)
#   3. Where misses are     OSM streets split at intersections; a street segment is travelled if >= 50% of its length
#                           is within 10 m of device data; each missed building classed by its nearest segment
#   4. GPS error            scatter of points while a device sits still
# Outputs: ../vaccine_buddy/data/gts_data/ta_eval_stage2/
source("scripts/ta_eval_helpers.R")
suppressMessages({library(igraph); library(ggplot2)})
od <- paste0(TA_GD, "ta_eval_stage2/"); dir.create(od, showWarnings = FALSE)
t0 <- Sys.time(); set.seed(20261217)
theme_set(theme_minimal(base_size = 12) + theme(panel.grid.minor = element_blank()))
pct <- function(x) round(100 * x, 1)

lab <- readRDS(paste0(TA_GD, "building_labels_nov2026/building_labels.rds"))
# test mode: TA_TEST_HA=<health area name> runs one health area (to check code and timing); outputs go to a test_ subfolder
TEST <- Sys.getenv("TA_TEST_HA"); box <- NULL; fp_filter <- character(0)
if (nzchar(TEST)) {
  lab <- lab %>% filter(ha_name == TEST); stopifnot(nrow(lab) > 0)
  od <- paste0(od, "test_", gsub("[^A-Za-z0-9]+", "_", TEST), "/"); dir.create(od, showWarnings = FALSE)
  xy <- sf_project("EPSG:4326", paste0("EPSG:", TA_UTM), cbind(lab$lon, lab$lat))
  box <- c(min(xy[, 1]) - 300, min(xy[, 2]) - 300, max(xy[, 1]) + 300, max(xy[, 2]) + 300)
  fp_filter <- st_as_text(st_as_sfc(st_bbox(c(xmin = min(lab$lon) - 0.003, ymin = min(lab$lat) - 0.003, xmax = max(lab$lon) + 0.003, ymax = max(lab$lat) + 0.003), crs = st_crs(4326))))
  msg("TEST MODE:", TEST, "| buildings", nrow(lab))
}
VB <- load_vb(box); msg("device points", length(VB$pts), "| path pieces", length(VB$seg30))

# ---- 1. missed patches ----
msg("1: reading footprints")
b <- st_read(TA_FOOTPRINTS, layer = "predictions", fid_column_name = "fid", quiet = TRUE, wkt_filter = fp_filter) %>% select(fid)
nv <- b[b$fid %in% lab$fid[!lab$visited], ]; rm(b)
msg("1: not-visited buildings", nrow(nv), "- repairing geometry and projecting")
nv <- st_make_valid(nv) %>% st_transform(TA_UTM) %>% left_join(lab %>% select(fid, district, tgt_id), by = "fid")
msg("1: buffering 5 m")
nvb <- st_buffer(st_geometry(nv), 5, nQuadSegs = 2)   # footprints within 10 m edge to edge = 5 m buffers overlap (indexed search)
nb <- chunked(length(nvb), function(i) st_intersects(nvb[i], nvb), label = "1: neighbour search")
gr <- graph_from_edgelist(cbind(rep(seq_along(nb), lengths(nb)), unlist(nb)), directed = FALSE)
nv$patch <- components(gr)$membership
cxy <- st_coordinates(st_centroid(st_geometry(nv)))
pt <- tibble(patch = nv$patch, x = cxy[, 1], y = cxy[, 2], district = nv$district) %>% group_by(patch) %>%
  summarise(buildings = n(), span_m = sqrt(diff(range(x))^2 + diff(range(y))^2), district = { t <- table(district); if (length(t)) names(which.max(t)) else "outside v9 grid" }, .groups = "drop")
band <- function(n) cut(n, c(0, 1, 5, 20, 50, 200, Inf), labels = c("1", "2-5", "6-20", "21-50", "51-200", ">200"))
p1 <- pt %>% mutate(size = band(buildings)) %>% group_by(size) %>%
  summarise(patches = n(), missed_buildings = sum(buildings), median_span_m = round(median(span_m)), .groups = "drop") %>%
  mutate(pct_of_missed_buildings = pct(missed_buildings / sum(missed_buildings)))
print(as.data.frame(p1)); write.csv(p1, paste0(od, "s2_1_missed_patch_sizes.csv"), row.names = FALSE)
w <- rep(pt$buildings, pt$buildings)   # building-weighted: the patch a typical missed building sits in
cat("median patch size for a missed building:", median(w), "buildings | IQR", quantile(w, c(.25, .75)), "\n")
p1d <- pt %>% mutate(size = band(buildings)) %>% group_by(district, size) %>% summarise(mb = sum(buildings), .groups = "drop") %>%
  group_by(district) %>% mutate(pct = pct(mb / sum(mb))) %>% ungroup()
write.csv(p1d, paste0(od, "s2_1_missed_patch_sizes_by_district.csv"), row.names = FALSE)
saveRDS(st_drop_geometry(nv) %>% select(fid, patch), paste0(od, "s2_missed_patches.rds"))
g1 <- ggplot(p1, aes(size, pct_of_missed_buildings)) + geom_col(fill = "#C0392B", width = 0.7) +
  geom_text(aes(label = paste0(pct_of_missed_buildings, "%")), vjust = -0.4, size = 3.5) +
  labs(x = "Size of missed patch (buildings)", y = "% of all missed buildings",
       title = "Most missed buildings sit in patches, not alone", subtitle = "Not-visited buildings joined when within 10 m of each other")
ggsave(paste0(od, "s2_1_missed_patch_sizes.png"), g1, width = 8, height = 5, dpi = 150)
msg("1 done")

# ---- 2. correlogram ----
msg("2: correlogram sample")
ing <- lab %>% filter(!is.na(tgt_id))
sm <- ing[sample(nrow(ing), min(20000, nrow(ing))), ]
sxy <- sf_project("EPSG:4326", paste0("EPSG:", TA_UTM), cbind(sm$lon, sm$lat))
ss <- st_as_sf(data.frame(x = sxy[, 1], y = sxy[, 2]), coords = c("x", "y"), crs = TA_UTM)
pr <- st_intersects(st_buffer(ss, 300, nQuadSegs = 8), ss)          # points within ~300 m (exact distance applied below)
i <- rep(seq_along(pr), lengths(pr)); j <- unlist(pr); k <- i < j; i <- i[k]; j <- j[k]
dd <- sqrt((sxy[i, 1] - sxy[j, 1])^2 + (sxy[i, 2] - sxy[j, 2])^2); k <- dd < 300; i <- i[k]; j <- j[k]; dd <- dd[k]
x <- as.numeric(!sm$visited)
z_all <- x - mean(x); z_dis <- x - ave(x, sm$district)
br <- c(0, 10, 25, 50, 75, 100, 150, 200, 300)
cg <- tibble(band = cut(dd, br, right = FALSE), same = x[i] == x[j], za = z_all[i] * z_all[j], zd = z_dis[i] * z_dis[j]) %>%
  group_by(band) %>% summarise(pairs = n(), p_same = mean(same), moran_I = length(x) * mean(za) / sum(z_all^2),
                               moran_I_within_district = length(x) * mean(zd) / sum(z_dis^2), .groups = "drop")
p0 <- mean(x); cg$p_same_if_random <- p0^2 + (1 - p0)^2
print(as.data.frame(cg %>% mutate(across(where(is.numeric) & !pairs, ~ round(., 3)))))
write.csv(cg, paste0(od, "s2_2_correlogram.csv"), row.names = FALSE)
mid <- (head(br, -1) + tail(br, -1)) / 2
g2 <- ggplot(cg %>% mutate(mid = mid), aes(mid, moran_I_within_district)) + geom_hline(yintercept = 0, colour = "grey60") +
  geom_line(colour = "#2C3E50", linewidth = 0.8) + geom_point(colour = "#2C3E50", size = 2.5) +
  scale_x_continuous(breaks = br) +
  labs(x = "Distance between buildings (m)", y = "Moran's I (within district)",
       title = "How far does 'not visited' status carry?", subtitle = "Similarity of building status by distance; 0 = no more alike than chance")
ggsave(paste0(od, "s2_2_correlogram.png"), g2, width = 8, height = 5, dpi = 150)
msg("2 done")

# ---- 3. where misses are ----
bb <- st_bbox(c(xmin = min(lab$lon) - 0.005, ymin = min(lab$lat) - 0.005, xmax = max(lab$lon) + 0.005, ymax = max(lab$lat) + 0.005), crs = st_crs(4326))
msg("3: reading OSM streets")
ln <- st_read(TA_OSM, layer = "lines", quiet = TRUE, wkt_filter = st_as_text(st_as_sfc(bb)))
ln <- ln[!is.na(ln$highway) & !ln$highway %in% c("construction", "proposed", "platform", "steps", "corridor", "elevator", "bus_stop", "raceway"), ]
msg("OSM street lines", nrow(ln))
ln <- st_transform(st_geometry(ln), TA_UTM)
if (!is.null(box)) ln <- st_collection_extract(st_intersection(ln, st_as_sfc(st_bbox(c(xmin = box[1], ymin = box[2], xmax = box[3], ymax = box[4]), crs = st_crs(TA_UTM)))), "LINESTRING")   # test: same crop as device data
msg("3: noding streets (union)"); un <- st_union(ln)
msg("3: merging through 2-way joins"); segs <- st_cast(st_line_merge(un), "LINESTRING")   # split at every intersection
segs <- st_sf(seg = seq_along(segs), len_m = as.numeric(st_length(segs)), geometry = segs)
msg("street segments", nrow(segs), "| total km", round(sum(segs$len_m) / 1000))
# sample points: vertices every <= 5 m along each segment, end vertices dropped (shared at intersections)
sv <- st_coordinates(st_segmentize(st_geometry(segs), 5)); sv <- as.data.frame(sv)
sv <- sv %>% group_by(L1) %>% filter(row_number() > 1, row_number() < n()) %>% ungroup()
sp <- st_as_sf(data.frame(seg = segs$seg[sv$L1], x = sv$X, y = sv$Y), coords = c("x", "y"), crs = TA_UTM)
msg("3: street sample points", nrow(sp), "- checking device data within 10 m")
stopifnot("street sampling failed: too few points for the street length" = nrow(sp) > 0.15 * sum(segs$len_m))   # expect ~1 per 5 m
spb <- st_buffer(st_geometry(sp), 10, nQuadSegs = 2)
near_dev <- chunked(length(spb), function(i) lengths(st_intersects(spb[i], VB$pts)) > 0, size = 100000, label = "3: near points")
rest <- which(!near_dev)
near_dev[rest] <- chunked(length(rest), function(i) lengths(st_intersects(spb[rest[i]], VB$seg30)) > 0, size = 100000, label = "3: near path pieces")
segs$trav_frac <- 0; tf <- tapply(near_dev, sp$seg, mean); segs$trav_frac[as.integer(names(tf))] <- tf
segs$travelled <- segs$trav_frac >= 0.5
msg("travelled segments", sum(segs$travelled), "of", nrow(segs), sprintf("(%.0f%% of length)", 100 * sum(segs$len_m[segs$travelled]) / sum(segs$len_m)))
key <- function(p) paste(round(st_coordinates(p)[, 1] * 2), round(st_coordinates(p)[, 2] * 2))
segs$k1 <- key(lwgeom::st_startpoint(segs)); segs$k2 <- key(lwgeom::st_endpoint(segs))
tk <- unique(c(segs$k1[segs$travelled], segs$k2[segs$travelled]))
segs$both_ends_travelled <- segs$k1 %in% tk & segs$k2 %in% tk
saveRDS(segs, paste0(od, "s2_street_segments.rds"))
msg("3: nearest street for each missed building")
nc <- st_centroid(st_geometry(nv)); ns <- chunked(length(nc), function(i) st_nearest_feature(nc[i], segs), size = 50000, label = "3: nearest street")
nd <- as.numeric(st_distance(nc, segs[ns, ], by_element = TRUE))
nv$where <- case_when(nd > 40 ~ "No street within 40 m",
                      segs$travelled[ns] ~ "Travelled street (far side or behind)",
                      segs$both_ends_travelled[ns] ~ "Untravelled street between travelled streets",
                      TRUE ~ "Untravelled street in a larger missed zone")
p3 <- st_drop_geometry(nv) %>% count(where, name = "missed_buildings") %>% mutate(pct = pct(missed_buildings / sum(missed_buildings))) %>% arrange(desc(missed_buildings))
print(as.data.frame(p3)); write.csv(p3, paste0(od, "s2_3_where_misses_are.csv"), row.names = FALSE)
saveRDS(tibble(fid = nv$fid, near_street_m = round(nd, 1), seg = segs$seg[ns], where = nv$where), paste0(od, "s2_missed_where.rds"))
write.csv(st_drop_geometry(nv) %>% count(district, where) %>% group_by(district) %>% mutate(pct = pct(n / sum(n))), paste0(od, "s2_3_where_misses_are_by_district.csv"), row.names = FALSE)
g3 <- ggplot(p3, aes(reorder(where, pct), pct)) + geom_col(fill = "#C0392B", width = 0.6) + coord_flip() +
  geom_text(aes(label = paste0(pct, "%")), hjust = -0.15, size = 3.5) + expand_limits(y = max(p3$pct) * 1.15) +
  labs(x = NULL, y = "% of missed buildings", title = "Where were missed buildings?", subtitle = "By nearest OSM street segment; travelled = at least half its length\nwithin 10 m of device data")
ggsave(paste0(od, "s2_3_where_misses_are.png"), g3, width = 9, height = 4.5, dpi = 150)
msg("3 done")

# ---- 4. GPS error while stationary ----
msg("4: GPS scatter")
gs <- VB$g %>% group_by(IMEI) %>% mutate(blk = (row_number() - 1) %/% 5) %>% group_by(IMEI, blk) %>%
  filter(n() == 5, max(ts) - min(ts) <= 600) %>% mutate(r = sqrt((x - median(x))^2 + (y - median(y))^2), rmax = max(r)) %>% ungroup()
p4 <- bind_rows(lapply(c(30, 50), function(gt) { z <- gs$r[gs$rmax <= gt]
  tibble(gate_m = gt, points = length(z), p50 = quantile(z, .5), p68 = quantile(z, .68), p90 = quantile(z, .9), p95 = quantile(z, .95)) }))
print(as.data.frame(p4 %>% mutate(across(p50:p95, ~ round(., 1))))); write.csv(p4, paste0(od, "s2_4_gps_stationary_scatter.csv"), row.names = FALSE)
msg("4 done")

msg("stage 2 done | total", round(difftime(Sys.time(), t0, units = "mins"), 1), "min")
