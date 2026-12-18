# Stage 4: export the chosen target-area version (street-aligned grid 40 m, >=2 points rule) as a GTS shapefile
# in the November target-area field layout. Team areas are left out (not used in the field).
# Population (raster_u5, est_pop): ESTIMATED by sharing each November target area's values by area overlap, then scaled so each
#   health-area total equals the November health-area total;
#   new cells outside every November target area get 0 (flagged pop_src = "none").
# admin_link: November district and health-area indices only (team-area level dropped -- ASSUMED acceptable to GTS).
# Output: ../vaccine_buddy/data/gts_data/ta_eval_stage3/final/banadir_target_areas_40m_<date>.shp
source("scripts/ta_eval_helpers.R")
suppressMessages(library(jsonlite))
VER <- "Street-aligned grid 40 m"; CS <- 40
od <- paste0(TA_GD, "ta_eval_stage3/final/"); dir.create(od, showWarnings = FALSE)
out <- paste0(od, "banadir_target_areas_40m_", format(Sys.Date()), ".shp")

x <- st_read(paste0(TA_GD, "ta_eval_stage3/schemes/schemes_banadir.gpkg"), layer = "Street_aligned_grid_40_m", quiet = TRUE)
x <- st_sf(st_drop_geometry(x)[, c("ha_id", "buildings")], geometry = st_geometry(x)) %>% st_transform(TA_UTM)
nov <- st_read(TA_V9, quiet = TRUE) %>% st_make_valid() %>% st_transform(TA_UTM)
msg("cells:", nrow(x), "| November target areas:", nrow(nov))

# district / health-area names and GTS admin indices from the November file
lk <- st_drop_geometry(nov) %>% distinct(ha_id, .keep_all = TRUE) %>% select(ha_id, ha_name, district, dist_id, admin_link)
lk$admin_link <- vapply(lk$admin_link, function(s) { a <- fromJSON(s); toJSON(a[!grepl("Team Areas", names(a))], auto_unbox = TRUE) }, "")
x <- x %>% left_join(lk, by = "ha_id")
if (any(is.na(x$dist_id))) stop("cells with a health area not in the November file: ", sum(is.na(x$dist_id)))

# population: area-weighted share of November raster_u5 / est_pop
t0 <- Sys.time(); x$cell <- seq_len(nrow(x)); nov$nov_area <- as.numeric(st_area(nov))
ov <- suppressWarnings(st_intersection(x[, "cell"], nov[, c("raster_u5", "est_pop", "nov_area")]))
ov$w <- as.numeric(st_area(ov)) / ov$nov_area
pop <- st_drop_geometry(ov) %>% group_by(cell) %>% summarise(raster_u5 = sum(raster_u5 * w), est_pop = sum(est_pop * w), cover = sum(w * nov_area), .groups = "drop")
x <- x %>% left_join(pop, by = "cell")
x$area_m2 <- as.numeric(st_area(x))
x$pop_src <- ifelse(is.na(x$cover), "none", ifelse(x$cover < 0.99 * x$area_m2, "partial", "nov_ta"))
x$raster_u5[is.na(x$raster_u5)] <- 0; x$est_pop[is.na(x$est_pop)] <- 0
# scale within each health area so totals match the November health-area totals (ASSUMPTION, user-approved 12-18);
# a health area whose cells got no population at all is shared by building count instead
ht <- st_drop_geometry(nov) %>% group_by(ha_id) %>% summarise(nov_u5 = sum(raster_u5), nov_pop = sum(est_pop), .groups = "drop")
x <- x %>% left_join(ht, by = "ha_id") %>% group_by(ha_id) %>%
  mutate(raster_u5 = if (sum(raster_u5) > 0) raster_u5 * nov_u5 / sum(raster_u5) else nov_u5 * buildings / sum(buildings),
         est_pop = if (sum(est_pop) > 0) est_pop * nov_pop / sum(est_pop) else nov_pop * buildings / sum(buildings)) %>% ungroup() %>% select(-nov_u5, -nov_pop)
x$pop_src <- paste0(x$pop_src, "_scaled_to_nov_ha")
msg(sprintf("population shared from November target areas in %.1f min | cells: %s", as.numeric(difftime(Sys.time(), t0, units = "mins")),
            paste(names(table(x$pop_src)), table(x$pop_src), collapse = ", ")))

# order cells within each health area north to south, west to east; number per district and per health area
cc <- st_coordinates(st_centroid(st_geometry(x))); x$cy <- -round(cc[, 2] / CS); x$cx <- cc[, 1]
x <- x %>% arrange(district, ha_name, cy, cx) %>% group_by(dist_id) %>% mutate(n_d = row_number()) %>%
  group_by(ha_id) %>% mutate(n_h = row_number()) %>% ungroup()
x <- x %>% mutate(id = row_number(), tgt_id = sprintf("%s-%05d", dist_id, n_d), tgt_name = sprintf("%s / %s / %04d", district, ha_name, n_h),
                  aggregatio = "base", resolution = CS, cell_width = CS, cell_heigh = CS, clipped = area_m2 < 0.99 * CS^2,
                  raster_u5 = round(raster_u5, 1), est_pop = round(est_pop, 1), area_m2 = round(area_m2), name = tgt_name, output_var = "cells")
x <- x %>% select(id, tgt_id, tgt_name, aggregatio, resolution, cell_width, cell_heigh, clipped, area_m2, raster_u5, est_pop, pop_src,
                  buildings, district, dist_id, ha_name, ha_id, admin_link, name, output_var) %>% st_transform(4326)

# checks
stopifnot(!anyDuplicated(x$tgt_id), nrow(x) == 79945)
msg("buildings in cells:", sum(x$buildings), "| cells without buildings:", sum(x$buildings == 0),
    "| est_pop total: new", round(sum(x$est_pop)), "vs November", round(sum(nov$est_pop)))
st_write(x, out, delete_dsn = TRUE, quiet = TRUE, layer_options = "ENCODING=UTF-8")
msg("written:", out, "|", round(sum(file.size(list.files(od, pattern = tools::file_path_sans_ext(basename(out)), full.names = TRUE))) / 1e6, 1), "MB")
