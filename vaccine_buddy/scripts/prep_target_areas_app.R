# prep_target_areas_app.R
# Builds the data bundle for the Shiny app in gts_target_areas_app/:
#   settlement extents, gridded U5 (rescaled to BRA), four targeted-area grids
#   (GTS v1, GTS v2, revised, simple 100 m clipped to health areas),
#   district / health area / team area borders, plus the methods and per-district
#   totals shown in the side panel (the app shows the two grids selected).
# All heavy GIS work happens here so the deployed app only reads one .rds.
#
# Run scripts/gts_targeted_areas.R first, twice (from vaccine_buddy/):
#   Rscript scripts/gts_targeted_areas.R                       (revised)
#   Rscript scripts/gts_targeted_areas.R --simple              (simple 100 m, clipped)
# then:  Rscript scripts/prep_target_areas_app.R
# Output: gts_target_areas_app/app_data.rds

suppressPackageStartupMessages({
  library(sf)
  library(terra)
  library(dplyr)
  library(htmltools)
})
sf_use_s2(FALSE)

root <- c(".", "..")[file.exists(file.path(c(".", ".."), "data/gts_data"))][1]
if (is.na(root)) stop("Run from vaccine_buddy/ or vaccine_buddy/scripts/.")
D        <- file.path(root, "data/gts_data")
DER      <- file.path(D, "derived")
GRIDS    <- c(revised       = file.path(DER, "banadir_targeted_grid_derived.gpkg"),
              simple        = file.path(DER, "banadir_targeted_grid_derived_simple.gpkg"),
              revised_v2    = file.path(D, "derived_v2/banadir_targeted_grid_revised_v2.gpkg"),   # scripts/revised_grid_from_gts_v2.R
              revised_v9    = file.path(D, "derived_v9/banadir_targeted_grid_revised_v9.gpkg"))   # scripts/revised_grid_from_gts_v9.R
GTS_ZIPS <- c(gts    = file.path(D, "SOM_2026_BANADIR_Polio_round2_grid_v1.zip"),
              gts_v2 = file.path(D, "gts_20261124/06 - TAs/SOM_2026_BANADIR_Polio_round2_grid_v2.zip"),
              gts_v7 = file.path(D, "gts_v7/SOM_2026_BANADIR_Polio_round2_grid_v7.zip"),
              gts_v9 = file.path(D, "gts_v9/SOM_2026_BANADIR_Polio_round2_grid_v9.zip"))
GTS_LAYER <- c(gts_v7 = "SOM_2026_BANADIR_Polio_round2_grid_v7.shp",   # v7 zip also holds reporting/health_reporting.shp
               gts_v9 = "SOM_2026_BANADIR_Polio_round2_grid_v9.shp")
SCALED   <- file.path(DER, "population_v1_under5_u5pop_scaled.tif")
U5_ZIP   <- file.path(D, "Banadir_boundaries_U5_2026-11-17.zip")
APP_DIR  <- file.path(root, "gts_target_areas_app")
for (f in c(GRIDS, GTS_ZIPS, SCALED, U5_ZIP)) if (!file.exists(f)) stop("Missing ", f, " (run scripts/gts_targeted_areas.R first)")
dir.create(APP_DIR, showWarnings = FALSE)

# Grid options, in dropdown order (key -> label)
OPTS <- c(gts = "GTS v1", gts_v2 = "GTS v2", gts_v7 = "GTS v7 (11-25)", gts_v9 = "GTS v9 (11-25)",
          revised = "Revised", revised_v2 = "Revised v2 (11-24 final)", revised_v9 = "Revised v9 (GTS v9 cleaned)",
          simple = "100 m grid, clipped to health areas")

# Rules used for the revised grid (keep in step with gts_targeted_areas.R)
RULES <- list(dense = 150, merge = 10, merge_max = 6, merge_stop = 30)

vz  <- function(zip, layer = NULL) paste0("/vsizip/", zip, if (!is.null(layer)) paste0("/", layer))
rd  <- function(p) st_make_valid(st_zm(st_transform(st_read(p, quiet = TRUE), 4326)))
fmt <- function(x, d = 0) format(round(x, d), big.mark = ",", nsmall = d, scientific = FALSE, trim = TRUE)
esc <- htmlEscape

# ---- Layers -----------------------------------------------------------------
message("Reading layers")
districts <- rd(vz(U5_ZIP, "banadir_districts.shp"))
health    <- rd(vz(file.path(D, "banadir_health_areas_2026-11-20_cleaned.zip")))
teams     <- rd(vz(file.path(D, "banadir_team_areas_2026-11-20_cleaned.zip")))
gts_l     <- sapply(names(GTS_ZIPS), function(k) rd(vz(GTS_ZIPS[[k]], if (k %in% names(GTS_LAYER)) GTS_LAYER[[k]])),
                    simplify = FALSE)
derived   <- lapply(GRIDS, function(f) st_make_valid(st_zm(st_transform(st_read(f, layer = "grid", quiet = TRUE), 4326))))
settle    <- st_make_valid(st_zm(st_read(file.path(D, "2026-11 Banadir - settlements.gpkg"), quiet = TRUE)))
settle    <- rmapshaper::ms_simplify(settle, keep = 0.08, keep_shapes = TRUE)   # display only
pop       <- rast(SCALED)

area_ha <- function(x) as.numeric(st_area(st_transform(x, 32638))) / 1e4

for (k in names(gts_l)) {
  x <- gts_l[[k]]
  x$area_ha <- area_ha(x); x$dens <- x$est_pop / x$area_ha; x$u5 <- x$est_pop
  gpt <- suppressWarnings(st_point_on_surface(st_geometry(x)))
  x$dist_id <- districts$dist_id[sapply(st_intersects(gpt, districts), function(i) if (length(i)) i[1] else NA)]
  x$popup <- sprintf("<b>%s cell %s</b><br>Type: %s<br>U5 (Novel-T): %s<br>Area: %s ha",
                     OPTS[[k]], x$id, x$aggregatio, fmt(x$est_pop, 1), fmt(x$area_ha, 2))
  gts_l[[k]] <- x
}

for (k in names(derived)) {
  x <- derived[[k]]
  x$area_ha <- area_ha(x)
  x$u5 <- if (!is.null(x$pop_u5)) x$pop_u5 else x$est_pop        # revised_v2 stores the BRA-scaled U5 as est_pop
  x$dens <- x$u5 / x$area_ha
  if (is.null(x$clipped)) x$clipped <- FALSE                     # --no-clip grids have no clipped column
  x$popup <- sprintf("<b>%s cell %s</b><br>Type: %s%s<br>U5: <b>%s</b><br>Area: %s ha<br>%s | %s | %s",
                     OPTS[[k]], x$id, x$aggregatio,
                     ifelse(x$clipped %in% TRUE, " (clipped at health-area border)", ""),
                     fmt(x$u5, 1), fmt(x$area_ha, 2), esc(x$district), esc(x$ha_name), esc(x$ta_name))
  derived[[k]] <- x
}
grids <- c(gts_l, derived)[names(OPTS)]

# ---- Side-panel data ----------------------------------------------------------
# Per-district U5: BRA plus one column per grid (the app shows the two selected)
tab <- st_drop_geometry(districts) |> select(district, dist_id, bra = u5_pop) |> arrange(district)
for (k in names(grids)) {
  s <- st_drop_geometry(grids[[k]]) |> group_by(dist_id) |> summarise(v = sum(u5, na.rm = TRUE))
  tab[[k]] <- s$v[match(tab$dist_id, s$dist_id)]
}
tab$dist_id <- NULL

# Methods: one row per rule, one column per grid
methods <- data.frame(
  rule = c("Population", "Cell size", "Split to 50 m", "Merge", "Small settlements with no cell centre",
           "Health area borders", "Cells"),
  gts = c("Novel-T raster v1", "100 m", "&gt; 300 U5", "&lt; 30 U5, max 10 cells", "Own cell", "Cells cross",
          fmt(nrow(grids$gts))),
  gts_v2 = c("Novel-T raster v2 (rescaled by Novel-T; total = BRA)", "100 m", "&gt; 300 U5", "&lt; 30 U5, max 10 cells",
             "Own cell", "Cells cross", fmt(nrow(grids$gts_v2))),
  gts_v7 = c(sprintf("Novel-T raster (GTS est_pop; total %s, not rescaled to BRA)", fmt(sum(grids$gts_v7$u5, na.rm = TRUE))),
             "100 m", "Yes (50 m cells); threshold not stated by GTS", "Yes, up to 5 cells; threshold not stated by GTS",
             "Own cell (settlement islands)", "Cells cut at the 11-17 health areas (not the 11-20 cleaned ones)",
             fmt(nrow(grids$gts_v7))),
  gts_v9 = c(sprintf("Novel-T raster (GTS est_pop; total %s, not rescaled to BRA)", fmt(sum(grids$gts_v9$u5, na.rm = TRUE))),
             "100 m", "Yes (50 m cells); threshold not stated by GTS", "Yes, up to 5 cells; threshold not stated by GTS",
             "Own cell (settlement islands)",
             "Cells cut at older health-area lines; 11-20 cleaned borders still run through cells",
             fmt(nrow(grids$gts_v9))),
  revised_v9 = c("11-24 raster (Novel-T v2 scaled to BRA); one factor per district so cells sum to BRA (raster U5 in holes goes to the cells)",
                 "GTS v9 cells (100 m)", "As GTS v9", "As GTS v9",
                 "GTS v9 islands, touching ones joined; majority health area. Settlements GTS left out stay out",
                 paste("GTS pieces of the same cell rejoined, then cut at the 11-20 borders; pieces under 75% of a cell",
                       "(merged blocks: under 1 ha) merged into a neighbour, same health area first; a piece with no",
                       "neighbour keeps its cell whole"),
                 fmt(nrow(grids$revised_v9))),
  revised = c("Novel-T raster scaled to BRA district totals", "100 m", paste0("&gt; ", RULES$dense, " U5"),
              sprintf("&lt; %s U5, max %s cells or %s U5", RULES$merge, RULES$merge_max, RULES$merge_stop),
              "Own cell", "Cells clipped; pieces under half a cell merged into a neighbour", fmt(nrow(grids$revised))),
  revised_v2 = c("Novel-T raster v2 scaled to BRA district totals", "100 m", "&gt; 150 U5",
                 "&lt; 10 U5, max 6 cells or 30 U5", "Own cell (whole settlement; may cross health area borders)",
                 paste("Cells clipped; pieces under 75% of a cell (merged blocks: under 1 ha) merged into a neighbour,",
                       "same health area first, else across the border; a cell with no neighbour is kept whole.",
                       "No cell under these sizes"),
                 fmt(nrow(grids$revised_v2))),
  simple = c("Novel-T raster scaled to BRA district totals", "100 m", "None", "None", "None",
             "Cells clipped; pieces under half a cell merged into a neighbour", fmt(nrow(grids$simple))),
  stringsAsFactors = FALSE)

# ---- Slimmed layers -----------------------------------------------------------
settle$popup <- sprintf("<b>Settlement</b><br>Buildings: %s<br>Area: %s ha", fmt(settle$bldg_count), fmt(settle$area_m2 / 1e4, 1))
slim <- function(x, cols) { x <- x[, cols]; st_geometry(x) <- "geometry"; x }
pop_ha <- pop / (cellSize(pop, unit = "m") / 1e4)
pop_ha[pop_ha <= 0.05] <- NA

bundle <- list(
  built      = format(Sys.time(), "%Y-%m-%d %H:%M"),
  opts       = OPTS,
  districts  = slim(districts, "district"),
  dist_lines = st_cast(slim(districts, "district"), "MULTILINESTRING"),
  dist_pts   = suppressWarnings(st_point_on_surface(slim(districts, "district"))),
  ha_lines   = st_cast(slim(health |> mutate(label = paste(district, ha_name, sep = " | ")), "label"), "MULTILINESTRING"),
  ta_lines   = st_cast(slim(teams |> mutate(label = paste(district, ha_name, ta_name, sep = " | ")), "label"), "MULTILINESTRING"),
  settle     = slim(settle, "popup"),
  grids      = lapply(grids, slim, c("dens", "popup")),
  pop_ha     = wrap(pop_ha),
  methods    = methods,
  tab        = tab
)
out <- file.path(APP_DIR, "app_data.rds")
saveRDS(bundle, out, compress = "xz")
message(sprintf("Wrote %s (%.1f MB)", normalizePath(out), file.size(out) / 1e6))
