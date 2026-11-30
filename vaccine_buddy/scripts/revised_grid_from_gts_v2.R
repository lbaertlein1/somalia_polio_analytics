# revised_grid_from_gts_v2.R
# =============================================================================
# Revised targeted-area grid for Banadir (SIA 2026 Round 1), built from the
# GTS / Novel-T v2 delivery (24 Nov 2026) and scaled to the BRA district
# under-5 totals exactly.
#
# The grid follows the GTS method (100 m cells over settlements, dense cells
# split, sparse cells merged, small separate settlements kept as "islands"),
# with revised thresholds, and cells clipped at health-area borders so that
# every cell lies in exactly one health area.
#
# ---- Method -------------------------------------------------------------------
#  0. Population   Novel-T v2 under-5 raster, rescaled per district so each
#                  district's pixels sum to its BRA u5_pop (a pixel belongs to
#                  the district containing its centre).
#  1. Base cells   100 m cells on a UTM 38N lattice aligned to round 100 m.
#                  A cell is kept when its centre lies inside a settlement
#                  extent, and goes to the health area containing its centre.
#  2. Dense split  A 100 m cell with more than SPLIT_U5 under-5s is split into
#                  four 50 m cells; each goes to the health area of its own
#                  centre.
#  3. Rural merge  Neighbouring 100 m cells (sharing an edge, same health area)
#                  with fewer than MERGE_U5 under-5s each are merged, scanning
#                  from the north-west; a group stops growing at
#                  MERGE_MAX_CELLS cells or MERGE_STOP_U5 under-5s. A low cell
#                  with no low neighbour stays a single 100 m cell.
#  4. Islands      Each separate part of a settlement with no 100 m cell centre
#                  inside it and less than ISLAND_MAX_COVER of its area under
#                  the cells above becomes one cell with the settlement's
#                  outline. Islands are never cut at health-area borders: an
#                  island goes to the health area holding most of it. Ground
#                  outside every health area is trimmed off unless that leaves
#                  the island under MIN_PIECE_M2["settlement_island"] (4,000 m2;
#                  every settlement part is >= 4,275 m2, one building's extent).
#  5. Clip/absorb  Every other cell is cut at health-area borders (and trimmed
#                  where the health areas end). A cut piece is small when it is
#                  under the threshold for its type:
#                      100 m cell          MIN_PIECE_M2["base"]           7,500 m2
#                      50 m dense cell     MIN_PIECE_M2["dense"]          1,875 m2
#                      merged rural block  MIN_PIECE_M2["rural_merged"]  10,000 m2
#                  Kept cells = uncut cells, pieces at or above their
#                  threshold, and islands.
#                  5a. If a small piece touches no kept cell, its cell is not
#                      cut: the whole cell is kept (crossing the border) in the
#                      health area of its largest piece, trimmed to the health
#                      areas unless that leaves it under its threshold.
#                  5b. Every other small piece joins the kept cell (any type)
#                      sharing the longest border with it, in its own health
#                      area if one touches, otherwise in another health area
#                      (that cell then crosses the border). Pieces never join
#                      other small pieces, so the result does not depend on
#                      processing order.
#                  Nothing is dropped except ground outside the health areas,
#                  and no cell is left under its threshold.
#  6. Population   Each final cell's under-5 = exact sum of the rescaled raster
#                  under it (raster_u5); est_pop = raster_u5 x a per-district
#                  factor so cells sum exactly to BRA u5_pop (the factor makes
#                  up for under-5s on pixels outside any cell).
#                  District from the health area; team area = the team area of
#                  that health area under a point inside the cell (nearest
#                  team area of the health area if none).
# 6b. IDs, GTS     Cells sorted by district, health area, team number, then
#     fields       north to south and west to east. tgt_id / tgt_name / id
#                  numbered in that order. admin_link links each cell to its
#                  district, health area and team area in GTS (see fields).
#  7. Checks       District totals = BRA; no cell under its threshold; every
#                  settlement part has a cell over it; each cell's interior point lies in
#                  its own health area; IDs unique; cell-size quality check
#                  (written to quality_check.txt).
#  8. Write        GeoPackage, GTS shapefile (+ zip), tables; the shapefile is
#                  read back from the zip and checked.
#
# Known small overlaps (left as they are; cutting them breaks the shapefile):
#   an island may overlap neighbouring cells by up to ISLAND_MAX_COVER of its
#   area (about 460 m2 in total), plus slivers under 1 m2 where cells meet.
#   The overlap after reading the shapefile back is reported at the end.
#
# ---- Usage ----------------------------------------------------------------------
#   From vaccine_buddy/:  Rscript scripts/revised_grid_from_gts_v2.R
#   Run time: about 15 minutes (step 5 is the slow part).
#
# ---- Outputs (data/gts_data/derived_v2/) -------------------------------------------
#   <SHP_NAME>.zip, <SHP_NAME>/<SHP_NAME>.shp   final grid, shapefile for GTS upload
#   banadir_targeted_grid_revised_v2.gpkg   layers: grid (same fields), health_areas, team_areas
#   population_by_district.csv / _health_area.csv / _team_area.csv
#   raster_rescale_factors.csv, population_v2_under5_bra_scaled.tif
#   comparison_with_gts_v2.txt, quality_check.txt
#   run_log.txt                              settings, input checksums, R session
#
# Grid fields:
#   id           1..n in the sort order above
#   tgt_id       district code + number within the district (e.g. BAN-ADA-0001)
#   tgt_name     district / health area / team / number within the team area
#   aggregatio   base | dense | rural_merged | settlement_island
#   resolution, cell_width, cell_heigh (m); parent_cel (cells merged; 1 otherwise)
#   clipped      cut at a health-area border or absorbed a piece
#   crosses_ha   crosses a health-area border
#   kept_whole   not cut: a piece had no kept neighbour
#   beyond_ha    keeps ground outside the health areas to stay above its threshold
#   area_m2, raster_u5
#   est_pop      final under-5, sums exactly to BRA u5_pop per district
#   district, dist_id, ha_name, ha_id, ta_name, ta_id   (20 Nov 2026 boundaries)
#   admin_link   {"<district layer>": i, "<health area layer>": j, "<team area layer>": k}
#                0-based row of the cell's district / health area / team area in the
#                boundary files as uploaded to GTS (GTS numbers areas by row order
#                from 0, as in the Novel-T grid); layer names in GTS_LAYERS
#   name         = tgt_name;  output_var = "cells"   (GTS fields)
# =============================================================================

suppressPackageStartupMessages({
  library(sf)
  library(terra)
  library(dplyr)
})
sf_use_s2(FALSE)

# ---- Settings -----------------------------------------------------------------------
CELL_M           <- 100                 # base cell size (m)
SPLIT_U5         <- 150                 # split a 100 m cell into four 50 m cells when U5 > this
MERGE_U5         <- 10                  # merge 100 m cells with U5 < this
MERGE_MAX_CELLS  <- 6                   # max 100 m cells per merged group
MERGE_STOP_U5    <- 30                  # stop growing a group once it holds this many U5
ISLAND_MAX_COVER <- 0.01                # island only if < 1% of it is already under cells
MIN_PIECE_M2     <- c(base = 7500,      # 75% of a 100 m cell
                      dense = 1875,     # 75% of a 50 m cell
                      rural_merged = 10000,
                      settlement_island = 4000)   # just under one building's extent (smallest settlement 4,280 m2)
UTM              <- 32638               # WGS 84 / UTM zone 38N
GTS_LAYERS       <- c(dist = "Banadir Districts Nov 2026",      # layer names in GTS, used in admin_link
                      ha   = "Banadir Health Areas Nov 2026",
                      ta   = "Banadir Team Areas Nov 2026")

# ---- Paths ----------------------------------------------------------------------------
root <- c(".", "..")[file.exists(file.path(c(".", ".."), "data/gts_data"))][1]
if (is.na(root)) stop("Run from vaccine_buddy/ (or vaccine_buddy/scripts/).")
D <- file.path(root, "data/gts_data")
IN <- c(
  raster       = file.path(D, "gts_20261124/02 - Rapid Population Estimate/Banaadir_population_v2_under5.tif"),
  settlements  = file.path(D, "2026-11 Banadir - settlements.gpkg"),
  districts_u5 = file.path(D, "Banadir_boundaries_U5_2026-11-17.zip"),     # BRA u5_pop per district
  health       = file.path(D, "banadir_health_areas_2026-11-20_cleaned.zip"),
  teams        = file.path(D, "banadir_team_areas_2026-11-20_cleaned.zip"),
  gts_v2       = file.path(D, "gts_20261124/06 - TAs/SOM_2026_BANADIR_Polio_round2_grid_v2.zip")  # comparison only
)
missing <- IN[!file.exists(IN)]
if (length(missing)) stop("Missing input(s):\n  ", paste(missing, collapse = "\n  "))
OUT  <- file.path(D, "derived_v2")
NAME <- "banadir_targeted_grid_revised_v2"                       # GeoPackage
SHP_NAME <- "banadir_targeted_grid_revised_v2_final_2026-11-24"   # GTS shapefile
dir.create(OUT, showWarnings = FALSE)

# ---- Helpers ----------------------------------------------------------------------------
t_start <- Sys.time()
say <- function(...) message(format(Sys.time(), "%H:%M:%S"), "  ", sprintf(...))
fmt <- function(x, d = 0) format(round(x, d), big.mark = ",", nsmall = d, scientific = FALSE, trim = TRUE)

read_layer <- function(path, layer = NULL) {
  src <- if (grepl("\\.zip$", path)) paste0("/vsizip/", path, if (!is.null(layer)) paste0("/", layer)) else path
  st_read(src, quiet = TRUE) |> st_zm() |> st_make_valid()
}

square <- function(x, y, s) {
  h <- s / 2
  st_polygon(list(rbind(c(x - h, y - h), c(x + h, y - h), c(x + h, y + h), c(x - h, y + h), c(x - h, y - h))))
}
squares <- function(x, y, s) st_sfc(Map(square, x, y, s), crs = UTM)

# index of the health area containing each point (NA if none)
ha_at <- function(x, y) {
  pts <- st_as_sf(data.frame(x = x, y = y), coords = c("x", "y"), crs = UTM)
  vapply(st_intersects(pts, health), function(i) if (length(i)) i[1] else NA_integer_, integer(1))
}

# exact under-5 sum of the rescaled raster under each polygon
u5_sum <- function(polys) {
  v <- vect(st_transform(st_geometry(polys), st_crs(crs(pop))))
  x <- terra::extract(pop, v, fun = sum, exact = TRUE, na.rm = TRUE)[[2]]
  x[is.na(x)] <- 0
  x
}

# ---- Inputs --------------------------------------------------------------------------------
say("Reading inputs")
dist_u5 <- read_layer(IN[["districts_u5"]], "banadir_districts.shp")
target  <- st_drop_geometry(dist_u5) |> transmute(dist_id, district_u5 = as.numeric(u5_pop))
if (anyDuplicated(target$dist_id) || anyNA(target$district_u5)) stop("Could not read one u5_pop per district.")
health  <- read_layer(IN[["health"]]) |> st_transform(UTM)
teams   <- read_layer(IN[["teams"]])  |> st_transform(UTM)
settle  <- read_layer(IN[["settlements"]]) |> st_transform(UTM)
st_geometry(settle) <- "geometry"
settle$sid <- seq_len(nrow(settle))
health$ha_idx <- seq_len(nrow(health))
pop_raw <- rast(IN[["raster"]])
bad <- union(setdiff(target$dist_id, health$dist_id), setdiff(health$dist_id, target$dist_id))
if (length(bad)) stop("District codes differ between BRA districts and health areas: ", paste(bad, collapse = ", "))
say("  %d districts (BRA U5 %s), %d health areas, %d team areas, %d settlements",
    nrow(target), fmt(sum(target$district_u5)), nrow(health), nrow(teams), nrow(settle))

# ---- 0. Rescale the raster to BRA district totals --------------------------------------------
say("0. Rescaling raster to BRA district totals")
d4326 <- st_transform(dist_u5, crs(pop_raw))
d4326$didx <- seq_len(nrow(d4326))
dist_r <- rasterize(vect(d4326), pop_raw, field = "didx")            # pixel -> district of its centre
zs <- zonal(pop_raw, dist_r, fun = "sum", na.rm = TRUE)
names(zs) <- c("didx", "raster_u5")
rescale <- st_drop_geometry(d4326) |> select(didx, dist_id, district, u5_pop) |>
  left_join(zs, by = "didx") |> mutate(factor = u5_pop / raster_u5)
if (anyNA(rescale$factor)) stop("A district has no raster pixels: ", paste(rescale$district[is.na(rescale$factor)], collapse = ", "))
pop <- pop_raw * classify(dist_r, as.matrix(rescale[, c("didx", "factor")]), others = NA)
pop[is.na(pop)] <- 0
names(pop) <- "u5_bra_scaled"
writeRaster(pop, file.path(OUT, "population_v2_under5_bra_scaled.tif"), overwrite = TRUE, gdal = "COMPRESS=LZW")
write.csv(rescale, file.path(OUT, "raster_rescale_factors.csv"), row.names = FALSE)
say("  raster %s -> %s; district factors %.3f to %.3f",
    fmt(global(pop_raw, "sum", na.rm = TRUE)[[1]]), fmt(global(pop, "sum", na.rm = TRUE)[[1]]),
    min(rescale$factor), max(rescale$factor))

# ---- 1. Base cells --------------------------------------------------------------------------------
say("1. Base %d m cells with their centre in a settlement", CELL_M)
bb  <- st_bbox(settle)
lat <- rast(xmin = floor(bb[["xmin"]] / CELL_M) * CELL_M, ymin = floor(bb[["ymin"]] / CELL_M) * CELL_M,
            xmax = ceiling(bb[["xmax"]] / CELL_M) * CELL_M, ymax = ceiling(bb[["ymax"]] / CELL_M) * CELL_M,
            res = CELL_M, crs = paste0("EPSG:", UTM))
in_settle <- rasterize(vect(settle), lat, field = "sid", touches = FALSE)   # value at cell centre
cells <- which(!is.na(values(in_settle)))
xy <- xyFromCell(lat, cells)
base <- tibble(x = xy[, 1], y = xy[, 2], col = colFromCell(lat, cells), row = rowFromCell(lat, cells))
base$ha_idx <- ha_at(base$x, base$y)
base <- base[!is.na(base$ha_idx), ]                                       # centre outside every health area
base_sf <- st_sf(base, geometry = squares(base$x, base$y, CELL_M))
base_sf$raster_u5 <- u5_sum(base_sf)
say("  %s cells", fmt(nrow(base_sf)))

# ---- 2. Dense split ---------------------------------------------------------------------------------
say("2. Splitting cells with more than %s U5 into 50 m cells", SPLIT_U5)
is_dense <- base_sf$raster_u5 > SPLIT_U5
q <- CELL_M / 4
dense <- tibble(x = rep(base_sf$x[is_dense], each = 4) + rep(c(-q, q, -q, q), sum(is_dense)),
                y = rep(base_sf$y[is_dense], each = 4) + rep(c(-q, -q, q, q), sum(is_dense)))
dense$ha_idx <- ha_at(dense$x, dense$y)
dense <- dense[!is.na(dense$ha_idx), ]
dense_sf <- st_sf(dense, geometry = squares(dense$x, dense$y, CELL_M / 2))
dense_sf$raster_u5 <- u5_sum(dense_sf)
dense_sf <- dense_sf |> mutate(aggregatio = "dense", resolution = CELL_M / 2, parent_cel = 1L) |>
  select(ha_idx, raster_u5, aggregatio, resolution, parent_cel)
base_sf <- base_sf[!is_dense, ]
say("  %s cells split into %s 50 m cells", fmt(sum(is_dense)), fmt(nrow(dense_sf)))

# ---- 3. Rural merge ---------------------------------------------------------------------------------
say("3. Merging neighbouring cells with fewer than %s U5", MERGE_U5)
low  <- base_sf$raster_u5 < MERGE_U5
pos  <- setNames(seq_len(nrow(base_sf)), paste(base_sf$col, base_sf$row))
grp  <- rep(NA_integer_, nrow(base_sf))
n_grp <- 0L
for (i in order(base_sf$row, base_sf$col)) {                              # north-west first
  if (!low[i] || !is.na(grp[i])) next
  n_grp <- n_grp + 1L
  grp[i] <- n_grp; members <- 1L; total <- base_sf$raster_u5[i]; queue <- i
  while (length(queue) && members < MERGE_MAX_CELLS && total < MERGE_STOP_U5) {
    j <- queue[1]; queue <- queue[-1]
    nb <- pos[paste(base_sf$col[j] + c(1, -1, 0, 0), base_sf$row[j] + c(0, 0, 1, -1))]
    for (k in nb[!is.na(nb)]) {
      if (members >= MERGE_MAX_CELLS || total >= MERGE_STOP_U5) break
      if (low[k] && is.na(grp[k]) && base_sf$ha_idx[k] == base_sf$ha_idx[i]) {
        grp[k] <- n_grp; members <- members + 1L; total <- total + base_sf$raster_u5[k]; queue <- c(queue, k)
      }
    }
  }
}
size <- tabulate(grp, nbins = n_grp)
grp[!is.na(grp) & size[pmax(grp, 1L)] == 1] <- NA                         # singletons stay 100 m cells
base_sf$grp <- grp
merged_sf <- base_sf[!is.na(grp), ] |>
  group_by(grp) |>
  summarise(ha_idx = first(ha_idx), raster_u5 = sum(raster_u5), parent_cel = n(), .groups = "drop") |>
  mutate(aggregatio = "rural_merged", resolution = CELL_M) |>
  select(ha_idx, raster_u5, aggregatio, resolution, parent_cel)
plain_sf <- base_sf[is.na(grp), ] |>
  mutate(aggregatio = "base", resolution = CELL_M, parent_cel = 1L) |>
  select(ha_idx, raster_u5, aggregatio, resolution, parent_cel)
say("  %s cells merged into %s groups; %s single 100 m cells",
    fmt(sum(!is.na(grp))), fmt(nrow(merged_sf)), fmt(nrow(plain_sf)))

# ---- 4. Settlement islands --------------------------------------------------------------------------
# Islands are whole settlement parts (never cut at health-area borders). Ground
# outside every health area is trimmed off, unless that would leave the island
# under its size threshold, in which case it keeps its full outline.
say("4. Settlement islands")
cells_sf <- bind_rows(plain_sf, dense_sf, merged_sf)
ha_union <- st_union(st_geometry(health))
parts <- suppressWarnings(st_cast(st_cast(settle[, "sid"], "MULTIPOLYGON"), "POLYGON"))   # separate parts
centres <- st_as_sf(base, coords = c("x", "y"), crs = UTM)               # every kept 100 m centre
parts <- parts[lengths(st_intersects(parts, centres)) == 0, ]
hits <- st_intersects(parts, cells_sf)
cover <- vapply(seq_len(nrow(parts)), function(i) {
  if (!length(hits[[i]])) return(0)
  as.numeric(st_area(st_intersection(st_geometry(parts)[i], st_union(st_geometry(cells_sf)[hits[[i]]])))) /
    as.numeric(st_area(st_geometry(parts)[i]))
}, numeric(1))
parts <- parts[cover < ISLAND_MAX_COVER, ]
parts$pid <- seq_len(nrow(parts))
ins <- suppressWarnings(st_intersection(parts[, "pid"], st_sf(geometry = ha_union)))
ins <- suppressWarnings(st_collection_extract(ins[st_dimension(ins) == 2, ], "POLYGON")) |>
  group_by(pid) |> summarise(.groups = "drop")
in_m2 <- as.numeric(st_area(ins))[match(parts$pid, ins$pid)]
in_m2[is.na(in_m2)] <- 0
keep_part <- in_m2 > 1                                                     # some ground inside the health areas
parts <- parts[keep_part, ]; in_m2 <- in_m2[keep_part]
full_outline <- in_m2 < MIN_PIECE_M2[["settlement_island"]]
gl_isl <- unclass(st_geometry(ins))[match(parts$pid, ins$pid)]
gl_isl[full_outline] <- unclass(st_geometry(parts))[full_outline]
islands_sf <- st_sf(isl_id = seq_len(nrow(parts)), beyond_ha = full_outline, geometry = st_sfc(gl_isl, crs = UTM))
ov <- suppressWarnings(st_intersection(islands_sf[, "isl_id"], health[, "ha_idx"]))
ov$a <- as.numeric(st_area(ov))
ov <- st_drop_geometry(ov) |> filter(a > 1) |> group_by(isl_id) |>
  summarise(ha_idx = ha_idx[which.max(a)], n_ha = n(), .groups = "drop")
islands_sf$ha_idx     <- ov$ha_idx[match(islands_sf$isl_id, ov$isl_id)]
islands_sf$crosses_ha <- ov$n_ha[match(islands_sf$isl_id, ov$isl_id)] > 1
islands_sf <- islands_sf[!is.na(islands_sf$ha_idx), ]                     # (only if <1 m2 in every health area)
say("  %s islands (%s cross a health-area border; %s keep ground outside the health areas to stay above %s m2)",
    fmt(nrow(islands_sf)), fmt(sum(islands_sf$crosses_ha)), fmt(sum(islands_sf$beyond_ha)),
    fmt(MIN_PIECE_M2[["settlement_island"]]))

# ---- 5. Clip at health-area borders, absorb small pieces ---------------------------------------------
say("5. Clipping %s cells at health-area borders (islands are not clipped)", fmt(nrow(cells_sf)))
cells_sf <- st_make_valid(cells_sf)
cells_sf$cell_id <- seq_len(nrow(cells_sf))
orig_geom <- st_geometry(cells_sf)
orig_m2   <- as.numeric(st_area(orig_geom))
pc <- suppressWarnings(st_intersection(cells_sf[, c("cell_id", "aggregatio", "resolution", "parent_cel")],
                                       health[, "ha_idx"]))
pc <- suppressWarnings(st_collection_extract(pc[st_dimension(pc) == 2, ], "POLYGON"))
pc <- pc |> group_by(cell_id, ha_idx, aggregatio, resolution, parent_cel) |> summarise(.groups = "drop")
st_geometry(pc) <- "geometry"
pc$area_m2 <- as.numeric(st_area(pc))
pc <- pc[pc$area_m2 >= 1, ]                                                # drop sub-1 m2 slivers
pc$cut   <- pc$cell_id %in% pc$cell_id[duplicated(pc$cell_id)] | pc$area_m2 < orig_m2[pc$cell_id] - 1
pc$small <- pc$cut & pc$area_m2 < MIN_PIECE_M2[pc$aggregatio]
pc$crosses_ha <- FALSE; pc$kept_whole <- FALSE; pc$beyond_ha <- FALSE
say("  %s pieces from %s cut cells; %s under their size threshold",
    fmt(nrow(pc)), fmt(length(unique(pc$cell_id[pc$cut]))), fmt(sum(pc$small)))

# islands join as kept cells (they can absorb pieces, but are never cut)
isl_rows <- islands_sf |>
  transmute(cell_id = nrow(cells_sf) + isl_id, ha_idx, aggregatio = "settlement_island", resolution = 0,
            parent_cel = 1L, cut = FALSE, small = FALSE, crosses_ha, kept_whole = FALSE, beyond_ha)
isl_rows$area_m2 <- as.numeric(st_area(isl_rows))
pc <- bind_rows(pc, isl_rows)

# 5a. A small piece with no kept neighbour at all: its cell is not cut. The whole
#     cell is kept (crossing the border), in the health area of its largest piece;
#     trimmed to the health areas unless that leaves it under its threshold.
geom  <- unclass(st_geometry(pc))                                          # plain list: fast to update
alive <- rep(TRUE, nrow(pc))
repeat {
  small_i <- which(alive & pc$small); keep_i <- which(alive & !pc$small)
  if (!length(small_i)) break
  edge <- st_buffer(st_sfc(geom[small_i], crs = UTM), 0.5)                 # thin band to measure shared border
  nb   <- st_intersects(edge, st_sfc(geom[keep_i], crs = UTM))
  lonely <- small_i[lengths(nb) == 0]
  if (!length(lonely)) break
  for (cid in unique(pc$cell_id[lonely])) {
    rows <- which(alive & pc$cell_id == cid)
    r1 <- rows[which.max(pc$area_m2[rows])]
    g <- st_union(st_sfc(geom[rows], crs = UTM))
    if (as.numeric(st_area(g)) < MIN_PIECE_M2[[pc$aggregatio[r1]]]) { g <- orig_geom[cid]; pc$beyond_ha[r1] <- TRUE }
    geom[[r1]] <- g[[1]]
    pc$area_m2[r1] <- as.numeric(st_area(g))
    pc$crosses_ha[r1] <- length(unique(pc$ha_idx[rows])) > 1
    pc$small[r1] <- FALSE; pc$cut[r1] <- FALSE; pc$kept_whole[r1] <- TRUE
    alive[setdiff(rows, r1)] <- FALSE
  }
}
say("  %s cells kept whole (a piece had no kept neighbour)", fmt(sum(pc$kept_whole)))

# 5b. Every other small piece joins the kept cell with the longest shared border:
#     same health area first, otherwise any.
gs    <- st_sfc(geom, crs = UTM)
owner <- seq_len(nrow(pc))                                                 # row that will hold each piece
for (n in seq_along(small_i)) {
  s <- small_i[n]
  cand <- keep_i[nb[[n]]]
  same_ha <- cand[pc$ha_idx[cand] == pc$ha_idx[s]]
  if (length(same_ha)) cand <- same_ha
  shared <- vapply(cand, function(k) {
    x <- st_intersection(edge[n], gs[k])
    if (length(x) == 0 || st_is_empty(x)) 0 else as.numeric(st_area(x))
  }, numeric(1))
  owner[s] <- cand[which.max(shared)]
}
absorbed <- owner != seq_len(nrow(pc))
cross_ha <- absorbed & pc$ha_idx != pc$ha_idx[owner]                       # joined a cell in another health area
pc$crosses_ha[unique(owner[cross_ha])] <- TRUE
for (k in unique(owner[absorbed])) geom[[k]] <- st_union(st_sfc(geom[owner == k & alive], crs = UTM))[[1]]
pc$clipped <- pc$cut
pc$clipped[unique(owner[absorbed])] <- TRUE
st_geometry(pc) <- st_sfc(geom, crs = UTM)
if (any(alive & pc$small & !absorbed)) stop("Small pieces left unassigned: ", sum(alive & pc$small & !absorbed))
grid <- st_make_valid(pc[alive & !absorbed, c("ha_idx", "aggregatio", "resolution", "parent_cel", "clipped",
                                              "crosses_ha", "kept_whole", "beyond_ha")])
say("  %s pieces absorbed (%s into a cell of another health area); nothing dropped",
    fmt(sum(absorbed)), fmt(sum(cross_ha)))

# ---- 6. Population, areas and labels ------------------------------------------------------------------
say("6. Measuring under-5 per cell and scaling to BRA")
grid$raster_u5 <- u5_sum(grid)
grid$area_m2   <- as.numeric(st_area(grid))
bbx <- vapply(st_geometry(grid), function(g) as.numeric(st_bbox(g)), numeric(4))
grid$cell_width <- round(bbx[3, ] - bbx[1, ]); grid$cell_heigh <- round(bbx[4, ] - bbx[2, ])

h <- st_drop_geometry(health)
for (v in c("district", "dist_id", "ha_name", "ha_id")) grid[[v]] <- h[[v]][grid$ha_idx]

inner <- suppressWarnings(st_point_on_surface(st_geometry(grid)))
ta_i <- vapply(st_intersects(inner, teams), function(i) if (length(i)) i[1] else NA_integer_, integer(1))
fix <- which(is.na(ta_i) | teams$ha_id[ifelse(is.na(ta_i), 1L, ta_i)] != grid$ha_id)
for (i in fix) {
  cand <- which(teams$ha_id == grid$ha_id[i])
  ta_i[i] <- if (length(cand)) cand[st_nearest_feature(inner[i], teams[cand, ])] else NA_integer_
}
grid$ta_name <- teams$ta_name[ta_i]; grid$ta_id <- teams$ta_id[ta_i]
if (length(fix)) say("  %d cells: interior point not in a team area of their health area; nearest used", length(fix))

grid <- grid |>
  left_join(target, by = "dist_id") |>
  group_by(dist_id) |>
  mutate(est_pop = raster_u5 * district_u5 / sum(raster_u5)) |>
  ungroup() |>
  mutate(id = row_number()) |>                                             # renumbered in 6b
  select(id, aggregatio, resolution, cell_width, cell_heigh, parent_cel, clipped, crosses_ha, kept_whole, beyond_ha, area_m2,
         raster_u5, est_pop, district, dist_id, ha_name, ha_id, ta_name, ta_id)

# ---- 6b. IDs and GTS fields -----------------------------------------------------------------------------
say("6b. Adding tgt_id, tgt_name and GTS fields")
# sort points from the geometry as written (WGS 84), so numbering matches the file
xy <- st_coordinates(suppressWarnings(st_point_on_surface(st_make_valid(st_transform(st_geometry(st_transform(grid, 4326)), UTM)))))
grid <- grid |>
  mutate(.y = -xy[, 2], .x = xy[, 1], .team = as.integer(gsub("\\D", "", ta_name))) |>
  arrange(dist_id, ha_name, .team, ta_id, .y, .x) |>
  group_by(dist_id) |> mutate(tgt_id = sprintf("%s-%04d", dist_id, row_number())) |> ungroup() |>
  group_by(ta_id) |> mutate(tgt_name = sprintf("%s / %s / %s / %02d", district, ha_name, ta_name, row_number())) |> ungroup() |>
  mutate(id = row_number()) |>
  select(id, tgt_id, tgt_name, everything(), -.y, -.x, -.team)
li <- match(grid$dist_id, dist_u5$dist_id) - 1L                            # 0-based rows in the boundary files
lj <- match(grid$ha_id,   health$ha_id)    - 1L
lk <- match(grid$ta_id,   teams$ta_id)     - 1L
if (anyNA(li) || anyNA(lj) || anyNA(lk))
  stop("Unmatched areas for admin_link: district ", sum(is.na(li)), ", health area ", sum(is.na(lj)), ", team area ", sum(is.na(lk)))
grid$admin_link <- sprintf('{"%s": %d, "%s": %d, "%s": %d}',
                           GTS_LAYERS[["dist"]], li, GTS_LAYERS[["ha"]], lj, GTS_LAYERS[["ta"]], lk)
grid$name       <- grid$tgt_name
grid$output_var <- "cells"

# ---- 7. Checks ---------------------------------------------------------------------------------------------
say("7. Checks")
g <- st_drop_geometry(grid)
by_dist <- g |> group_by(district, dist_id) |>
  summarise(cells = n(), raster_u5 = sum(raster_u5), est_pop = sum(est_pop), .groups = "drop") |>
  right_join(target, by = "dist_id") |>
  mutate(factor = district_u5 / raster_u5, diff = est_pop - district_u5)
if (anyNA(by_dist$cells)) stop("District(s) with no cells: ", paste(by_dist$dist_id[is.na(by_dist$cells)], collapse = ", "))
if (any(abs(by_dist$diff) > 1e-6)) stop("District totals do not match BRA.")
say("  district totals = BRA (total %s)", fmt(sum(g$est_pop)))
if (anyDuplicated(g$tgt_id) || anyDuplicated(g$tgt_name)) stop("tgt_id / tgt_name not unique")
say("  tgt_id and tgt_name unique")

inner <- suppressWarnings(st_point_on_surface(st_geometry(grid)))
in_ha <- vapply(st_intersects(inner, health), function(i) if (length(i)) health$ha_id[i[1]] else NA_character_, "")
n_wrong_ha <- sum(is.na(in_ha) | in_ha != grid$ha_id)
say("  cells whose interior point is outside their own health area: %d", n_wrong_ha)

by_ha <- g |> group_by(district, dist_id, ha_name, ha_id) |> summarise(cells = n(), est_pop = sum(est_pop), .groups = "drop")
by_ta <- g |> group_by(district, dist_id, ha_name, ha_id, ta_name, ta_id) |>
  summarise(cells = n(), est_pop = sum(est_pop), .groups = "drop")

# Quality check: cell sizes
full_m2 <- c(base = CELL_M^2, dense = (CELL_M / 2)^2)
qs <- g |> group_by(aggregatio) |>
  summarise(cells = n(), clipped = sum(clipped),
            min_m2 = min(area_m2), p01 = quantile(area_m2, 0.01), p10 = quantile(area_m2, 0.10),
            median = median(area_m2), p90 = quantile(area_m2, 0.90), p99 = quantile(area_m2, 0.99),
            max_m2 = max(area_m2), .groups = "drop") |>
  mutate(across(min_m2:max_m2, round))
smallest <- g |> arrange(area_m2) |> head(15) |>
  transmute(tgt_id, aggregatio, clipped, area_m2 = round(area_m2), est_pop = round(est_pop, 1), district, ha_name)
below <- g |> filter(area_m2 < MIN_PIECE_M2[aggregatio] - 0.5) |> count(aggregatio, name = "cells_below_threshold")
if (nrow(below)) stop("Cells under their size threshold remain: ", paste(below$aggregatio, below$cells_below_threshold, collapse = "; "))

# Every settlement part with ground inside the health areas must have a cell over it
s_parts <- suppressWarnings(st_cast(st_cast(settle[, "sid"], "MULTIPOLYGON"), "POLYGON"))
s_parts <- s_parts[lengths(st_intersects(s_parts, ha_union)) > 0, ]
no_cell <- lengths(st_intersects(s_parts, grid)) == 0
if (any(no_cell)) stop(sum(no_cell), " settlement part(s) with no cell over them; sids: ",
                       paste(head(s_parts$sid[no_cell], 20), collapse = ", "))
say("  no cell under its size threshold; every settlement part (%s) has a cell over it", fmt(nrow(s_parts)))
size_bins <- g |> filter(aggregatio %in% names(full_m2)) |>
  mutate(share_of_full = cut(area_m2 / full_m2[aggregatio], c(0, 0.75, 0.999, 1.001, 1.25, 1.5, 1.75, 2, Inf),
                             right = FALSE)) |>
  count(aggregatio, share_of_full) |> tidyr::pivot_wider(names_from = aggregatio, values_from = n, values_fill = 0)
u5_bins <- g |> mutate(u5 = cut(est_pop, c(0, 1, 5, 10, 30, 75, 150, 300, Inf), right = FALSE, include.lowest = TRUE)) |>
  count(u5, name = "cells")

qc <- c(
  "Quality check: cell sizes",
  sprintf("Thresholds (absorb cut pieces / islands under): base %s m2, dense %s m2, rural_merged %s m2, island %s m2",
          fmt(MIN_PIECE_M2[["base"]]), fmt(MIN_PIECE_M2[["dense"]]), fmt(MIN_PIECE_M2[["rural_merged"]]),
          fmt(MIN_PIECE_M2[["settlement_island"]])),
  "", "Cell area (m2) by type:", capture.output(print(as.data.frame(qs), row.names = FALSE)),
  "", "100 m and 50 m cells: area as a share of a full cell (counts):",
  capture.output(print(as.data.frame(size_bins), row.names = FALSE)),
  "", sprintf("Cells crossing a health-area border: %d (islands %d; cells kept whole %d; cells that absorbed a piece from another health area %d)",
              sum(g$crosses_ha), sum(g$crosses_ha & g$aggregatio == "settlement_island"),
              sum(g$crosses_ha & g$kept_whole), sum(g$crosses_ha & !g$kept_whole & g$aggregatio != "settlement_island")),
  sprintf("Cells kept whole (a piece had no kept neighbour): %d", sum(g$kept_whole)),
  sprintf("Cells keeping ground outside the health areas to stay above their threshold: %d", sum(g$beyond_ha)),
  "Nothing dropped. Cells under their size threshold: none (checked). Settlements with no cell: none (checked).",
  "", "15 smallest cells:", capture.output(print(as.data.frame(smallest), row.names = FALSE)),
  "", "Cells by final under-5:", capture.output(print(as.data.frame(u5_bins), row.names = FALSE)),
  "", sprintf("Cells whose interior point is outside their own health area: %d", n_wrong_ha))
writeLines(qc, file.path(OUT, "quality_check.txt"))

# ---- 8. Write outputs -----------------------------------------------------------------------------------------
say("8. Writing outputs to %s", normalizePath(OUT))
grid4326 <- st_transform(grid, 4326)
gpkg <- file.path(OUT, paste0(NAME, ".gpkg"))
if (file.exists(gpkg)) invisible(file.remove(gpkg))
st_write(grid4326, gpkg, layer = "grid", quiet = TRUE)
st_write(left_join(st_transform(health, 4326) |> select(-ha_idx), select(by_ha, ha_id, cells, est_pop), by = "ha_id"),
         gpkg, layer = "health_areas", quiet = TRUE)
st_write(left_join(st_transform(teams, 4326), select(by_ta, ta_id, cells, est_pop), by = "ta_id"),
         gpkg, layer = "team_areas", quiet = TRUE)

shp_dir <- file.path(OUT, SHP_NAME)                                        # GTS shapefile: folder + zip
unlink(shp_dir, recursive = TRUE); dir.create(shp_dir)
st_write(grid4326, file.path(shp_dir, paste0(SHP_NAME, ".shp")), quiet = TRUE, layer_options = "ENCODING=UTF-8")
zip_path <- normalizePath(file.path(OUT, paste0(SHP_NAME, ".zip")), mustWork = FALSE)
if (file.exists(zip_path)) invisible(file.remove(zip_path))
utils::zip(zip_path, list.files(shp_dir, full.names = TRUE), flags = "-j -q")

write.csv(by_dist, file.path(OUT, "population_by_district.csv"), row.names = FALSE)
write.csv(by_ha,   file.path(OUT, "population_by_health_area.csv"), row.names = FALSE)
write.csv(by_ta,   file.path(OUT, "population_by_team_area.csv"), row.names = FALSE)

# Comparison with the GTS v2 grid
gts <- read_layer(IN[["gts_v2"]]) |> st_transform(UTM)
gi <- vapply(st_intersects(suppressWarnings(st_point_on_surface(st_geometry(gts))), st_transform(dist_u5, UTM)),
             function(i) if (length(i)) i[1] else NA_integer_, integer(1))
gts_dist <- tapply(gts$est_pop, factor(dist_u5$dist_id[gi], levels = target$dist_id), sum, na.rm = TRUE)
cmp_dist <- by_dist |> transmute(district, bra = district_u5, gts_v2 = as.numeric(gts_dist[dist_id]), revised = est_pop) |>
  mutate(gts_v2_vs_bra = sprintf("%+.1f%%", 100 * (gts_v2 / bra - 1)), across(c(bra, gts_v2, revised), round)) |>
  arrange(district)
cmp_type <- full_join(count(st_drop_geometry(gts), aggregatio, name = "gts_v2"), count(g, aggregatio, name = "revised"),
                      by = "aggregatio")
a_gts <- st_union(gts); a_rev <- st_union(grid)
shared_km2 <- as.numeric(st_area(st_intersection(a_gts, a_rev))) / 1e6
writeLines(c(
  "Revised grid compared with GTS v2",
  "", "Cells by type:", capture.output(print(as.data.frame(cmp_type), row.names = FALSE)),
  "", sprintf("Area: GTS v2 %.2f km2, revised %.2f km2, shared %.2f km2", as.numeric(st_area(a_gts)) / 1e6,
              as.numeric(st_area(a_rev)) / 1e6, shared_km2),
  "", "Under-5 per district:", capture.output(print(as.data.frame(cmp_dist), row.names = FALSE))),
  file.path(OUT, "comparison_with_gts_v2.txt"))

# Run log: settings, input checksums, session
writeLines(c(
  sprintf("Run: %s (%.1f min)", format(t_start, "%Y-%m-%d %H:%M:%S"), as.numeric(difftime(Sys.time(), t_start, units = "mins"))),
  "", "Settings:",
  sprintf("  CELL_M %s; SPLIT_U5 %s; MERGE_U5 %s; MERGE_MAX_CELLS %s; MERGE_STOP_U5 %s; ISLAND_MAX_COVER %s",
          CELL_M, SPLIT_U5, MERGE_U5, MERGE_MAX_CELLS, MERGE_STOP_U5, ISLAND_MAX_COVER),
  sprintf("  MIN_PIECE_M2: %s", paste(names(MIN_PIECE_M2), MIN_PIECE_M2, sep = " = ", collapse = "; ")),
  "", "Inputs (md5):", sprintf("  %s  %s", unname(tools::md5sum(IN)), IN),
  "", sprintf("Cells: %s; U5 total %s", fmt(nrow(grid)), fmt(sum(g$est_pop))),
  "", capture.output(sessionInfo())),
  file.path(OUT, "run_log.txt"))

# Read the GTS shapefile back from the zip and check it
say("Reading the shapefile back from the zip and measuring overlap")
back <- st_read(paste0("/vsizip/", zip_path, "/", SHP_NAME, ".shp"), quiet = TRUE) |> st_transform(UTM)
bp <- st_overlaps(back)
overlap_m2 <- sum(vapply(seq_along(bp), function(a) {
  b <- bp[[a]][bp[[a]] > a]
  if (!length(b)) 0 else sum(as.numeric(st_area(st_intersection(st_geometry(back)[a], st_geometry(back)[b]))))
}, numeric(1)))
say("  %s cells; U5 %s; tgt_id unique %s; admin_link filled %s; overlap %s m2",
    fmt(nrow(back)), fmt(sum(back$est_pop)), !anyDuplicated(back$tgt_id), fmt(sum(!is.na(back$admin_link))), fmt(overlap_m2))
say("  e.g. %s | %s", back$tgt_id[1], back$admin_link[1])

say("Done: %s cells in %.1f min. GTS file: %s", fmt(nrow(grid)),
    as.numeric(difftime(Sys.time(), t_start, units = "mins")), zip_path)
cat(qc, sep = "\n")
