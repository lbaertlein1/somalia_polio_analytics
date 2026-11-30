# gts_targeted_areas.R
# Derive the GTS targeted-area grid for Banadir from settlements + the under-5
# population raster, assign each cell to a health area / team area, and scale
# populations so every district sums to its u5_pop (BRA estimate, total 583,455)
# in Banadir_boundaries_U5_2026-11-17.zip -- the package shared with Novel-T.
#
# Rules (reverse-engineered from SOM_2026_BANADIR_Polio_round2_grid_v1, which
# GTS built against the 17 Nov health areas; thresholds in Settings):
#   base              100 m cells on a UTM 38N lattice aligned to round 100 m,
#                     kept when the cell centre lies inside a settlement
#   dense             a base cell with > DENSE_U5 is split into four 50 m cells
#   rural_merged      adjacent base cells with < RURAL_U5 in the same health area
#                     are merged, up to RURAL_MAX cells / RURAL_STOP_U5 per group
#                     (isolated ones stay base)
#   settlement_island each settlement is cut by health-area borders and split into
#                     separate polygons; a polygon holding no cell centre and <1%
#                     covered by other cells becomes one cell (GTS cut by health
#                     areas; that variant matches all 440 GTS islands)
# Allocation: every cell (100 m, 50 m) goes to the health area containing its own
# centre; merged blocks and islands lie within one health area by construction.
# Cells are then clipped at health-area borders; pieces < half their cell are absorbed
# into a neighbouring cell of the same health area (--no-clip keeps whole cells).
# District comes from the health area. Cells may cross team-area borders; each is
# labelled with the team area (of its health area) under its centre.
#
# Population: the Novel-T raster is first rescaled per district to u5_pop
# (step 0, saved as derived/population_v1_under5_u5pop_scaled.tif), and the grid
# thresholds and cell sums use that rescaled raster. est_pop = rescaled raster
# sum per cell; pop_u5 = est_pop with a final small per-district correction
# (scale, near 1) for the U5 that falls outside settlement cells, so cells sum
# exactly to u5_pop.
#
# Usage (from vaccine_buddy/):  Rscript scripts/gts_targeted_areas.R [data_dir] [districts_u5_zip] [--gts-rules | --no-merge]
#   (default)    proposed thresholds: dense > 150, merge < 10 U5, max 6 cells, stop at 30 U5
#   --gts-rules  Novel-T thresholds (300 / 30 / 10 cells); outputs suffixed "_gtsrules"
#   --no-merge   no rural merge, every settled 100 m cell kept; outputs suffixed "_nomerge"
#   --simple     plain 100 m grid: no 50 m split, no merge, no islands; outputs suffixed "_simple"
#   --no-clip    keep whole cells (may cross health-area borders); adds "_noclip" to the suffix
# Outputs in <data_dir>/derived/:
#   banadir_targeted_grid_derived.gpkg   grid cells (layer "grid") + HA / TA / district totals
#   banadir_targeted_grid_derived.zip    same grid as a shapefile, for GTS upload
#   population_by_district.csv / _health_area.csv / _team_area.csv
#   validation.txt                       comparison with the GTS grid
#   population_v1_under5_u5pop_scaled.tif + raster_rescale_factors.csv

suppressPackageStartupMessages({
  library(sf)
  library(terra)
  library(dplyr)
})
sf_use_s2(FALSE)

# ---- Settings ---------------------------------------------------------------
# Defaults keep Mogadishu gridded and merge only sparse outskirts; --gts-rules
# reproduces Novel-T's thresholds, --no-merge turns merging off.
CELL_M        <- 100     # base cell size (m)
DENSE_U5      <- 150     # split a base cell into four 50 m cells when U5 > this (GTS: 300)
RURAL_U5      <- 10      # merge base cells with U5 < this                       (GTS: 30)
RURAL_MAX     <- 6       # max cells per merged group                            (GTS: 10)
RURAL_STOP_U5 <- 30      # stop growing a group once it holds this many U5       (GTS: none)
RURAL_MERGE   <- TRUE
CLIP_TA       <- TRUE    # cut cells at health-area borders (--no-clip to keep whole cells)
MIN_PIECE_FRAC <- 0.5    # clipped pieces smaller than this share of their cell are absorbed into a neighbour
UTM           <- 32638   # WGS 84 / UTM 38N

args <- commandArgs(trailingOnly = TRUE)
MODE <- "proposed"
if ("--gts-rules" %in% args) { MODE <- "gtsrules"; DENSE_U5 <- 300; RURAL_U5 <- 30; RURAL_MAX <- 10; RURAL_STOP_U5 <- Inf }
if ("--no-merge" %in% args)  { MODE <- "nomerge";  RURAL_MERGE <- FALSE }
ISLANDS <- TRUE
if ("--simple" %in% args)    { MODE <- "simple";   DENSE_U5 <- Inf; RURAL_MERGE <- FALSE; ISLANDS <- FALSE }
if ("--no-clip" %in% args) CLIP_TA <- FALSE
args <- args[!startsWith(args, "--")]
SUFFIX <- paste0(c(proposed = "", gtsrules = "_gtsrules", nomerge = "_nomerge", simple = "_simple")[[MODE]],
                 if (CLIP_TA) "" else "_noclip")
NAME   <- paste0("banadir_targeted_grid_derived", SUFFIX)
message(sprintf("Rules (%s): dense > %s U5; merge < %s U5, max %s cells, stop at %s U5%s", MODE, DENSE_U5, RURAL_U5,
                RURAL_MAX, RURAL_STOP_U5, if (RURAL_MERGE) "" else " [merging off]"))
DATA_DIR <- if (length(args) >= 1) args[1] else
  c("data/gts_data", "../data/gts_data")[dir.exists(c("data/gts_data", "../data/gts_data"))][1]
if (is.na(DATA_DIR) || !dir.exists(DATA_DIR)) stop("Data folder not found; pass it as the first argument.")
OUT_DIR <- file.path(DATA_DIR, "derived")
dir.create(OUT_DIR, showWarnings = FALSE)

read_zip <- function(f) st_make_valid(st_zm(st_read(paste0("/vsizip/", file.path(DATA_DIR, f)), quiet = TRUE)))

# District U5 targets: u5_pop (BRA estimate) in the districts layer of the
# boundary package shared with Novel-T on 17 Nov.
TARGET_ZIP <- if (length(args) >= 2) args[2] else file.path(DATA_DIR, "Banadir_boundaries_U5_2026-11-17.zip")
if (!file.exists(TARGET_ZIP)) stop("District population file not found: ", TARGET_ZIP)

read_district_targets <- function(path) {
  t <- st_read(paste0("/vsizip/", path, "/banadir_districts.shp"), quiet = TRUE) |>
    st_drop_geometry() |> transmute(dist_id, district_u5 = as.numeric(u5_pop))
  if (anyDuplicated(t$dist_id) || anyNA(t$district_u5)) stop("Could not read one u5_pop per district from ", path)
  message(sprintf("  District u5_pop: %d districts, U5 total %s", nrow(t), format(sum(t$district_u5), big.mark = ",")))
  t
}

# ---- Inputs -----------------------------------------------------------------
message("Reading inputs")
districts <- read_zip("banadir_districts_2026b.zip") |> st_transform(UTM)
health    <- read_zip("banadir_health_areas_2026-11-20_cleaned.zip") |> st_transform(UTM)
teams     <- read_zip("banadir_team_areas_2026-11-20_cleaned.zip") |> st_transform(UTM)
settle    <- st_read(file.path(DATA_DIR, "2026-11 Banadir - settlements.gpkg"), quiet = TRUE) |>
  st_zm() |> st_make_valid() |> st_transform(UTM)
pop_raw   <- rast(file.path(DATA_DIR, "2026-11 Banadir - population_v1_under5.tif"))
settle$sid <- seq_len(nrow(settle))
target    <- read_district_targets(TARGET_ZIP)
bad <- union(setdiff(target$dist_id, health$dist_id), setdiff(health$dist_id, target$dist_id))
if (length(bad)) stop("District codes differ between the u5_pop districts and health areas: ", paste(bad, collapse = ", "))

# ---- 0. Rescale the Novel-T raster to district u5_pop -----------------------
# Each pixel goes to the district containing its centre and is multiplied by
# u5_pop / (raster sum of that district's pixels), so district totals match
# u5_pop exactly. Pixels outside every district are dropped.
message("Rescaling raster to district u5_pop")
dist_u5 <- st_read(paste0("/vsizip/", TARGET_ZIP, "/banadir_districts.shp"), quiet = TRUE) |>
  st_zm() |> st_make_valid() |> st_transform(4326)
dist_u5$didx <- seq_len(nrow(dist_u5))
dist_r <- rasterize(vect(dist_u5), pop_raw, field = "didx")
zs <- zonal(pop_raw, dist_r, fun = "sum", na.rm = TRUE)
names(zs) <- c("didx", "raster_u5")
rescale <- st_drop_geometry(dist_u5) |> select(didx, dist_id, district, u5_pop) |>
  left_join(zs, by = "didx") |> mutate(raster_factor = u5_pop / raster_u5)
fac_r <- classify(dist_r, as.matrix(rescale[, c("didx", "raster_factor")]), others = NA)
pop <- pop_raw * fac_r
pop[is.na(pop)] <- 0
names(pop) <- "u5_scaled"
SCALED_TIF <- file.path(OUT_DIR, "population_v1_under5_u5pop_scaled.tif")
writeRaster(pop, SCALED_TIF, overwrite = TRUE, gdal = "COMPRESS=LZW")
write.csv(rescale, file.path(OUT_DIR, "raster_rescale_factors.csv"), row.names = FALSE)
message(sprintf("  raster total %s -> %s (dropped outside districts: %s)",
                format(round(global(pop_raw, "sum", na.rm = TRUE)[[1]]), big.mark = ","),
                format(round(global(pop, "sum", na.rm = TRUE)[[1]]), big.mark = ","),
                format(round(global(pop_raw, "sum", na.rm = TRUE)[[1]] - sum(rescale$raster_u5)), big.mark = ",")))

# Exact U5 sum per polygon (raster is lon/lat, so measure in 4326)
u5_sum <- function(polys) {
  terra::extract(pop, vect(st_transform(polys, 4326)), fun = sum, exact = TRUE, na.rm = TRUE)[[2]]
}

# ---- 1. Base lattice: cells whose centre lies in a settlement ----------------
message("Building ", CELL_M, " m lattice")
bb  <- st_bbox(settle)
lat <- rast(xmin = floor(bb[["xmin"]] / CELL_M) * CELL_M, ymin = floor(bb[["ymin"]] / CELL_M) * CELL_M,
            xmax = ceiling(bb[["xmax"]] / CELL_M) * CELL_M, ymax = ceiling(bb[["ymax"]] / CELL_M) * CELL_M,
            res = CELL_M, crs = paste0("EPSG:", UTM))
sid_r <- rasterize(vect(settle), lat, field = "sid", touches = FALSE)   # settlement at cell centre
cell_idx <- which(!is.na(values(sid_r)))
xy <- xyFromCell(lat, cell_idx)
base <- tibble(cell = cell_idx, x = xy[, 1], y = xy[, 2],
               col = colFromCell(lat, cell_idx), row = rowFromCell(lat, cell_idx),
               sid = values(sid_r)[cell_idx])

square <- function(x, y, s) {
  h <- s / 2
  st_polygon(list(rbind(c(x - h, y - h), c(x + h, y - h), c(x + h, y + h), c(x - h, y + h), c(x - h, y - h))))
}
base_sf <- st_sf(base, geometry = st_sfc(Map(square, base$x, base$y, CELL_M), crs = UTM))

# Every cell goes to the health area containing its own centre (the allocation
# unit); district comes from the health area. Cells may cross team-area borders;
# each gets the team area under its centre at the end. Cells whose centre is in no
# health area (excluded ground) are dropped.
units <- health
units$u_idx <- seq_len(nrow(units))
u_at <- function(x, y) {
  pts <- st_as_sf(data.frame(x = x, y = y), coords = c("x", "y"), crs = UTM)
  sapply(st_intersects(pts, units), function(i) if (length(i)) i[1] else NA_integer_)
}
base_sf$u_idx <- u_at(base_sf$x, base_sf$y)
base_sf <- base_sf[!is.na(base_sf$u_idx), ]
message("  ", nrow(base_sf), " cells; measuring U5")
base_sf$est_pop <- u5_sum(base_sf)

# ---- 2. Dense: split crowded cells into four 50 m cells -----------------------
dense_par <- base_sf[base_sf$est_pop > DENSE_U5, ]
off <- CELL_M / 4
dense <- bind_rows(lapply(seq_len(nrow(dense_par)), function(i) {
  p <- dense_par[i, ]
  tibble(x = p$x + c(-off, off, -off, off), y = p$y + c(-off, -off, off, off), parent = p$cell)
}))
if (nrow(dense)) {                                       # each 50 m cell by its own centre
  dense$u_idx <- u_at(dense$x, dense$y)
  dense <- dense[!is.na(dense$u_idx), ]
}
dense_sf <- if (nrow(dense)) st_sf(dense, geometry = st_sfc(Map(square, dense$x, dense$y, CELL_M / 2), crs = UTM)) else NULL
if (!is.null(dense_sf)) {
  dense_sf$est_pop <- u5_sum(dense_sf)
  dense_sf <- dense_sf |> mutate(aggregatio = "dense", resolution = CELL_M / 2, parent_cel = 1L,
                                 cell_width = CELL_M / 2, cell_heigh = CELL_M / 2)
}
base_sf <- base_sf[base_sf$est_pop <= DENSE_U5, ]

# ---- 3. Rural merge: flood-fill low cells within the same health area ----------
message("Merging low-population cells")
low <- base_sf$est_pop < RURAL_U5 & RURAL_MERGE
key <- paste(base_sf$col, base_sf$row)
pos <- setNames(seq_len(nrow(base_sf)), key)
grp <- rep(NA_integer_, nrow(base_sf))
next_id <- 0L
for (i in order(base_sf$row, base_sf$col)) {            # top-left to bottom-right
  if (!low[i] || !is.na(grp[i])) next
  next_id <- next_id + 1L
  members <- i; grp[i] <- next_id; q <- i; gpop <- base_sf$est_pop[i]
  full <- function() length(members) >= RURAL_MAX || gpop >= RURAL_STOP_U5
  while (length(q) && !full()) {
    j <- q[1]; q <- q[-1]
    nb <- paste(base_sf$col[j] + c(1, -1, 0, 0), base_sf$row[j] + c(0, 0, 1, -1))
    for (k in pos[nb[nb %in% names(pos)]]) {
      if (full()) break
      if (low[k] && is.na(grp[k]) && base_sf$u_idx[k] == base_sf$u_idx[i]) {
        grp[k] <- next_id; members <- c(members, k); q <- c(q, k); gpop <- gpop + base_sf$est_pop[k]
      }
    }
  }
}
base_sf$grp <- grp
gsize <- table(grp)
base_sf$grp[!is.na(base_sf$grp) & gsize[as.character(base_sf$grp)] == 1] <- NA   # singletons stay base

rural_sf <- if (!any(!is.na(base_sf$grp))) NULL else base_sf[!is.na(base_sf$grp), ] |>
  group_by(grp) |>
  summarise(u_idx = first(u_idx), est_pop = sum(est_pop), parent_cel = n(), .groups = "drop") |>
  mutate(aggregatio = "rural_merged", resolution = CELL_M)
plain_sf <- base_sf[is.na(base_sf$grp), ] |>
  mutate(aggregatio = "base", resolution = CELL_M, parent_cel = 1L, cell_width = CELL_M, cell_heigh = CELL_M)

# ---- 4. Settlement islands ------------------------------------------------------
# Settlements are cut by health-area borders and split into separate polygons.
# A polygon with no 100 m cell centre inside it, and less than 1% already
# covered by the cells above, becomes one island cell. (GTS cut by health
# areas; the same rule on the 17 Nov health areas reproduces all 440 GTS islands.
# Cutting by health areas keeps every island inside one health area.)
message("Building settlement islands")
pieces <- suppressWarnings(st_intersection(settle[, "sid"], units[, "u_idx"]))
pieces <- suppressWarnings(st_collection_extract(pieces[st_dimension(pieces) == 2, ], "POLYGON"))
pieces <- suppressWarnings(st_cast(st_cast(pieces, "MULTIPOLYGON"), "POLYGON"))
centres_all <- st_as_sf(base, coords = c("x", "y"), crs = UTM)          # every lattice centre in a settlement
pieces <- pieces[lengths(st_intersects(pieces, centres_all)) == 0, ]
if (!ISLANDS) pieces <- pieces[0, ]                                     # --simple: 100 m cells only
cells_so_far <- st_sf(geometry = do.call(c, lapply(list(plain_sf, dense_sf, rural_sf),
                                                     function(x) if (!is.null(x)) st_geometry(x))))
if (nrow(pieces)) {
  hits <- st_intersects(pieces, cells_so_far)
  covered <- vapply(seq_len(nrow(pieces)), function(i) {
    if (!length(hits[[i]])) return(0)
    as.numeric(sum(st_area(st_intersection(st_geometry(pieces[i, ]), st_union(st_geometry(cells_so_far[hits[[i]], ])))))) /
      as.numeric(st_area(pieces[i, ]))
  }, numeric(1))
  pieces <- pieces[covered < 0.01, ]
}
if (nrow(pieces)) {
  pieces$est_pop <- u5_sum(pieces)
  # settlements store geometry as "geom"; rename so bind_rows keeps island shapes
  isl_sf <- st_sf(st_drop_geometry(pieces) |>
                    transmute(u_idx, est_pop, aggregatio = "settlement_island", resolution = 0, parent_cel = 0L),
                  geometry = st_geometry(pieces))
  message("  ", nrow(isl_sf), " island cells")
} else isl_sf <- NULL

# ---- 5. Combine, assign areas, scale to district totals ---------------------
cols <- c("aggregatio", "resolution", "parent_cel", "u_idx", "est_pop")
grid <- bind_rows(lapply(list(plain_sf, dense_sf, rural_sf, isl_sf), function(x) if (!is.null(x)) x[, cols]))
grid <- st_make_valid(grid)

# ---- 5b. Clip at health-area borders, absorb slivers -------------------------------
# Cells crossing a health-area border are cut so every cell lies in exactly one
# health area (whatever rule GTS uses to aggregate). Each piece belongs to the
# health area it falls in. Any piece smaller than MIN_PIECE_FRAC of its original
# cell (a split piece, or a cell trimmed at the edge of the health areas) is
# absorbed, smallest first, into the touching cell of the same health area with
# the longest shared border; if none touches, it stays as its own cell. Ground
# outside every health area is dropped.
if (CLIP_TA) {
  message("Clipping cells at health-area borders")
  grid$cell_id <- seq_len(nrow(grid))
  orig_area <- as.numeric(st_area(grid))
  base_cols <- c("cell_id", "aggregatio", "resolution", "parent_cel", "u_idx")
  # plain clip of every cell against the health areas
  pc <- suppressWarnings(st_intersection(grid[, setdiff(base_cols, "u_idx")], units[, "u_idx"]))
  message(sprintf("  %s: %d cells clipped into %d pieces", format(Sys.time(), "%H:%M:%S"), nrow(grid), nrow(pc)))
  pc <- suppressWarnings(st_collection_extract(pc[st_dimension(pc) == 2, ], "POLYGON"))
  pc <- pc |> group_by(cell_id, u_idx, aggregatio, resolution, parent_cel) |> summarise(.groups = "drop")
  st_geometry(pc) <- "geometry"
  pc <- pc[, base_cols]
  pc$area <- as.numeric(st_area(pc))
  pc <- pc[pc$area >= 1, ]                                    # drop rounding slivers (< 1 m2)
  cut <- pc$cell_id %in% pc$cell_id[duplicated(pc$cell_id)]
  pc$frac <- pc$area / orig_area[pc$cell_id]
  small <- which(pc$frac < MIN_PIECE_FRAC)
  small <- small[order(pc$area[small])]                       # smallest first
  message(sprintf("  %s: %d pieces, %d pieces under %.0f%% of their cell to absorb", format(Sys.time(), "%H:%M:%S"),
                  nrow(pc), length(small), 100 * MIN_PIECE_FRAC))
  # work on a plain list of geometries (assigning into an sfc recomputes its bbox each time)
  gl <- unclass(st_geometry(pc)); keep <- rep(TRUE, nrow(pc))
  owner <- seq_len(nrow(pc))                                  # piece -> piece that now holds it
  find_owner <- function(i) { while (owner[i] != i) i <- owner[i]; i }
  sbuf <- st_buffer(st_geometry(pc)[small], 0.5)
  nb <- st_intersects(sbuf, st_geometry(pc))
  absorbed <- 0L
  for (n in seq_along(small)) {
    s <- small[n]
    cand <- unique(vapply(nb[[n]], find_owner, integer(1)))     # neighbours, or the cells that absorbed them
    cand <- cand[cand != s & keep[cand] & pc$u_idx[cand] == pc$u_idx[s]]
    if (!length(cand)) next
    shared <- vapply(cand, function(c) {
      x <- st_intersection(sbuf[[n]], gl[[c]])
      if (st_is_empty(x)) 0 else as.numeric(st_area(st_sfc(x, crs = UTM)))
    }, numeric(1))
    if (max(shared) <= 0) next
    tgt <- cand[which.max(shared)]
    gl[[tgt]] <- st_union(gl[[tgt]], gl[[s]])
    keep[s] <- FALSE; owner[s] <- tgt; absorbed <- absorbed + 1L
  }
  cut_ids <- unique(c(pc$cell_id[cut], pc$cell_id[pc$frac < 0.999]))
  st_geometry(pc) <- st_sfc(gl, crs = UTM)
  message(sprintf("  %s: absorbing done", format(Sys.time(), "%H:%M:%S")))
  pc <- pc[keep, ]
  pc$clipped <- pc$cell_id %in% cut_ids                         # piece of a cell that was cut, or absorbed a piece
  message(sprintf("  %d cells cut or trimmed at health-area borders; %d small pieces absorbed, %d kept as own cells",
                  length(cut_ids), absorbed, length(small) - absorbed))
  grid <- st_make_valid(pc[, c("aggregatio", "resolution", "parent_cel", "u_idx", "clipped")])
  message("  measuring U5 of clipped cells")
  grid$est_pop <- u5_sum(grid)
}
gb <- t(sapply(st_geometry(grid), st_bbox))
grid$cell_width <- round(gb[, 3] - gb[, 1]); grid$cell_heigh <- round(gb[, 4] - gb[, 2])
grid$est_pop[is.na(grid$est_pop)] <- 0

# Health area set above; district follows from it. Team area = the team area of
# that health area under the cell's centre (a point inside the cell); if the
# centre falls outside the health area's team areas, the nearest one of them.
h_attr <- st_drop_geometry(health)
for (v in c("district", "dist_id", "ha_name", "ha_id")) grid[[v]] <- h_attr[[v]][grid$u_idx]
gc <- suppressWarnings(st_point_on_surface(st_geometry(grid)))
ta_i <- sapply(st_intersects(gc, teams), function(i) if (length(i)) i[1] else NA_integer_)
bad_ta <- which(is.na(ta_i) | teams$ha_id[ifelse(is.na(ta_i), 1L, ta_i)] != grid$ha_id)
for (i in bad_ta) {
  cand <- which(teams$ha_id == grid$ha_id[i])
  ta_i[i] <- if (length(cand)) cand[st_nearest_feature(gc[i], teams[cand, ])] else NA_integer_
}
if (length(bad_ta)) message("  ", length(bad_ta), " cells: centre outside own health area's team areas, nearest team area used")
grid$ta_name <- teams$ta_name[ta_i]; grid$ta_id <- teams$ta_id[ta_i]

grid <- grid |>
  left_join(target, by = "dist_id") |>
  group_by(dist_id) |>
  mutate(scale = district_u5 / sum(est_pop), pop_u5 = est_pop * scale) |>
  ungroup()
grid$id <- seq_len(nrow(grid))
grid <- grid |> select(id, aggregatio, resolution, cell_width, cell_heigh, parent_cel, any_of("clipped"), est_pop, pop_u5,
                       district, dist_id, ha_name, ha_id, ta_name, ta_id, scale)

# ---- 6. Totals --------------------------------------------------------------
g <- st_drop_geometry(grid)
by_dist <- g |> group_by(district, dist_id) |>
  summarise(cells = n(), raster_u5_in_cells = sum(est_pop), pop_u5 = sum(pop_u5), scale = first(scale), .groups = "drop") |>
  left_join(target, by = "dist_id") |> mutate(diff = round(pop_u5 - district_u5, 6))
by_ha <- g |> group_by(district, dist_id, ha_name, ha_id) |>
  summarise(cells = n(), pop_u5 = sum(pop_u5), .groups = "drop")
by_ta <- g |> group_by(district, dist_id, ha_name, ha_id, ta_name, ta_id) |>
  summarise(cells = n(), pop_u5 = sum(pop_u5), .groups = "drop")
missing_dist <- setdiff(target$dist_id, by_dist$dist_id)
if (length(missing_dist)) warning("Districts with no grid cells (population not placed): ", paste(missing_dist, collapse = ", "))

# ---- 7. Write -------------------------------------------------------------------
gpkg <- file.path(OUT_DIR, paste0(NAME, ".gpkg"))
if (file.exists(gpkg)) invisible(file.remove(gpkg))
grid4326 <- st_transform(grid, 4326)
st_write(grid4326, gpkg, layer = "grid", quiet = TRUE)
ha_pop <- left_join(st_transform(health, 4326), select(by_ha, ha_id, cells, pop_u5), by = "ha_id")
st_write(ha_pop, gpkg, layer = "health_areas", quiet = TRUE, append = FALSE)
ta_pop <- left_join(st_transform(teams, 4326), select(by_ta, ta_id, cells, pop_u5), by = "ta_id")
st_write(ta_pop, gpkg, layer = "team_areas", quiet = TRUE, append = FALSE)

shp_dir <- file.path(tempdir(), NAME); dir.create(shp_dir, showWarnings = FALSE)
unlink(list.files(shp_dir, full.names = TRUE))
st_write(grid4326, file.path(shp_dir, paste0(NAME, ".shp")), quiet = TRUE, layer_options = "ENCODING=UTF-8")
zip_path <- normalizePath(file.path(OUT_DIR, paste0(NAME, ".zip")), mustWork = FALSE)
if (file.exists(zip_path)) invisible(file.remove(zip_path))
utils::zip(zip_path, list.files(shp_dir, full.names = TRUE), flags = "-j -q")

write.csv(by_dist, file.path(OUT_DIR, paste0("population_by_district", SUFFIX, ".csv")), row.names = FALSE)
write.csv(by_ha,   file.path(OUT_DIR, paste0("population_by_health_area", SUFFIX, ".csv")), row.names = FALSE)
write.csv(by_ta,   file.path(OUT_DIR, paste0("population_by_team_area", SUFFIX, ".csv")), row.names = FALSE)

# ---- 8. Validation against the GTS grid -------------------------------------
ref_file <- file.path(DATA_DIR, "SOM_2026_BANADIR_Polio_round2_grid_v1.zip")
val <- c(sprintf("Derived %s cells; district U5 total %s (u5_pop %s)", nrow(grid),
                 format(round(sum(g$pop_u5)), big.mark = ","), format(sum(target$district_u5), big.mark = ",")))
if (file.exists(ref_file)) {
  ref <- read_zip(basename(ref_file)) |> st_transform(UTM)
  cmp <- full_join(count(st_drop_geometry(ref), aggregatio, name = "gts"), count(g, aggregatio, name = "derived"), by = "aggregatio")
  a_ref <- st_union(ref); a_der <- st_union(grid)
  inter <- as.numeric(st_area(st_intersection(a_ref, a_der)))
  val <- c(val, "", "Cells by type (GTS grid vs derived):", capture.output(print(as.data.frame(cmp), row.names = FALSE)), "",
           sprintf("Area: GTS %.2f km2, derived %.2f km2, shared %.2f km2 (%.1f%% of GTS)",
                   as.numeric(st_area(a_ref)) / 1e6, as.numeric(st_area(a_der)) / 1e6, inter / 1e6,
                   100 * inter / as.numeric(st_area(a_ref))),
           sprintf("U5 inside cells: GTS (Novel-T raster) %s, derived (rescaled raster) %s",
                   format(round(sum(ref$est_pop, na.rm = TRUE)), big.mark = ","), format(round(sum(g$est_pop)), big.mark = ",")))
}
val <- c(val, "", "By district:", capture.output(print(as.data.frame(by_dist), row.names = FALSE)))
writeLines(val, file.path(OUT_DIR, paste0("validation", SUFFIX, ".txt")))
cat(val, sep = "\n")
message("Outputs in ", normalizePath(OUT_DIR))
