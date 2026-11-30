# revised_grid_from_gts_v9.R
# =============================================================================
# Revised targeted-area grid for Banadir (SIA 2026 Round 1), built from the
# GTS grid v9 (SOM_2026_BANADIR_Polio_round2_grid_v9, 25 Nov 2026): GTS's own
# cells, cleaned the same way as the 11-24 revised grid
# (scripts/revised_grid_from_gts_v2.R, steps 5-8), and scaled to the BRA
# district under-5 totals exactly.
#
# ---- Method -------------------------------------------------------------------
#  0. Population   The 11-24 raster: Novel-T v2 under-5, rescaled per district
#                  to BRA u5_pop (derived_v2/population_v2_under5_bra_scaled.tif,
#                  written by revised_grid_from_gts_v2.R).
#  1. Rejoin       GTS cut its cells at older health-area lines. Its cells sit on
#                  the same round-100 m UTM 38N lattice as ours, so pieces of the
#                  same type covering the same lattice square (100 m for base and
#                  merged blocks, 50 m for dense cells) are joined back into one
#                  cell; merged blocks are joined through any square they share.
#                  Touching settlement islands are joined into one island.
#                  GTS's cells are otherwise kept as drawn (its dense split,
#                  merges and islands).
#  2. Islands      As in the 11-24 grid: never cut at health-area borders; an
#                  island goes to the health area holding most of it; ground
#                  outside every health area is trimmed off unless that leaves it
#                  under MIN_PIECE_M2["settlement_island"].
#  3. Clip/absorb  Every other cell is cut at the 11-20 health-area borders (and
#                  trimmed where the health areas end). A piece is small when it
#                  is under the threshold for its type (base 7,500 m2, dense
#                  1,875 m2, merged block 10,000 m2) -- this also applies to
#                  pieces GTS left that were never part of a full cell.
#                  3a. A small piece with no kept neighbour: its cell is kept
#                      whole (crossing the border) in the health area of its
#                      largest piece.
#                  3b. Every other small piece joins the kept cell sharing the
#                      longest border with it, same health area first.
#  4. Population   Each final cell's raster_u5 = exact sum of the 11-24 raster
#                  under it. est_pop = raster_u5 x one factor per district so the
#                  district's cells sum exactly to BRA u5_pop. The grid has holes
#                  (raster under-5s on ground with no cell: settlements GTS left
#                  out, which stay out), so the factor is above 1; it is reported
#                  per district in holes_by_district.csv.
#                  District from the health area; team area = the team area of
#                  that health area under a point inside the cell (nearest team
#                  area of the health area if none).
#  5. IDs, GTS     As in the 11-24 grid: sorted by district, health area, team,
#     fields       then north to south and west to east; tgt_id, tgt_name,
#                  admin_link (same GTS layer names), name, output_var.
#  6. Checks       District totals = BRA; IDs unique; no cell under its threshold
#                  (except GTS cells that were already that small and had no
#                  neighbour, and islands GTS drew that small -- reported);
#                  settlement parts with no cell are reported, not filled.
#  7. Write        GeoPackage, GTS shapefile (+ zip), tables, comparison with GTS
#                  v9 and the 11-24 grid; the shapefile is read back and checked.
#
# ---- Usage ----------------------------------------------------------------------
#   From vaccine_buddy/:  Rscript scripts/revised_grid_from_gts_v9.R
#
# ---- Outputs (data/gts_data/derived_v9/) -------------------------------------------
#   <SHP_NAME>.zip, <SHP_NAME>/<SHP_NAME>.shp   final grid, shapefile for GTS upload
#   banadir_targeted_grid_revised_v9.gpkg   layers: grid, health_areas, team_areas
#   population_by_district.csv / _health_area.csv / _team_area.csv
#   holes_by_district.csv                   raster under-5 outside the cells, factor
#   comparison.txt, quality_check.txt, run_log.txt
#
# Grid fields: as revised_grid_from_gts_v2.R, plus gts_ids (GTS v9 ids joined
# into the cell, before clipping/absorbing).
# =============================================================================

suppressPackageStartupMessages({
  library(sf)
  library(terra)
  library(dplyr)
})
sf_use_s2(FALSE)

# ---- Settings -----------------------------------------------------------------------
MIN_PIECE_M2     <- c(base = 7500,      # 75% of a 100 m cell
                      dense = 1875,     # 75% of a 50 m cell
                      rural_merged = 10000,
                      settlement_island = 4000)
LATTICE_M        <- c(base = 100, rural_merged = 100, dense = 50)
UTM              <- 32638               # WGS 84 / UTM zone 38N
GTS_LAYERS       <- c(dist = "Banadir Districts Nov 2026",      # layer names in GTS, used in admin_link
                      ha   = "Banadir Health Areas Nov 2026",
                      ta   = "Banadir Team Areas Nov 2026")

# ---- Paths ----------------------------------------------------------------------------
root <- c(".", "..")[file.exists(file.path(c(".", ".."), "data/gts_data"))][1]
if (is.na(root)) stop("Run from vaccine_buddy/ (or vaccine_buddy/scripts/).")
D <- file.path(root, "data/gts_data")
GTS_SHP <- "SOM_2026_BANADIR_Polio_round2_grid_v9.shp"
IN <- c(
  gts          = file.path(D, "gts_v9/SOM_2026_BANADIR_Polio_round2_grid_v9.zip"),
  raster       = file.path(D, "derived_v2/population_v2_under5_bra_scaled.tif"),     # the 11-24 raster
  settlements  = file.path(D, "2026-11 Banadir - settlements.gpkg"),                # report only
  districts_u5 = file.path(D, "Banadir_boundaries_U5_2026-11-17.zip"),
  health       = file.path(D, "banadir_health_areas_2026-11-20_cleaned.zip"),
  teams        = file.path(D, "banadir_team_areas_2026-11-20_cleaned.zip"),
  grid_1124    = file.path(D, "derived_v2/banadir_targeted_grid_revised_v2.gpkg")   # comparison only
)
missing <- IN[!file.exists(IN)]
if (length(missing)) stop("Missing input(s):\n  ", paste(missing, collapse = "\n  "))
OUT  <- file.path(D, "derived_v9")
NAME <- "banadir_targeted_grid_revised_v9"
SHP_NAME <- "banadir_targeted_grid_revised_v9_final_2026-11-25"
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
u5_sum <- function(polys) {
  v <- vect(st_transform(st_geometry(polys), st_crs(crs(pop))))
  x <- terra::extract(pop, v, fun = sum, exact = TRUE, na.rm = TRUE)[[2]]
  x[is.na(x)] <- 0
  x
}
# connected components from an edge list (union-find)
components <- function(n, a, b) {
  p <- seq_len(n)
  f <- function(i) { while (p[i] != i) { p[i] <<- p[p[i]]; i <- p[i] }; i }
  for (k in seq_along(a)) { ra <- f(a[k]); rb <- f(b[k]); if (ra != rb) p[ra] <- rb }
  match(vapply(seq_len(n), f, 1L), unique(vapply(seq_len(n), f, 1L)))
}
polys_only <- function(x) suppressWarnings(st_collection_extract(x[st_dimension(x) == 2, ], "POLYGON"))

# ---- Inputs --------------------------------------------------------------------------------
say("Reading inputs")
dist_u5 <- read_layer(IN[["districts_u5"]], "banadir_districts.shp")
target  <- st_drop_geometry(dist_u5) |> transmute(dist_id, district_u5 = as.numeric(u5_pop))
if (anyDuplicated(target$dist_id) || anyNA(target$district_u5)) stop("Could not read one u5_pop per district.")
health  <- read_layer(IN[["health"]]) |> st_transform(UTM)
teams   <- read_layer(IN[["teams"]])  |> st_transform(UTM)
health$ha_idx <- seq_len(nrow(health))
ha_union <- st_union(st_geometry(health))
pop <- rast(IN[["raster"]])
gts <- read_layer(IN[["gts"]], GTS_SHP) |> st_transform(UTM)
st_geometry(gts) <- "geometry"
gts$gid <- seq_len(nrow(gts))
gts <- gts[!st_is_empty(gts), ]
say("  GTS v9: %s cells (%s); BRA U5 %s; %d health areas, %d team areas",
    fmt(nrow(gts)), paste(names(table(gts$aggregatio)), table(gts$aggregatio), collapse = ", "),
    fmt(sum(target$district_u5)), nrow(health), nrow(teams))

# ---- 1. Rejoin pieces GTS cut ---------------------------------------------------------------------
say("1. Rejoining GTS pieces that share a lattice square")
rejoin_type <- function(type) {
  x <- gts[gts$aggregatio == type, c("gid", "id", "parent_cel")]
  s <- LATTICE_M[[type]]
  bb <- vapply(st_geometry(x), function(g) as.numeric(st_bbox(g)), numeric(4))
  cand <- do.call(rbind, lapply(seq_len(nrow(x)), function(i) {
    xs <- seq(floor(bb[1, i] / s) * s, max(floor(bb[1, i] / s) * s, ceiling(bb[3, i] / s) * s - s), by = s)
    ys <- seq(floor(bb[2, i] / s) * s, max(floor(bb[2, i] / s) * s, ceiling(bb[4, i] / s) * s - s), by = s)
    expand.grid(i = i, x0 = xs, y0 = ys)
  }))
  cand$key <- paste(cand$x0, cand$y0)
  sq_keys <- cand[!duplicated(cand$key), ]
  sq <- st_sf(key = sq_keys$key, geometry = st_sfc(Map(square, sq_keys$x0 + s / 2, sq_keys$y0 + s / 2, s), crs = UTM))
  ii <- suppressWarnings(st_intersection(st_sf(i = seq_len(nrow(x)), geometry = st_geometry(x)), sq))
  ii$a <- as.numeric(st_area(ii))
  fa <- as.numeric(st_area(x))
  ii <- st_drop_geometry(ii)
  ii <- ii[ii$a > pmin(5, 0.5 * fa[ii$i]), ]                               # ignore edge slivers
  ii <- ii[order(ii$key), ]
  same <- ii$key[-1] == ii$key[-nrow(ii)]
  comp <- components(nrow(x), ii$i[-nrow(ii)][same], ii$i[-1][same])
  n_sq <- tapply(ii$key, comp[ii$i], function(k) length(unique(k)))
  out <- st_sf(comp = comp, gts_id = x$id, geometry = st_geometry(x)) |>
    group_by(comp) |>
    summarise(gts_ids = paste(sort(gts_id), collapse = " "), n_pieces = n(), .groups = "drop")
  out$aggregatio <- type
  out$resolution <- if (type == "dense") 50 else 100
  out$parent_cel <- if (type == "rural_merged") as.integer(n_sq[as.character(out$comp)]) else 1L
  say("  %s: %s GTS cells -> %s cells (%s rejoined from 2+ pieces)",
      type, fmt(nrow(x)), fmt(nrow(out)), fmt(sum(out$n_pieces > 1)))
  out
}
cells_sf <- bind_rows(lapply(c("base", "dense", "rural_merged"), rejoin_type)) |>
  select(aggregatio, resolution, parent_cel, gts_ids)
cells_sf <- st_make_valid(cells_sf)

isl <- gts[gts$aggregatio == "settlement_island", c("id")]
tch <- st_intersects(st_buffer(st_geometry(isl), 0.5))
ea <- rep(seq_along(tch), lengths(tch)); eb <- unlist(tch)
icomp <- components(nrow(isl), ea, eb)
isl <- st_sf(comp = icomp, gts_id = isl$id, geometry = st_geometry(isl)) |>
  group_by(comp) |> summarise(gts_ids = paste(sort(gts_id), collapse = " "), n_pieces = n(), .groups = "drop")
say("  settlement_island: %s GTS islands -> %s islands", fmt(sum(gts$aggregatio == "settlement_island")), fmt(nrow(isl)))

# ---- 2. Islands ----------------------------------------------------------------------------------
say("2. Islands: majority health area, trim outside the health areas")
isl$isl_id <- seq_len(nrow(isl))
ins <- polys_only(suppressWarnings(st_intersection(isl[, "isl_id"], st_sf(geometry = ha_union)))) |>
  group_by(isl_id) |> summarise(.groups = "drop")
in_m2 <- as.numeric(st_area(ins))[match(isl$isl_id, ins$isl_id)]
in_m2[is.na(in_m2)] <- 0
dropped_isl <- sum(in_m2 <= 1)
isl <- isl[in_m2 > 1, ]; in_m2 <- in_m2[in_m2 > 1]
full_outline <- in_m2 < MIN_PIECE_M2[["settlement_island"]]
gl_isl <- unclass(st_geometry(ins))[match(isl$isl_id, ins$isl_id)]
gl_isl[full_outline] <- unclass(st_geometry(isl))[full_outline]
islands_sf <- st_sf(isl_id = isl$isl_id, gts_ids = isl$gts_ids, beyond_ha = full_outline, geometry = st_sfc(gl_isl, crs = UTM))
ov <- suppressWarnings(st_intersection(islands_sf[, "isl_id"], health[, "ha_idx"]))
ov$a <- as.numeric(st_area(ov))
ov <- st_drop_geometry(ov) |> filter(a > 1) |> group_by(isl_id) |>
  summarise(ha_idx = ha_idx[which.max(a)], n_ha = n(), .groups = "drop")
islands_sf$ha_idx     <- ov$ha_idx[match(islands_sf$isl_id, ov$isl_id)]
islands_sf$crosses_ha <- ov$n_ha[match(islands_sf$isl_id, ov$isl_id)] > 1
islands_sf <- islands_sf[!is.na(islands_sf$ha_idx), ]
islands_sf$isl_id <- seq_len(nrow(islands_sf))
say("  %s islands (%s cross a border; %s keep ground outside the health areas; %s outside every health area dropped)",
    fmt(nrow(islands_sf)), fmt(sum(islands_sf$crosses_ha)), fmt(sum(islands_sf$beyond_ha)), fmt(dropped_isl))

# ---- 3. Clip at health-area borders, absorb small pieces ---------------------------------------------
say("3. Clipping %s cells at the 11-20 health-area borders (islands are not clipped)", fmt(nrow(cells_sf)))
cells_sf$cell_id <- seq_len(nrow(cells_sf))
orig_geom <- st_geometry(cells_sf)
orig_m2   <- as.numeric(st_area(orig_geom))
pc <- suppressWarnings(st_intersection(cells_sf[, c("cell_id", "aggregatio", "resolution", "parent_cel", "gts_ids")],
                                       health[, "ha_idx"]))
pc <- polys_only(pc)
pc <- pc |> group_by(cell_id, ha_idx, aggregatio, resolution, parent_cel, gts_ids) |> summarise(.groups = "drop")
st_geometry(pc) <- "geometry"
pc$area_m2 <- as.numeric(st_area(pc))
pc <- pc[pc$area_m2 >= 1, ]
pc$cut   <- pc$cell_id %in% pc$cell_id[duplicated(pc$cell_id)] | pc$area_m2 < orig_m2[pc$cell_id] - 1
pc$small <- pc$area_m2 < MIN_PIECE_M2[pc$aggregatio]                       # cut or not (GTS left small pieces)
pc$crosses_ha <- FALSE; pc$kept_whole <- FALSE; pc$beyond_ha <- FALSE
say("  %s pieces from %s cut cells; %s under their size threshold",
    fmt(nrow(pc)), fmt(length(unique(pc$cell_id[pc$cut]))), fmt(sum(pc$small)))

isl_rows <- islands_sf |>
  transmute(cell_id = nrow(cells_sf) + isl_id, ha_idx, aggregatio = "settlement_island", resolution = 0,
            parent_cel = 1L, gts_ids, cut = FALSE, small = FALSE, crosses_ha, kept_whole = FALSE, beyond_ha)
isl_rows$area_m2 <- as.numeric(st_area(isl_rows))
pc <- bind_rows(pc, isl_rows)

# 3a. small piece with no kept neighbour: keep its whole cell
geom  <- unclass(st_geometry(pc))
alive <- rep(TRUE, nrow(pc))
repeat {
  small_i <- which(alive & pc$small); keep_i <- which(alive & !pc$small)
  if (!length(small_i)) break
  edge <- st_buffer(st_sfc(geom[small_i], crs = UTM), 0.5)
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

# 3b. every other small piece joins the kept cell with the longest shared border
gs    <- st_sfc(geom, crs = UTM)
owner <- seq_len(nrow(pc))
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
cross_ha <- absorbed & pc$ha_idx != pc$ha_idx[owner]
pc$crosses_ha[unique(owner[cross_ha])] <- TRUE
for (k in unique(owner[absorbed])) {
  geom[[k]] <- st_union(st_sfc(geom[owner == k & alive], crs = UTM))[[1]]
  pc$gts_ids[k] <- paste(unique(unlist(strsplit(pc$gts_ids[owner == k & alive], " "))), collapse = " ")
}
pc$clipped <- pc$cut
pc$clipped[unique(owner[absorbed])] <- TRUE
st_geometry(pc) <- st_sfc(geom, crs = UTM)
if (any(alive & pc$small & !absorbed)) stop("Small pieces left unassigned: ", sum(alive & pc$small & !absorbed))
grid <- st_make_valid(pc[alive & !absorbed, c("ha_idx", "aggregatio", "resolution", "parent_cel", "clipped",
                                              "crosses_ha", "kept_whole", "beyond_ha", "gts_ids")])
say("  %s pieces absorbed (%s into a cell of another health area)", fmt(sum(absorbed)), fmt(sum(cross_ha)))

# ---- 4. Population, areas and labels ------------------------------------------------------------------
say("4. Measuring under-5 per cell and scaling to BRA")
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

# One factor per district over its cells: cells sum to BRA although raster under-5s
# sit in holes (ground with no cell).
grid <- grid |>
  left_join(target, by = "dist_id") |>
  group_by(dist_id) |>
  mutate(est_pop = raster_u5 * district_u5 / sum(raster_u5)) |>
  ungroup() |>
  mutate(id = row_number()) |>
  select(id, aggregatio, resolution, cell_width, cell_heigh, parent_cel, clipped, crosses_ha, kept_whole, beyond_ha, area_m2,
         raster_u5, est_pop, district, dist_id, ha_name, ha_id, ta_name, ta_id, gts_ids)

# Holes: raster under-5 (already = BRA per district) not under any cell
d_r <- rasterize(vect(st_transform(dist_u5 |> mutate(didx = row_number()), crs(pop))), pop, field = "didx")
cover <- rasterize(vect(st_transform(st_union(grid), crs(pop))), pop, cover = TRUE)   # share of each pixel under cells
cover[is.na(cover)] <- 0
in_cells <- zonal(pop * cover, d_r, fun = "sum", na.rm = TRUE); names(in_cells) <- c("didx", "u5_under_cells_approx")
holes <- st_drop_geometry(dist_u5) |> mutate(didx = row_number()) |> select(didx, district, dist_id, bra = u5_pop) |>
  left_join(in_cells, by = "didx") |>
  left_join(st_drop_geometry(grid) |> group_by(dist_id) |> summarise(cells = n(), raster_u5_cells = sum(raster_u5)), by = "dist_id") |>
  mutate(u5_in_holes = bra - raster_u5_cells, hole_share = sprintf("%.1f%%", 100 * u5_in_holes / bra),
         factor = round(bra / raster_u5_cells, 4), across(c(u5_under_cells_approx, raster_u5_cells, u5_in_holes), round)) |>
  select(-didx) |> arrange(district)
write.csv(holes, file.path(OUT, "holes_by_district.csv"), row.names = FALSE)
say("  raster under-5 in holes: %s of %s (%.1f%%); district factors %.3f to %.3f",
    fmt(sum(holes$u5_in_holes)), fmt(sum(holes$bra)), 100 * sum(holes$u5_in_holes) / sum(holes$bra),
    min(holes$factor), max(holes$factor))

# ---- 5. IDs and GTS fields -----------------------------------------------------------------------------
say("5. Adding tgt_id, tgt_name and GTS fields")
xy <- st_coordinates(suppressWarnings(st_point_on_surface(st_make_valid(st_transform(st_geometry(st_transform(grid, 4326)), UTM)))))
grid <- grid |>
  mutate(.y = -xy[, 2], .x = xy[, 1], .team = as.integer(gsub("\\D", "", ta_name))) |>
  arrange(dist_id, ha_name, .team, ta_id, .y, .x) |>
  group_by(dist_id) |> mutate(tgt_id = sprintf("%s-%04d", dist_id, row_number())) |> ungroup() |>
  group_by(ta_id) |> mutate(tgt_name = sprintf("%s / %s / %s / %02d", district, ha_name, ta_name, row_number())) |> ungroup() |>
  mutate(id = row_number()) |>
  select(id, tgt_id, tgt_name, everything(), -.y, -.x, -.team)
li <- match(grid$dist_id, dist_u5$dist_id) - 1L
lj <- match(grid$ha_id,   health$ha_id)    - 1L
lk <- match(grid$ta_id,   teams$ta_id)     - 1L
if (anyNA(li) || anyNA(lj) || anyNA(lk))
  stop("Unmatched areas for admin_link: district ", sum(is.na(li)), ", health area ", sum(is.na(lj)), ", team area ", sum(is.na(lk)))
grid$admin_link <- sprintf('{"%s": %d, "%s": %d, "%s": %d}',
                           GTS_LAYERS[["dist"]], li, GTS_LAYERS[["ha"]], lj, GTS_LAYERS[["ta"]], lk)
grid$name       <- grid$tgt_name
grid$output_var <- "cells"

# ---- 6. Checks ---------------------------------------------------------------------------------------------
say("6. Checks")
g <- st_drop_geometry(grid)
by_dist <- g |> group_by(district, dist_id) |>
  summarise(cells = n(), raster_u5 = sum(raster_u5), est_pop = sum(est_pop), .groups = "drop") |>
  right_join(target, by = "dist_id") |>
  mutate(factor = district_u5 / raster_u5, diff = est_pop - district_u5)
if (anyNA(by_dist$cells)) stop("District(s) with no cells: ", paste(by_dist$dist_id[is.na(by_dist$cells)], collapse = ", "))
if (any(abs(by_dist$diff) > 1e-6)) stop("District totals do not match BRA.")
say("  district totals = BRA (total %s)", fmt(sum(g$est_pop)))
if (anyDuplicated(g$tgt_id) || anyDuplicated(g$tgt_name)) stop("tgt_id / tgt_name not unique")

inner <- suppressWarnings(st_point_on_surface(st_geometry(grid)))
in_ha <- vapply(st_intersects(inner, health), function(i) if (length(i)) health$ha_id[i[1]] else NA_character_, "")
n_wrong_ha <- sum(is.na(in_ha) | in_ha != grid$ha_id)
say("  cells whose interior point is outside their own health area: %d", n_wrong_ha)

by_ha <- g |> group_by(district, dist_id, ha_name, ha_id) |> summarise(cells = n(), est_pop = sum(est_pop), .groups = "drop")
by_ta <- g |> group_by(district, dist_id, ha_name, ha_id, ta_name, ta_id) |>
  summarise(cells = n(), est_pop = sum(est_pop), .groups = "drop")

below_all <- g |> filter(area_m2 < MIN_PIECE_M2[aggregatio] - 0.5)
below_bad <- below_all |> filter(aggregatio != "settlement_island", !kept_whole)
if (nrow(below_bad)) stop("Cells under their size threshold remain: ", nrow(below_bad))
say("  under threshold: %d (GTS drew them that small: %d kept whole with no neighbour, %d islands)",
    nrow(below_all), sum(below_all$kept_whole), sum(below_all$aggregatio == "settlement_island"))

settle <- read_layer(IN[["settlements"]]) |> st_transform(UTM)
s_parts <- suppressWarnings(st_cast(st_cast(st_geometry(settle), "MULTIPOLYGON"), "POLYGON"))
s_parts <- s_parts[lengths(st_intersects(s_parts, ha_union)) > 0]
no_cell <- lengths(st_intersects(s_parts, grid)) == 0
no_cell_m2 <- sum(as.numeric(st_area(s_parts[no_cell])))
say("  settlement parts with no cell (left out, as GTS did): %s of %s (%.2f km2)",
    fmt(sum(no_cell)), fmt(length(s_parts)), no_cell_m2 / 1e6)

full_m2 <- c(base = 100^2, dense = 50^2)
qs <- g |> group_by(aggregatio) |>
  summarise(cells = n(), clipped = sum(clipped),
            min_m2 = min(area_m2), p01 = quantile(area_m2, 0.01), p10 = quantile(area_m2, 0.10),
            median = median(area_m2), p90 = quantile(area_m2, 0.90), p99 = quantile(area_m2, 0.99),
            max_m2 = max(area_m2), .groups = "drop") |>
  mutate(across(min_m2:max_m2, round))
smallest <- g |> arrange(area_m2) |> head(15) |>
  transmute(tgt_id, aggregatio, clipped, kept_whole, area_m2 = round(area_m2), est_pop = round(est_pop, 1), district, ha_name)
size_bins <- g |> filter(aggregatio %in% names(full_m2)) |>
  mutate(share_of_full = cut(area_m2 / full_m2[aggregatio], c(0, 0.75, 0.999, 1.001, 1.25, 1.5, 1.75, 2, Inf),
                             right = FALSE)) |>
  count(aggregatio, share_of_full) |> tidyr::pivot_wider(names_from = aggregatio, values_from = n, values_fill = 0)
u5_bins <- g |> mutate(u5 = cut(est_pop, c(0, 1, 5, 10, 30, 75, 150, 300, Inf), right = FALSE, include.lowest = TRUE)) |>
  count(u5, name = "cells")

qc <- c(
  "Quality check: revised grid from GTS v9",
  sprintf("Thresholds: base %s m2, dense %s m2, rural_merged %s m2, island %s m2",
          fmt(MIN_PIECE_M2[["base"]]), fmt(MIN_PIECE_M2[["dense"]]), fmt(MIN_PIECE_M2[["rural_merged"]]),
          fmt(MIN_PIECE_M2[["settlement_island"]])),
  "", "Cell area (m2) by type:", capture.output(print(as.data.frame(qs), row.names = FALSE)),
  "", "100 m and 50 m cells: area as a share of a full cell (counts):",
  capture.output(print(as.data.frame(size_bins), row.names = FALSE)),
  "", sprintf("Cells crossing a health-area border: %d (islands %d; kept whole %d; absorbed a piece from another health area %d)",
              sum(g$crosses_ha), sum(g$crosses_ha & g$aggregatio == "settlement_island"),
              sum(g$crosses_ha & g$kept_whole), sum(g$crosses_ha & !g$kept_whole & g$aggregatio != "settlement_island")),
  sprintf("Cells kept whole (a piece had no kept neighbour): %d", sum(g$kept_whole)),
  sprintf("Cells keeping ground outside the health areas to stay above their threshold: %d", sum(g$beyond_ha)),
  sprintf("Cells under their threshold (as GTS drew them; no neighbour to join): %d", nrow(below_all)),
  sprintf("Settlement parts with no cell (left out): %d of %d, %.2f km2", sum(no_cell), length(s_parts), no_cell_m2 / 1e6),
  "", "Raster under-5 in holes and district factors:", capture.output(print(as.data.frame(holes), row.names = FALSE)),
  "", "15 smallest cells:", capture.output(print(as.data.frame(smallest), row.names = FALSE)),
  "", "Cells by final under-5:", capture.output(print(as.data.frame(u5_bins), row.names = FALSE)),
  "", sprintf("Cells whose interior point is outside their own health area: %d", n_wrong_ha))
writeLines(qc, file.path(OUT, "quality_check.txt"))

# ---- 7. Write outputs -----------------------------------------------------------------------------------------
say("7. Writing outputs to %s", normalizePath(OUT))
grid4326 <- st_transform(grid, 4326)
gpkg <- file.path(OUT, paste0(NAME, ".gpkg"))
if (file.exists(gpkg)) invisible(file.remove(gpkg))
st_write(grid4326, gpkg, layer = "grid", quiet = TRUE)
st_write(left_join(st_transform(health, 4326) |> select(-ha_idx), select(by_ha, ha_id, cells, est_pop), by = "ha_id"),
         gpkg, layer = "health_areas", quiet = TRUE)
st_write(left_join(st_transform(teams, 4326), select(by_ta, ta_id, cells, est_pop), by = "ta_id"),
         gpkg, layer = "team_areas", quiet = TRUE)

shp_dir <- file.path(OUT, SHP_NAME)
unlink(shp_dir, recursive = TRUE); dir.create(shp_dir)
st_write(select(grid4326, -gts_ids), file.path(shp_dir, paste0(SHP_NAME, ".shp")), quiet = TRUE, layer_options = "ENCODING=UTF-8")
zip_path <- normalizePath(file.path(OUT, paste0(SHP_NAME, ".zip")), mustWork = FALSE)
if (file.exists(zip_path)) invisible(file.remove(zip_path))
utils::zip(zip_path, list.files(shp_dir, full.names = TRUE), flags = "-j -q")

write.csv(by_dist, file.path(OUT, "population_by_district.csv"), row.names = FALSE)
write.csv(by_ha,   file.path(OUT, "population_by_health_area.csv"), row.names = FALSE)
write.csv(by_ta,   file.path(OUT, "population_by_team_area.csv"), row.names = FALSE)

# Comparison with GTS v9 and the 11-24 grid
d_utm <- st_transform(dist_u5, UTM)
dist_of <- function(x) dist_u5$dist_id[vapply(st_intersects(suppressWarnings(st_point_on_surface(st_geometry(x))), d_utm),
                                              function(i) if (length(i)) i[1] else NA_integer_, integer(1))]
g1124 <- read_layer(IN[["grid_1124"]], "grid") |> st_transform(UTM)
gts_d <- tapply(gts$est_pop, factor(dist_of(gts), levels = target$dist_id), sum, na.rm = TRUE)
cmp_dist <- by_dist |> transmute(district, dist_id, bra = district_u5, gts_v9 = as.numeric(gts_d[dist_id]), revised_v9 = est_pop) |>
  left_join(st_drop_geometry(g1124) |> group_by(dist_id) |> summarise(grid_1124 = sum(est_pop)), by = "dist_id") |>
  mutate(across(c(bra, gts_v9, revised_v9, grid_1124), round)) |> select(-dist_id) |> arrange(district)
cmp_type <- count(st_drop_geometry(gts), aggregatio, name = "gts_v9") |>
  full_join(count(g, aggregatio, name = "revised_v9"), by = "aggregatio") |>
  full_join(count(st_drop_geometry(g1124), aggregatio, name = "grid_1124"), by = "aggregatio")
a_g <- st_union(gts); a_r <- st_union(grid); a_o <- st_union(g1124)
km2 <- function(x) as.numeric(st_area(x)) / 1e6
writeLines(c(
  "Revised v9 compared with GTS v9 and the 11-24 grid",
  "", "Cells by type:", capture.output(print(as.data.frame(cmp_type), row.names = FALSE)),
  "", sprintf("Area km2: GTS v9 %.2f, revised v9 %.2f, 11-24 %.2f; revised v9 & GTS v9 shared %.2f; revised v9 & 11-24 shared %.2f",
              km2(a_g), km2(a_r), km2(a_o), km2(st_intersection(a_g, a_r)), km2(st_intersection(a_r, a_o))),
  "", "Under-5 per district:", capture.output(print(as.data.frame(cmp_dist), row.names = FALSE))),
  file.path(OUT, "comparison.txt"))

writeLines(c(
  sprintf("Run: %s (%.1f min)", format(t_start, "%Y-%m-%d %H:%M:%S"), as.numeric(difftime(Sys.time(), t_start, units = "mins"))),
  "", sprintf("MIN_PIECE_M2: %s", paste(names(MIN_PIECE_M2), MIN_PIECE_M2, sep = " = ", collapse = "; ")),
  "", "Inputs (md5):", sprintf("  %s  %s", unname(tools::md5sum(IN)), IN),
  "", sprintf("Cells: %s; U5 total %s", fmt(nrow(grid)), fmt(sum(g$est_pop))),
  "", capture.output(sessionInfo())),
  file.path(OUT, "run_log.txt"))

say("Reading the shapefile back from the zip and measuring overlap")
back <- st_read(paste0("/vsizip/", zip_path, "/", SHP_NAME, ".shp"), quiet = TRUE) |> st_transform(UTM)
bp <- st_overlaps(back)
overlap_m2 <- sum(vapply(seq_along(bp), function(a) {
  b <- bp[[a]][bp[[a]] > a]
  if (!length(b)) 0 else sum(as.numeric(st_area(st_intersection(st_geometry(back)[a], st_geometry(back)[b]))))
}, numeric(1)))
say("  %s cells; U5 %s; tgt_id unique %s; admin_link filled %s; overlap %s m2",
    fmt(nrow(back)), fmt(sum(back$est_pop)), !anyDuplicated(back$tgt_id), fmt(sum(!is.na(back$admin_link))), fmt(overlap_m2))

say("Done: %s cells in %.1f min. GTS file: %s", fmt(nrow(grid)),
    as.numeric(difftime(Sys.time(), t_start, units = "mins")), zip_path)
cat(qc, sep = "\n")
cat(readLines(file.path(OUT, "comparison.txt")), sep = "\n")
