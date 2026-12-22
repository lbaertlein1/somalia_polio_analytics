# NOTE: bfs_propagate.cpp must be compiled before this module is used.
# Add this line to global.R (adjust path to match your project layout):
#
#   Rcpp::sourceCpp("path/to/bfs_propagate.cpp")
#
# bfs_propagate_cpp() will then be available in the global environment.
#
# v2 changes:
#   - compactness_penalty / max_cost removed throughout (dead parameters —
#     always 0 / Inf at every call site in practice; matches the trimmed
#     bfs_propagate_cpp signature).
#   - Distance-based friction blending from non-SIA facilities removed
#     (compute_distance_friction still defined below since it's harmless,
#     but no longer called from scene() — it was confirmed to be an
#     unintended exploration, not the intended design).
#   - This module is deliberately generic about what "district_sf" and
#     "facility_seed_sf" mean: for Health Areas, district_sf is the whole
#     district/planning-area polygon and facility_seed_sf is SIA
#     coordination sites; for Team Areas, district_sf is a single health
#     area's polygon and facility_seed_sf is population-weighted cluster
#     centers computed by compute_team_area_seeds() in
#     team_area_helpers.R. Same module, same propagation logic, different
#     inputs — instantiate a second copy of this module for Team Areas.

# ── Extracted to top level (was nested inside this module's moduleServer) ──
# get_unique_seed_cells / expand_seed_starter_cells / propagate_assignments
# used to be private to this module. Moved here, unchanged apart from
# propagate_assignments' starter_cells_list_override parameter -- an
# optional way to seed BFS growth from an existing set of cells per area
# rather than a single point. Currently unused (no caller passes a
# non-NULL value; it was added for team-area reconciliation, since
# removed in favor of a simpler model), but left in place since it's
# fully inert at its NULL default and removing it isn't worth the risk
# to this core, actively-used seeding path for every health-area and
# team-area generation. Neither function references anything from the
# module's closure -- both were already "pure" with respect to their own
# explicit parameters, so this move changes nothing about their behavior
# for existing callers.

get_unique_seed_cells <- function(grid_sf, site_sf) {
  # Ensure both are in the same CRS before computing distances
  grid_cents <- suppressWarnings(sf::st_centroid(grid_sf))
  if (!identical(sf::st_crs(site_sf), sf::st_crs(grid_cents)))
    site_sf <- sf::st_transform(site_sf, sf::st_crs(grid_cents))
  dist_mat <- as.matrix(sf::st_distance(site_sf, grid_cents))
  chosen <- integer(nrow(site_sf)); used <- integer(0)
  for (i in seq_len(nrow(site_sf))) {
    ord  <- order(dist_mat[i, ])
    pick <- ord[which(!(ord %in% used))[1]]
    if (length(pick) == 0 || is.na(pick)) pick <- ord[1]
    chosen[i] <- pick; used <- c(used, pick)
  }
  chosen
}

make_random_sites <- function(district_sf, n_dfa = 5, seed = 1) {
  set.seed(seed)
  pts <- sf::st_sample(district_sf, size = n_dfa, exact = TRUE)
  sf::st_sf(dfa_name = paste("Health Area", seq_len(n_dfa)), geometry = pts, crs = sf::st_crs(district_sf))
}

normalize_sites <- function(site_sf, grid_sf, name_col = NULL) {
  stopifnot(!is.null(site_sf), nrow(site_sf) > 0)
  site_sf <- sf::st_as_sf(site_sf) |> safe_make_valid() |> sf::st_transform(sf::st_crs(grid_sf))
  if (is.null(name_col)) {
    if ("dfa_name" %in% names(site_sf))           name_col <- "dfa_name"
    else if ("facility_name" %in% names(site_sf)) name_col <- "facility_name"
  }
  site_sf$dfa_name <- if (is.null(name_col)) paste("Health Area", seq_len(nrow(site_sf))) else as.character(site_sf[[name_col]])
  # Duplicate names would merge their health areas into one. The Facilities
  # step refuses to submit them, but versions saved before that check can
  # still hold duplicates -- number the repeats instead: "Name", "Name (2)".
  nm <- trimws(site_sf$dfa_name)
  nm[is.na(nm) | !nzchar(nm)] <- "Health Area"
  key <- tolower(gsub("\\s+", " ", nm))
  for (i in which(duplicated(key)))
    nm[i] <- paste0(nm[i], " (", sum(key[seq_len(i)] == key[i]), ")")
  site_sf$dfa_name <- nm
  site_sf
}

snap_seeds_into_district <- function(site_sf, district_sf, grid_sf, cell_friction_raw = NULL,
                                     inward_buffer_m = 500, max_snap_friction = 0.98) {
  stopifnot(nrow(grid_sf) > 0)
  # Dissolve to single row — planning area sf (rural remainder) may have
  # multiple rows if st_difference produced a multipart result
  if (nrow(district_sf) > 1)
    district_sf <- district_sf |>
      dplyr::summarise(geometry = sf::st_union(geometry), .groups = "drop") |>
      sf::st_as_sf()
  site_3857     <- sf::st_transform(site_sf, 3857)
  district_3857 <- sf::st_transform(safe_make_valid(district_sf), 3857)
  grid_cent     <- suppressWarnings(sf::st_centroid(sf::st_transform(grid_sf, 3857)))
  district_inner <- suppressWarnings(sf::st_buffer(district_3857, -inward_buffer_m))
  if (nrow(district_inner) == 0 || any(sf::st_is_empty(district_inner)))
    district_inner <- suppressWarnings(sf::st_buffer(district_3857, -250))
  if (nrow(district_inner) == 0 || any(sf::st_is_empty(district_inner)))
    district_inner <- district_3857
  seed_inside   <- lengths(sf::st_within(site_3857, district_3857)) > 0
  candidate_idx <- which(lengths(sf::st_within(grid_cent, district_inner)) > 0)
  if (length(candidate_idx) == 0)
    candidate_idx <- which(lengths(sf::st_within(grid_cent, district_3857)) > 0)
  if (length(candidate_idx) == 0) stop("No candidate grid centroids for seed snapping.")
  if (!is.null(cell_friction_raw) && length(cell_friction_raw) == nrow(grid_sf)) {
    keep <- cell_friction_raw[candidate_idx] <= max_snap_friction
    if (any(keep)) candidate_idx <- candidate_idx[keep]
  }
  candidate_cent <- grid_cent[candidate_idx, ]
  for (i in which(!seed_inside)) {
    d <- as.numeric(sf::st_distance(site_3857[i, ], candidate_cent))
    sf::st_geometry(site_3857)[[i]] <- sf::st_geometry(grid_cent)[[candidate_idx[which.min(d)]]]
  }
  sf::st_transform(site_3857, sf::st_crs(district_sf))
}

expand_seed_starter_cells <- function(seed_cells, neighbors_list, starter_rings = 1) {
  out <- vector("list", length(seed_cells))
  for (i in seq_along(seed_cells)) {
    visited <- frontier <- unique(seed_cells[i])
    for (r in seq_len(max(1L, starter_rings))) {
      nxt <- setdiff(unique(unlist(neighbors_list[as.character(frontier)], use.names = FALSE)), visited)
      if (length(nxt) == 0) break
      visited <- unique(c(visited, nxt)); frontier <- nxt
    }
    out[[i]] <- sort(unique(visited))
  }
  out
}

# =========================================================================
# propagate_assignments
#
# Wrapper around the compiled C++ Dijkstra implementation (bfs_propagate_cpp).
# The C++ function handles the hot loop; this R wrapper handles:
#   - seed cell expansion (expand_seed_starter_cells)
#   - converting list-of-names neighbors to indexed form
#   - mapping integer area indices back to area name strings
#   - post-BFS flood fill for any unassigned cells
#
# All penalties operate in raw friction (0-1) space BEFORE friction_to_cost.
# =========================================================================
propagate_assignments <- function(
grid_sf,
site_sf,
neighbors_list,
cell_friction_raw,
barrier_crossing_list        = NULL,
subdivision_crossing_list    = NULL,
subdivision_boundary_penalty = 0,
starter_rings                = 1,
cell_pop                     = NULL,
target_pop                   = NULL,
base_step_friction           = 0.05,
pop_saturation_pct           = 0.75,
pop_saturation_weight        = 0.4,
pop_saturation_max           = 0.4,
# Step length per cell, in fine-lattice units (variable grid: a coarse cell
# is k units across, so crossing it costs k steps). NULL = every cell 1,
# i.e. the standard grid exactly as before.
cell_step                    = NULL,
# Optional starter-region override: when supplied, this REPLACES the
# normal single-seed-plus-ring-expansion starter computation entirely --
# each element is the FULL set of already-assigned cell indices for that
# area, not just a ring around one point. Growth still happens via the
# same weighted BFS from there outward. Must be a list of length
# nrow(site_sf), same area order as site_sf. Barrier-crossing filtering
# (which assumes a single seed cell) is skipped entirely when this is
# supplied. Currently unused by any caller (see the header comment
# above) -- kept as general-purpose infrastructure, inert at its NULL
# default.
starter_cells_list_override  = NULL
) {
  stopifnot(nrow(grid_sf) > 0, nrow(site_sf) > 0)
  stopifnot(length(cell_friction_raw) == nrow(grid_sf))
  if (!is.null(starter_cells_list_override))
    stopifnot(length(starter_cells_list_override) == nrow(site_sf))
  
  n          <- nrow(grid_sf)
  area_names <- as.character(site_sf$dfa_name)
  n_areas    <- length(area_names)
  # A representative cell per area is still needed even with an override --
  # only used below for barrier-crossing filtering (inactive whenever an
  # override is supplied) and as a fallback identity, never for BFS growth
  # itself when starter_cells_list_override is set.
  seed_cells <- if (!is.null(starter_cells_list_override))
    vapply(starter_cells_list_override, function(x) as.integer(x[1]), integer(1))
  else get_unique_seed_cells(grid_sf, site_sf)
  
  use_pop <- !is.null(cell_pop) && !is.null(target_pop) &&
    pop_saturation_weight > 0 && target_pop > 0 &&
    length(cell_pop) == n
  
  # neighbors_list and crossing lists are already positional integer lists
  # keyed by cell_id string — unname them for C++ (which needs plain lists)
  nbrs_indexed    <- unname(neighbors_list)
  barrier_indexed <- if (!is.null(barrier_crossing_list))
    unname(barrier_crossing_list) else vector("list", 0)
  subdiv_indexed  <- if (!is.null(subdivision_crossing_list))
    unname(subdivision_crossing_list) else vector("list", 0)
  
  # ── Expand seed starter cells, UNLESS an override region was supplied ──
  if (!is.null(starter_cells_list_override)) {
    starter_cells_indexed <- lapply(starter_cells_list_override, as.integer)
  } else {
    starter_cells_list <- expand_seed_starter_cells(seed_cells, neighbors_list, starter_rings)
    
    # Filter starters that cross hard barriers away from their seed
    starter_cells_indexed <- lapply(seq_len(n_areas), function(i) {
      starters <- starter_cells_list[[i]]
      if (!is.null(barrier_crossing_list) && length(starters) > 1) {
        keep <- starters[1]
        seed_nbrs <- neighbors_list[[as.character(grid_sf$cell_id[seed_cells[i]])]]
        for (cand in starters[-1]) {
          if (!(cand %in% seed_nbrs &&
                cand %in% barrier_crossing_list[[seed_cells[i]]])) {
            keep <- c(keep, cand)
          }
        }
        # and the outer ring: only what the seed reaches without crossing
        starters <- unique(keep); reached <- starters[1]
        repeat { more <- unlist(lapply(reached, function(ci) setdiff(neighbors_list[[ci]], barrier_crossing_list[[ci]])))
          more <- setdiff(intersect(more, starters), reached); if (!length(more)) break; reached <- c(reached, more) }
        starters <- reached
      }
      as.integer(starters)
    })

    # Resolve overlapping starter regions BEFORE the BFS. bfs_propagate_cpp()
    # hands out starter cells first come, first served, in area order --
    # so when seeds sat within a couple of cells of each other (common for
    # team areas in a dense urban health area, where population-weighted
    # seeds crowd together), an earlier area's starter rings could claim a
    # later area's seed cell and every other starter it had. That area
    # then started with nothing, grew nothing, and silently vanished from
    # the generated map (e.g. 23 of 31 requested teams, 37 of 53).
    #   1. Every area keeps its OWN seed cell (unique per area, see
    #      get_unique_seed_cells()) -- so no area can be left empty.
    #   2. Every other contested starter cell goes to the NEAREST seed,
    #      not to whichever area happens to come first -- so crowded areas
    #      split their shared starting ground fairly instead of a late one
    #      being boxed into its single seed cell.
    all_seed_cells <- as.integer(seed_cells)
    starter_cells_indexed <- lapply(seq_len(n_areas), function(i)
      unique(c(all_seed_cells[i], setdiff(starter_cells_indexed[[i]], all_seed_cells[-i]))))
    claims <- unlist(starter_cells_indexed)
    contested <- unique(claims[duplicated(claims)])
    if (length(contested) > 0) {
      cxy  <- sf::st_coordinates(suppressWarnings(sf::st_centroid(sf::st_geometry(grid_sf))))
      sxy  <- cxy[all_seed_cells, , drop = FALSE]
      owners_of <- lapply(contested, function(ci) which(vapply(starter_cells_indexed, function(s) ci %in% s, logical(1))))
      winner <- vapply(seq_along(contested), function(k) {
        cand <- owners_of[[k]]
        d    <- (sxy[cand, 1] - cxy[contested[k], 1])^2 + (sxy[cand, 2] - cxy[contested[k], 2])^2
        cand[which.min(d)]
      }, integer(1))
      for (k in seq_along(contested)) for (i in setdiff(owners_of[[k]], winner[k]))
        starter_cells_indexed[[i]] <- setdiff(starter_cells_indexed[[i]], contested[k])
    }
  }
  
  # ── Call C++ BFS ───────────────────────────────────────────────────────
  grow <- function(starters, barriers) bfs_propagate_cpp(
    n_cells           = n,
    neighbors         = nbrs_indexed,
    cell_friction_raw = as.numeric(cell_friction_raw),
    seed_cells        = as.integer(seed_cells),
    starter_cells_list = starters,
    barrier_mat       = barriers,
    subdiv_mat        = subdiv_indexed,
    subdiv_penalty    = as.double(subdivision_boundary_penalty),
    base_step_fric    = as.double(base_step_friction),
    use_pop           = isTRUE(use_pop),
    cell_pop          = if (use_pop) as.numeric(cell_pop) else numeric(n),
    target_pop        = as.double(if (use_pop) target_pop else 0),
    pop_sat_pct       = as.double(pop_saturation_pct),
    pop_sat_weight    = as.double(pop_saturation_weight),
    pop_sat_max       = as.double(pop_saturation_max),
    n_areas           = as.integer(n_areas),
    step_scale        = if (!is.null(cell_step) && length(cell_step) == n) as.numeric(cell_step) else numeric(0)
  )
  
  cpp_result <- grow(starter_cells_indexed, barrier_indexed)

  # Map 0-based area indices back to area name strings
  owner_idx  <- cpp_result$owner      # 0-based, -1 = unassigned
  best_cost  <- cpp_result$best_cost
  # A river bank without a site of its own: filled from across the river
  if (length(barrier_indexed) && any(owner_idx < 0L)) {
    left <- which(owner_idx < 0L)
    more <- grow(lapply(seq_len(n_areas) - 1L, function(a) which(owner_idx == a)), vector("list", 0))
    best_cost[left] <- max(best_cost[-left]) + more$best_cost[left]; owner_idx <- more$owner
  }
  
  owner <- ifelse(owner_idx >= 0L, area_names[owner_idx + 1L], NA_character_)
  
  # ── Post-BFS: flood fill any unassigned cells ──────────────────────────
  unassigned <- which(is.na(owner))
  if (length(unassigned) > 0) {
    max_passes <- n
    pass       <- 0L
    while (length(unassigned) > 0 && pass < max_passes) {
      pass     <- pass + 1L
      progress <- FALSE
      for (cell_i in unassigned) {
        nbrs          <- nbrs_indexed[[cell_i]]
        assigned_nbrs <- nbrs[!is.na(owner[nbrs])]
        if (length(assigned_nbrs) > 0) {
          best_nbr      <- assigned_nbrs[which.min(best_cost[assigned_nbrs])]
          owner[cell_i] <- owner[best_nbr]
          progress      <- TRUE
        }
      }
      unassigned <- which(is.na(owner))
      if (!progress) break
    }
    if (length(unassigned) > 0) {
      fallback          <- names(which.max(table(owner[!is.na(owner)])))
      owner[unassigned] <- fallback
      cat("[propagate_assignments] fallback assigned", length(unassigned),
          "disconnected cell(s) to:", fallback, "\n")
    }
  }
  
  list(assignments = owner, cumulative_cost = best_cost,
       seeds_sf = site_sf, seed_cell_id = seed_cells)
}

# ── Also extracted to top level, same reasoning as above ──────────────────
# make_paint_grid / build_neighbors_list / extract_cell_friction_from_raster /
# extract_cell_population -- pulled out so team-area reconciliation could
# reuse them from team_area_helpers.R (since removed in favor of a
# simpler model with no reconciliation at all). Left at top level rather
# than reverted back into the module's closure -- no caller outside this
# module uses them anymore, but they're still exactly what scene() itself
# calls below, so there's nothing to gain from moving them back and real
# risk in doing so. All four are pure w.r.t. their own explicit
# parameters (no closure captures) -- this scope changes nothing about
# their behavior. safe_make_valid used by make_paint_grid is already
# global (app_helpers.R), not duplicated here.

make_paint_grid <- function(district_sf, grid_n = 150, grid_spec = NULL) {
  # Variable grid ("finer grid in towns", helpers/variable_grid.R) when the
  # version has a grid spec; NULL = the standard grid below, unchanged.
  if (!is.null(grid_spec)) {
    vg <- build_variable_paint_grid(district_sf, grid_spec)
    if (!is.null(vg)) return(vg)   # NULL: spec no longer covers the outline -> standard grid
  }
  district_sf   <- safe_make_valid(district_sf)
  district_3857 <- sf::st_transform(district_sf, 3857)
  bbox     <- sf::st_bbox(district_3857)
  max_dim  <- max(bbox$xmax - bbox$xmin, bbox$ymax - bbox$ymin)
  cellsize <- max_dim / grid_n
  
  raw_grid <- sf::st_make_grid(district_3857, cellsize = cellsize,
                               what = "polygons", square = TRUE)
  
  # Record full grid dimensions BEFORE filtering — needed for arithmetic
  # neighbour lookup. st_make_grid fills bbox row-by-row (bottom to top),
  # ncols = ceil((xmax-xmin)/cellsize), nrows = ceil((ymax-ymin)/cellsize).
  ncols_full <- ceiling((bbox$xmax - bbox$xmin) / cellsize)
  nrows_full <- ceiling((bbox$ymax - bbox$ymin) / cellsize)
  n_full     <- ncols_full * nrows_full
  
  full_idx <- seq_along(raw_grid)   # 1-based index in full grid
  
  grid_sf_full <- sf::st_sf(
    full_idx = full_idx,
    geometry = raw_grid,
    crs      = sf::st_crs(district_3857)
  )
  
  cent_3857 <- suppressWarnings(sf::st_centroid(grid_sf_full))
  inside    <- lengths(sf::st_within(cent_3857, district_3857)) > 0
  
  grid_sf   <- grid_sf_full[inside, ]
  grid_sf$cell_id  <- seq_len(nrow(grid_sf))

  # row/col in the FULL (unfiltered) grid -- same arithmetic
  # build_neighbors_list()/build_edge_list() already use internally, just
  # exposed here as per-cell columns so the vertex-editing JS can identify
  # each cell's corners without needing any new data pipeline: it derives
  # vertex identity as "${row}_${col}" directly from these, matching how
  # build_neighbors_list() itself locates a cell's neighbors.
  grid_sf$row <- (grid_sf$full_idx - 1L) %/% ncols_full
  grid_sf$col <- (grid_sf$full_idx - 1L) %% ncols_full

  cent_inside <- cent_3857[inside, ]
  coords      <- sf::st_coordinates(sf::st_transform(cent_inside, 4326))
  grid_sf     <- sf::st_transform(grid_sf, 4326)
  grid_sf$centroid_lon <- coords[, 1]
  grid_sf$centroid_lat <- coords[, 2]
  
  list(
    grid_sf     = grid_sf,
    max_dim_m   = as.numeric(max_dim),
    ncols_full  = as.integer(ncols_full),
    nrows_full  = as.integer(nrows_full),
    inside_mask = inside   # logical length n_full; TRUE = cell kept
  )
}

build_neighbors_list <- function(grid_sf, allow_diagonal = TRUE,
                                 ncols_full = NULL, inside_mask = NULL) {
  # Fast arithmetic path: for a regular square grid, neighbours are at
  # known index offsets in the full (unfiltered) grid. No spatial ops needed.
  # Falls back to st_touches if grid metadata is unavailable.
  if (!is.null(ncols_full) && !is.null(inside_mask)) {
    n        <- nrow(grid_sf)
    # Map from filtered position (1-based) to full-grid index (1-based)
    full_ids <- grid_sf$full_idx   # stored by make_paint_grid
    # Reverse map: full_idx -> filtered position (0 = not in district)
    max_full <- max(full_ids)
    full_to_pos <- integer(max_full)
    full_to_pos[full_ids] <- seq_len(n)
    
    offsets <- if (isTRUE(allow_diagonal))
      c(-ncols_full - 1L, -ncols_full, -ncols_full + 1L,
        -1L,                             1L,
        ncols_full - 1L,  ncols_full,  ncols_full + 1L)
    else
      c(-ncols_full, -1L, 1L, ncols_full)
    
    neighbors_list <- vector("list", n)
    for (i in seq_len(n)) {
      fi      <- full_ids[i]
      fi_row  <- (fi - 1L) %/% ncols_full
      nbr_fis <- fi + offsets
      # Exclude out-of-bounds and wrap-around (left/right edge)
      valid   <- nbr_fis >= 1L & nbr_fis <= max_full
      # Prevent row wrap: neighbours must be in adjacent rows
      nbr_rows <- (nbr_fis - 1L) %/% ncols_full
      valid    <- valid & abs(nbr_rows - fi_row) <= 1L
      nbr_fis  <- nbr_fis[valid]
      # Keep only cells that are inside the district
      pos <- full_to_pos[nbr_fis]
      neighbors_list[[i]] <- pos[pos > 0L]
    }
    names(neighbors_list) <- as.character(grid_sf$cell_id)
    return(neighbors_list)
  }
  
  # Fallback: spatial st_touches (slow but always correct)
  grid_3857  <- sf::st_transform(grid_sf, 3857)
  touch_list <- if (isTRUE(allow_diagonal)) sf::st_touches(grid_3857) else
    sf::st_relate(grid_3857, grid_3857, pattern = "F***1****")
  neighbors_list <- lapply(touch_list, as.integer)
  names(neighbors_list) <- as.character(grid_sf$cell_id)
  neighbors_list
}

# Each grid cell's friction = the AVERAGE of the friction raster cells inside
# it (area-weighted, same approach extract_cell_population() uses for
# population). Grid cells are 100-500m and the raster is 100m, so a single
# centre sample would pick one arbitrary pixel out of up to 25. Falls back
# to the centre sample only if the averaging itself fails.
#
# Pixels outside the district are stored as 0 in the per-district files
# (parse_district_friction_surfaces.R), and real friction is never below
# 0.05, so 0 is treated as "no data" here. Otherwise every grid cell on the
# district edge would average in zeros from outside and become a cheap
# corridor running all the way round the district.
extract_cell_friction_from_raster <- function(grid_sf, district_sf, friction_path) {
  if (!file.exists(friction_path)) stop("Friction raster not found: ", friction_path)
  r         <- terra::subst(terra::rast(friction_path), 0, NA)
  grid_proj <- sf::st_transform(grid_sf, sf::st_crs(terra::crs(r)))
  vals <- tryCatch(
    as.numeric(exactextractr::exact_extract(x = raster::raster(r), y = grid_proj, fun = "mean", progress = FALSE)),
    error = function(e) {
      cat("[friction] mean extraction failed, using cell centres:", conditionMessage(e), "\n")
      as.numeric(terra::extract(r, terra::centroids(terra::vect(grid_proj)))[, 2])
    }
  )
  if (all(is.na(vals))) stop("All friction values are NA for: ", friction_path)
  if (anyNA(vals)) vals[is.na(vals)] <- stats::median(vals, na.rm = TRUE)
  vals[!is.finite(vals)] <- stats::median(vals[is.finite(vals)], na.rm = TRUE)
  pmin(pmax(vals, 0), 1)
}

extract_cell_population <- function(grid_sf, u5_rast) {
  if (is.null(u5_rast)) return(rep(0, nrow(grid_sf)))
  grid_proj <- sf::st_transform(grid_sf, sf::st_crs(terra::crs(u5_rast)))
  vals <- tryCatch(
    exactextractr::exact_extract(x = raster::raster(u5_rast), y = grid_proj, fun = "sum"),
    error = function(e) as.numeric(terra::extract(u5_rast, terra::centroids(terra::vect(grid_proj)))[, 2])
  )
  vals[is.na(vals)] <- 0
  as.numeric(vals)
}


# Disk cache for the outline-only part of a scene (see scene() below), in this
# R session's temp folder. Oldest files are dropped past SCENE_CACHE_MAX.
SCENE_CACHE_MAX <- 40
.scene_cache_dir <- function() { d <- file.path(tempdir(), 'scene_cache'); dir.create(d, showWarnings = FALSE); d }
.scene_cache_get <- function(key) {
  f <- file.path(.scene_cache_dir(), paste0(key, '.rds'))
  if (!file.exists(f)) return(NULL)
  tryCatch({ Sys.setFileTime(f, Sys.time()); readRDS(f) }, error = function(e) NULL)
}
.scene_cache_put <- function(key, value) {
  d <- .scene_cache_dir()
  tryCatch(saveRDS(value, file.path(d, paste0(key, '.rds')), compress = FALSE), error = function(e) NULL)
  f <- list.files(d, full.names = TRUE)
  if (length(f) > SCENE_CACHE_MAX) unlink(f[order(file.mtime(f))][seq_len(length(f) - SCENE_CACHE_MAX)])
  invisible(NULL)
}

initialHealthAreaGenerationServer <- function(
    id,
    district_sf,           # planning area sf (health area, for Team Areas) — used for grid
    friction_district_sf = NULL,  # full district sf for friction path lookup;
    # defaults to district_sf when NULL
    grid_n,
    n_dfa = 5,
    seed = 1,
    facility_seed_sf = reactive(NULL),
    facility_name_col = NULL,
    river = reactive(NULL),            # from river_for(): not grown across, except at a crossing
    subdivision_lines_sf = reactive(NULL),
    subdivision_boundary_penalty = 0.99,
    allow_diagonal = TRUE,
    # Folder of per-district friction files. A reactive (the campaign's
    # boundary set -- friction_dir_for_campaign()) or a plain path.
    friction_dir = reactive(friction_dir_for_campaign(NULL)),
    friction_lookup_csv = NULL,   # NULL = <friction_dir>/district_friction_index.csv
    # WorldPop raster — if provided, enables population saturation penalty
    u5_rast = NULL,
    # Raw friction addition per step (0-1 scale), independent of terrain.
    # Adds a small baseline cost to every move, limiting runaway expansion
    # into empty areas. 0.05 = +5% friction per step.
    base_step_friction = 0.05,
    # Fraction of target_pop at which saturation penalty starts (0-1)
    pop_saturation_pct = 0.75,
    # Rate at which saturation adds to raw friction per unit of excess.
    # At excess = 1.0 (double the target), adds pop_saturation_weight to friction.
    # e.g. 0.4 means at 2x target pop, raw friction increases by 0.4
    pop_saturation_weight = 0.4,
    # Hard cap on how much population saturation can add to raw friction (0-1)
    pop_saturation_max = 0.4,
    # Gate on the scene reactive itself, defaulting to always-on so every
    # existing caller (Health Areas' own generation) is unaffected. Team
    # Areas passes its own tab_active() here: without this, scene() runs
    # its full expensive computation (grid build, friction extraction,
    # BFS propagation, seed placement) the moment anything reads it --
    # including just being listed as an observeEvent() trigger elsewhere,
    # which forces evaluation to check for changes regardless of whether
    # that tab is even visible. A crash inside scene() (e.g. team seed
    # placement failing for a sparsely-populated health area) can then
    # surface while the user is on a completely different tab, since the
    # computation runs silently in the background either way.
    active = reactive(TRUE),
    # Top-level shiny::withProgress() message -- lets each caller (Health
    # Areas vs Team Areas) show wording that actually matches what it's
    # generating, since this one function serves both. Team Areas passes
    # its own; Health Areas' default below covers it without needing to
    # pass anything.
    progress_message = "Generating health area boundaries...",
    # Variable grid spec (helpers/variable_grid.R): a reactive returning the
    # spec, or NULL for the standard grid. Default NULL = standard grid, so
    # Team Areas (which never passes it) is unaffected.
    grid_spec = reactive(NULL),
    # Tracks to draw from (helpers/track_drawing.R): a reactive returning a
    # data.frame (area = the name of the seed each point belongs to, lon, lat,
    # team_no, health_area, day), or NULL for travel and population alone.
    tracks = reactive(NULL)
) {
  moduleServer(id, function(input, output, session) {
    
    safe_make_valid <- function(x) {
      if (is.null(x)) return(x)
      suppressWarnings(sf::st_make_valid(x))
    }
    
    std_name <- function(x) {
      x |> tolower() |>
        gsub("[^a-z0-9]+", "_", x = _) |>
        gsub("^_+|_+$", "", x = _)
    }
    
    
    build_seed_points_outputs <- function(seed_points_sf) {
      seed_pts    <- sf::st_transform(seed_points_sf, 4326)
      seed_coords <- sf::st_coordinates(seed_pts)
      seed_points_df <- data.frame(
        dfa_name = as.character(seed_pts$dfa_name),
        lon = seed_coords[, 1], lat = seed_coords[, 2],
        stringsAsFactors = FALSE
      )
      seed_points_list <- lapply(seq_len(nrow(seed_points_df)), function(i) {
        list(dfa_name = seed_points_df$dfa_name[i],
             lon = unname(seed_points_df$lon[i]),
             lat = unname(seed_points_df$lat[i]))
      })
      list(seed_points_sf = seed_pts, seed_points_df = seed_points_df, seed_points_list = seed_points_list)
    }
    
    
    build_edge_list <- function(grid_sf, district_sf,
                                ncols_full = NULL, inside_mask = NULL) {
      # Fast arithmetic path: a cell is on the district edge if any of its
      # 8 neighbours (in the full grid) is outside the district.
      if (!is.null(ncols_full) && !is.null(inside_mask) &&
          "full_idx" %in% names(grid_sf)) {
        n        <- nrow(grid_sf)
        full_ids <- grid_sf$full_idx
        max_full <- length(inside_mask)
        offsets  <- c(-ncols_full - 1L, -ncols_full, -ncols_full + 1L,
                      -1L,                             1L,
                      ncols_full - 1L,  ncols_full,  ncols_full + 1L)
        edge_flag <- logical(n)
        for (i in seq_len(n)) {
          fi       <- full_ids[i]
          fi_row   <- (fi - 1L) %/% ncols_full
          nbr_fis  <- fi + offsets
          valid    <- nbr_fis >= 1L & nbr_fis <= max_full
          nbr_rows <- (nbr_fis - 1L) %/% ncols_full
          valid    <- valid & abs(nbr_rows - fi_row) <= 1L
          nbr_fis  <- nbr_fis[valid]
          # Edge if any valid neighbour position is outside the district
          # OR if any offset goes out of the full grid bounds (true boundary)
          if (any(!valid) || any(!inside_mask[nbr_fis])) edge_flag[i] <- TRUE
        }
        edge_list <- as.list(edge_flag)
        names(edge_list) <- as.character(grid_sf$cell_id)
        return(edge_list)
      }
      
      # Fallback: spatial st_intersects
      grid_sf_3857  <- sf::st_transform(grid_sf, 3857)
      district_3857 <- sf::st_transform(district_sf, 3857)
      cell_bbox     <- sf::st_bbox(grid_sf_3857[1, ])
      edge_buffer   <- max(cell_bbox["xmax"] - cell_bbox["xmin"],
                           cell_bbox["ymax"] - cell_bbox["ymin"]) * 0.05
      district_boundary_3857 <- sf::st_boundary(district_3857) |>
        sf::st_buffer(edge_buffer)
      edge_flag <- lengths(sf::st_intersects(grid_sf_3857,
                                             district_boundary_3857)) > 0
      edge_list <- as.list(edge_flag)
      names(edge_list) <- as.character(grid_sf$cell_id)
      edge_list
    }
    
    infer_admin_fields <- function(district_sf) {
      nm <- names(district_sf); nm_low <- tolower(nm)
      find_first <- function(candidates) {
        hit <- nm[match(candidates, nm_low, nomatch = 0)]; hit <- hit[hit != ""]
        if (length(hit) == 0) return(NA_character_); hit[1]
      }
      list(
        zone_field     = find_first(c("zone", "state", "admin1", "state_name", "zone_name")),
        region_field   = find_first(c("region", "admin2", "region_name")),
        district_field = find_first(c("district", "admin3", "district_name"))
      )
    }
    
    get_district_friction_path <- function(district_sf, friction_dir, friction_lookup_csv = NULL) {
      stopifnot(nrow(district_sf) == 1)
      fields <- infer_admin_fields(district_sf)
      if (any(is.na(unlist(fields)))) stop("Could not infer zone/region/district field names.")
      zone_val     <- std_name(as.character(district_sf[[fields$zone_field]][1]))
      region_val   <- std_name(as.character(district_sf[[fields$region_field]][1]))
      district_val <- std_name(as.character(district_sf[[fields$district_field]][1]))
      direct_path  <- file.path(friction_dir, paste0(zone_val, "__", region_val, "__", district_val, "__friction_100m.tif"))
      if (file.exists(direct_path)) return(direct_path)
      if (!is.null(friction_lookup_csv) && file.exists(friction_lookup_csv)) {
        idx <- tryCatch(utils::read.csv(friction_lookup_csv, stringsAsFactors = FALSE), error = function(e) NULL)
        if (!is.null(idx) && nrow(idx) > 0) {
          idx_names    <- tolower(names(idx))
          zone_col     <- names(idx)[match(c("zone","state","admin1"), idx_names, nomatch=0)][1]
          region_col   <- names(idx)[match(c("region","admin2"),       idx_names, nomatch=0)][1]
          district_col <- names(idx)[match(c("district","admin3"),     idx_names, nomatch=0)][1]
          file_col     <- names(idx)[match(c("file_name","filename","file","path"), idx_names, nomatch=0)][1]
          if (!any(is.na(c(zone_col, region_col, district_col, file_col)))) {
            idx$zone_std <- std_name(idx[[zone_col]]); idx$region_std <- std_name(idx[[region_col]]); idx$district_std <- std_name(idx[[district_col]])
            hit <- idx |> dplyr::filter(.data$zone_std == zone_val, .data$region_std == region_val, .data$district_std == district_val)
            if (nrow(hit) > 0) {
              candidate <- hit[[file_col]][1]
              if (file.exists(candidate)) return(candidate)
              candidate2 <- file.path(friction_dir, basename(candidate))
              if (file.exists(candidate2)) return(candidate2)
            }
          }
        }
      }
      tif_files <- list.files(friction_dir, pattern = "\\.tif$", full.names = TRUE)
      hit <- tif_files[grepl(paste(zone_val, region_val, district_val, sep="__"), basename(tif_files), fixed=TRUE)]
      if (length(hit) >= 1) return(hit[1])
      stop(paste0("No district friction raster found for: ", zone_val, " / ", region_val, " / ", district_val))
    }
    
    
    
    # Retained but no longer called from scene() below — distance-based
    # friction blending from non-SIA facilities was confirmed to be an
    # unintended exploration, not the intended design. Left here in case
    # it's wanted again later, but it is dead code as of v2.
    compute_distance_friction <- function(grid_sf, facility_sf, flat_km = 5, inflect_km = 10, steepness = 2.5) {
      if (is.null(facility_sf) || nrow(facility_sf) == 0) return(rep(0, nrow(grid_sf)))
      grid_cent <- suppressWarnings(sf::st_centroid(sf::st_transform(grid_sf, 3857)))
      dist_km   <- apply(as.matrix(sf::st_distance(grid_cent, sf::st_transform(facility_sf, 3857))), 1, min) / 1000
      penalty   <- 1 / (1 + exp(-(dist_km  - inflect_km) / steepness))
      baseline  <- 1 / (1 + exp(-(flat_km  - inflect_km) / steepness))
      pmax(0, (penalty - baseline) / (1 - baseline))
    }
    
    friction_to_cost <- function(x, min_cost = 1, soft_block_cost = 1000, knee = 0.90, power_low = 2, power_high = 6) {
      x <- pmin(pmax(x, 0), 1)
      ifelse(x <= knee,
             min_cost + ((x / knee) ^ power_low) * 99,
             100 + (((x - knee) / (1 - knee)) ^ power_high) * (soft_block_cost - 100)
      )
    }
    
    build_barrier_crossing_matrix <- function(grid_sf, neighbors_list, barrier_lines_sf) {
      n   <- nrow(grid_sf)
      out <- vector("list", n)
      names(out) <- as.character(grid_sf$cell_id)
      if (is.null(barrier_lines_sf) || nrow(barrier_lines_sf) == 0) {
        for (i in seq_len(n)) out[[i]] <- integer(0)
        return(out)
      }
      
      grid_3857    <- sf::st_transform(grid_sf, 3857)
      cent_3857    <- suppressWarnings(sf::st_centroid(grid_3857))
      barrier_3857 <- safe_make_valid(sf::st_transform(barrier_lines_sf, 3857))
      coords_m     <- sf::st_coordinates(cent_3857)   # matrix, no per-cell extraction
      
      # Build all unique forward edges (i < j) as a two-column matrix --
      # vectorised (same edges, same order as the old per-cell loop, whose
      # growing c() appends made this step quadratic in the cell count).
      nb_ord <- neighbors_list[as.character(grid_sf$cell_id)]
      edge_i <- rep(seq_len(n), lengths(nb_ord)); edge_j <- as.integer(unlist(nb_ord, use.names = FALSE))
      fwd    <- edge_j > edge_i
      edge_i <- edge_i[fwd]; edge_j <- edge_j[fwd]
      # Only pairs with a cell close to a line can cross it
      reach <- 1.1 * max(sqrt(as.numeric(sf::st_area(sf::st_set_crs(sf::st_geometry(grid_3857), NA)))))
      near  <- lengths(suppressMessages(sf::st_intersects(cent_3857, sf::st_buffer(sf::st_geometry(barrier_3857), reach)))) > 0
      close <- near[edge_i] | near[edge_j]
      edge_i <- edge_i[close]; edge_j <- edge_j[close]
      
      if (length(edge_i) == 0) {
        for (i in seq_len(n)) out[[i]] <- integer(0)
        return(out)
      }
      
      # Build all centroid-to-centroid segments as a single sfc — one
      # bulk st_intersects call instead of one per edge
      segs_sfc <- sf::st_sfc(
        mapply(function(i, j) {
          sf::st_linestring(rbind(coords_m[i, , drop = FALSE],
                                  coords_m[j, , drop = FALSE]))
        }, edge_i, edge_j, SIMPLIFY = FALSE),
        crs = sf::st_crs(cent_3857)
      )
      
      hits <- lengths(sf::st_intersects(segs_sfc, barrier_3857)) > 0
      
      # Populate output list (symmetric)
      for (k in which(hits)) {
        i <- edge_i[k]; j <- edge_j[k]
        out[[i]] <- c(out[[i]], j)
        out[[j]] <- c(out[[j]], i)
      }
      for (i in seq_len(n)) {
        if (is.null(out[[i]])) out[[i]] <- integer(0)
        else out[[i]] <- sort(unique(out[[i]]))
      }
      out
    }
    
    
    make_start_assignment <- function(
    grid_sf, district_sf, neighbors_list, cell_friction_raw,
    barrier_crossing_list = NULL, n_dfa = 5, seed = 1,
    subdivision_crossing_list = NULL, subdivision_boundary_penalty = 0,
    starter_rings = 1,
    cell_pop = NULL, target_pop = NULL, base_step_friction = 0.05,
    pop_saturation_pct = 0.75, pop_saturation_weight = 0.4, pop_saturation_max = 0.4, cell_step = NULL
    ) {
      propagate_assignments(
        grid_sf = grid_sf,
        site_sf = make_random_sites(district_sf = district_sf, n_dfa = n_dfa, seed = seed),
        neighbors_list = neighbors_list, cell_friction_raw = cell_friction_raw,
        barrier_crossing_list = barrier_crossing_list,
        subdivision_crossing_list    = subdivision_crossing_list,
        subdivision_boundary_penalty = subdivision_boundary_penalty,
        starter_rings = starter_rings,
        cell_pop = cell_pop, target_pop = target_pop, base_step_friction = base_step_friction,
        pop_saturation_pct = pop_saturation_pct, pop_saturation_weight = pop_saturation_weight,
        pop_saturation_max = pop_saturation_max, cell_step = cell_step
      )
    }
    
    make_start_assignment_from_sites <- function(
    grid_sf, district_sf, site_sf, neighbors_list, cell_friction_raw,
    barrier_crossing_list = NULL, name_col = NULL,
    subdivision_crossing_list = NULL, subdivision_boundary_penalty = 0,
    starter_rings = 1,
    cell_pop = NULL, target_pop = NULL, base_step_friction = 0.05,
    pop_saturation_pct = 0.75, pop_saturation_weight = 0.4, pop_saturation_max = 0.4, cell_step = NULL,
    tracks = NULL
    ) {
      site_sf <- normalize_sites(site_sf = site_sf, grid_sf = grid_sf, name_col = name_col)
      site_sf <- snap_seeds_into_district(
        site_sf = site_sf, district_sf = district_sf, grid_sf = grid_sf,
        cell_friction_raw = cell_friction_raw, inward_buffer_m = 500, max_snap_friction = 0.98
      )
      grow <- function(starters = NULL) propagate_assignments(
        starter_cells_list_override = starters,
        grid_sf = grid_sf, site_sf = site_sf, neighbors_list = neighbors_list,
        cell_friction_raw = cell_friction_raw,
        barrier_crossing_list = barrier_crossing_list,
        subdivision_crossing_list    = subdivision_crossing_list,
        subdivision_boundary_penalty = subdivision_boundary_penalty,
        starter_rings = starter_rings,
        cell_pop = cell_pop, target_pop = target_pop, base_step_friction = base_step_friction,
        pop_saturation_pct = pop_saturation_pct, pop_saturation_weight = pop_saturation_weight,
        pop_saturation_max = pop_saturation_max, cell_step = cell_step
      )
      base <- grow()
      if (is.null(tracks) || nrow(tracks) == 0) return(base)
      drawn <- tryCatch(draw_from_tracks(grid_sf, neighbors_list, tracks, area_names = as.character(base$seeds_sf$dfa_name),
                                         seed_cells = base$seed_cell_id, base = base$assignments, grow = grow),
                        error = function(e) { cat('[tracks] drawing failed, travel and population used:', conditionMessage(e), '\n'); NULL })
      if (is.null(drawn)) return(base)
      drawn$seed_cell_id <- base$seed_cell_id
      drawn
    }
    
    scene <- reactive({
      req(active())
      req(district_sf()); req(nrow(district_sf()) > 0); req(grid_n())
      
      # Lay-language descriptions for the loading indicator -- shown via
      # a bottom-left progress block rather than technical step names,
      # so a non-technical user sees what's actually happening and that
      # nothing is stuck, not just an unlabeled spinner. shiny::
      # incProgress()'s detail= is what actually reaches the browser
      # mid-computation -- it's one of the few Shiny mechanisms that
      # forces an immediate flush rather than batching until this whole
      # reactive finishes, which is why it's used here instead of a
      # plain session$sendCustomMessage() (which would just queue up and
      # arrive all at once, defeating the purpose of incremental status).
      #
      # This was tried once before and reverted on suspicion it broke
      # team-area generation (which shares this exact function) -- that
      # suspicion turned out to be wrong. The actual cause, confirmed by
      # direct debugging, was an unrelated bug in team-area's own
      # observeEvent() watching this reactive's result, which has since
      # been fixed independently (converted to observe()+isolate() in
      # mod_team_area_tab.R). Reverting withProgress() at the time never
      # actually fixed team-area on its own -- only that separate fix
      # did -- which is the evidence this was safe to restore.
      .step_descriptions <- c(
        "grid build"                     = "Building the map grid",
        "neighbors list"                 = "Mapping which grid cells touch each other",
        "friction extract"               = "Reading terrain and travel conditions",
        "population extract"             = "Estimating population in each grid cell",
        "barrier crossing matrix"        = "Checking for roads and rivers crossing the area",
        "subdivision crossing matrix"    = "Checking internal administrative boundaries",
        "BFS propagation (from sites)"   = "Growing health area boundaries out from coordination sites",
        "BFS propagation (random seeds)" = "Growing health area boundaries",
        "edge list"                      = "Finalizing boundary lines"
      )
      # Approximate, fixed-size steps (not all 8 always run -- e.g. no
      # barriers/subdivisions present skips those two) -- an evenly-paced
      # bar that doesn't quite reach 100% before the real completion
      # signal is a far better user experience than a precisely accurate
      # one that requires predicting which optional steps will run.
      .t <- function(label, expr) {
        desc <- unname(.step_descriptions[label])
        if (is.na(desc)) desc <- label
        shiny::incProgress(amount = 1/8, detail = desc)
        t0 <- proc.time()[["elapsed"]]
        result <- force(expr)
        cat(sprintf("[timing] %-30s %.2f s\n", label, proc.time()[["elapsed"]] - t0))
        result
      }
      
      shiny::withProgress(message = progress_message, value = 0, {
      
      seed_val <- if (shiny::is.reactive(seed)) seed() else as.integer(seed)
      
      # Ensure district_sf is in 4326 for JS canvas and downstream ops.
      # make_paint_grid internally reprojects to 3857 for grid building.
      district_sf_value <- safe_make_valid(district_sf())
      if (!identical(sf::st_crs(district_sf_value), sf::st_crs(4326)))
        district_sf_value <- sf::st_transform(district_sf_value, 4326)
      
      # Use full district sf for friction path lookup (urban/rural areas
      # don't have zone/region/district columns; full district sf does).
      friction_sf_for_lookup <- if (!is.null(friction_district_sf)) {
        fdsf <- tryCatch(friction_district_sf(), error = function(e) NULL)
        if (!is.null(fdsf) && nrow(fdsf) > 0) fdsf else district_sf_value
      } else district_sf_value
      friction_dir_value <- if (is.function(friction_dir)) friction_dir() else friction_dir
      friction_path_value <- get_district_friction_path(
        district_sf = friction_sf_for_lookup,
        friction_dir = friction_dir_value,
        friction_lookup_csv = friction_lookup_csv %||%
          file.path(friction_dir_value, "district_friction_index.csv")
      )
      
      # Everything below up to the growing step depends only on the outline,
      # the grid, the rasters, rivers and subdivision lines -- not on the
      # sites or any saved map -- and is the slow part of opening a district
      # (about 35-45 s for Kismayo). Kept on disk for this R session, keyed
      # by those inputs (.scene_cache_*), so reopening a district, or a
      # second user opening it on the same server, skips it.
      subdiv_lines_value <- subdivision_lines_sf()
      river_value <- river()
      base_key <- rlang::hash(list('scene-base-1', sf::st_as_binary(sf::st_geometry(district_sf_value)), grid_n(), grid_spec(),
                                   friction_path_value, unclass(file.info(friction_path_value)[, c('size', 'mtime')]),
                                   if (!is.null(u5_rast)) terra::sources(u5_rast),
                                   if (!is.null(subdiv_lines_value) && nrow(subdiv_lines_value)) sf::st_as_binary(sf::st_geometry(subdiv_lines_value)),
                                   river_value, allow_diagonal))
      base <- .scene_cache_get(base_key)
      if (!is.null(base)) {
        cat('[timing] grid, friction, population: from cache\n')
        shiny::incProgress(amount = 5/8, detail = 'Loading the map grid')
      } else {
        base <- local({
          grid_info <- .t("grid build", {
            make_paint_grid(district_sf = district_sf_value, grid_n = grid_n(), grid_spec = grid_spec())
          })
          is_variable <- !is.null(grid_info$lattice)
          grid_sf_value <- grid_info$grid_sf
          cat(sprintf("[timing] grid cells: %d (grid_n=%d, cellsize~%.0f m)\n",
                      nrow(grid_sf_value), grid_n(),
                      grid_info$max_dim_m / grid_n()))

          neighbors_list_value <- .t("neighbors list", {
            if (is_variable) variable_grid_neighbors(grid_sf_value, grid_info$lattice, allow_diagonal) else
            build_neighbors_list(
              grid_sf        = grid_sf_value,
              allow_diagonal = allow_diagonal,
              ncols_full     = grid_info$ncols_full,
              inside_mask    = grid_info$inside_mask
            )
          })

          cell_friction_raw_value <- .t("friction extract", {
            extract_cell_friction_from_raster(
              grid_sf = grid_sf_value, district_sf = district_sf_value,
              friction_path = friction_path_value
            )
          })

          cell_pop_value <- .t("population extract", {
            extract_cell_population(grid_sf_value, u5_rast)
          })
          barrier_sf_value <- tryCatch(river_barrier(river_value, grid_sf_value), error = function(e) { cat('[river] not used:', conditionMessage(e), '\n'); NULL })
          if (!is.null(barrier_sf_value) && nrow(barrier_sf_value) > 0) {
            barrier_sf_value            <- safe_make_valid(barrier_sf_value)
            barrier_crossing_list_value <- .t("barrier crossing matrix", {
              build_barrier_crossing_matrix(
                grid_sf = grid_sf_value, neighbors_list = neighbors_list_value,
                barrier_lines_sf = barrier_sf_value
              )
            })
          } else {
            barrier_crossing_list_value <- NULL
            cat("[timing] barrier crossing matrix        skipped (no river)\n")
          }

          if (!is.null(subdiv_lines_value) && nrow(subdiv_lines_value) > 0) {
            subdiv_lines_value              <- safe_make_valid(subdiv_lines_value)
            subdivision_crossing_list_value <- .t("subdivision crossing matrix", {
              build_barrier_crossing_matrix(
                grid_sf = grid_sf_value, neighbors_list = neighbors_list_value,
                barrier_lines_sf = subdiv_lines_value
              )
            })
            cat(sprintf("[health_area_gen] subdivision boundary penalty=%.2f | crossing pairs=%d\n",
                        subdivision_boundary_penalty,
                        sum(vapply(subdivision_crossing_list_value, length, integer(1)))))
          } else {
            subdivision_crossing_list_value <- NULL
            cat("[timing] subdivision crossing matrix    skipped (no subdivisions)\n")
          }

          edge_list_value <- .t("edge list", {
            if (is_variable) variable_grid_edge_list(grid_sf_value, grid_info$lattice) else
            build_edge_list(
              grid_sf_value, district_sf_value,
              ncols_full  = grid_info$ncols_full,
              inside_mask = grid_info$inside_mask
            )
          })
          list(grid_info = grid_info, neighbors_list = neighbors_list_value, cell_friction_raw = cell_friction_raw_value,
               cell_pop = cell_pop_value, barrier_crossing_list = barrier_crossing_list_value,
               subdivision_crossing_list = subdivision_crossing_list_value, edge_list = edge_list_value)
        })
        .scene_cache_put(base_key, base)
      }
      grid_info <- base$grid_info; is_variable <- !is.null(grid_info$lattice); grid_sf_value <- grid_info$grid_sf
      neighbors_list_value <- base$neighbors_list; cell_friction_raw_value <- base$cell_friction_raw
      cell_pop_value <- base$cell_pop; barrier_crossing_list_value <- base$barrier_crossing_list
      subdivision_crossing_list_value <- base$subdivision_crossing_list; edge_list_value <- base$edge_list

      # Distance-based friction blending from non-SIA facilities has been
      # removed here (v2) — it was confirmed to be an unintended
      # exploration, not the intended design. cell_friction_raw_value is
      # used as-is from the raster.
      facility_sf_value <- facility_seed_sf()
      
      total_pop        <- sum(cell_pop_value, na.rm = TRUE)
      n_areas          <- if (!is.null(facility_sf_value) && nrow(facility_sf_value) > 0) nrow(facility_sf_value) else n_dfa
      target_pop_value <- if (total_pop > 0 && n_areas > 0) total_pop / n_areas else NULL
      
      cat(sprintf("[health_area_gen] total_pop=%.0f | n_areas=%d | target_pop=%.0f\n",
                  total_pop, n_areas, target_pop_value %||% 0))
      
      shared_pop_args <- list(
        cell_pop = cell_pop_value, target_pop = target_pop_value,
        base_step_friction = base_step_friction,
        pop_saturation_pct = pop_saturation_pct,
        pop_saturation_weight = pop_saturation_weight,
        pop_saturation_max = pop_saturation_max,
        cell_step = if (is_variable) as.numeric(grid_sf_value$size) else NULL
      )

      if (!is.null(facility_sf_value) && nrow(facility_sf_value) > 0) {
        start_info <- .t("BFS propagation (from sites)", {
          do.call(make_start_assignment_from_sites, c(list(
            grid_sf = grid_sf_value, district_sf = district_sf_value,
            site_sf = facility_sf_value,
            neighbors_list = neighbors_list_value,
            cell_friction_raw = cell_friction_raw_value,
            barrier_crossing_list = barrier_crossing_list_value,
            subdivision_crossing_list    = subdivision_crossing_list_value,
            subdivision_boundary_penalty = subdivision_boundary_penalty,
            name_col = facility_name_col,
            starter_rings = 2, tracks = tracks()
          ), shared_pop_args))
        })
      } else {
        start_info <- .t("BFS propagation (random seeds)", {
          do.call(make_start_assignment, c(list(
            grid_sf = grid_sf_value, district_sf = district_sf_value,
            neighbors_list = neighbors_list_value,
            cell_friction_raw = cell_friction_raw_value,
            barrier_crossing_list = barrier_crossing_list_value,
            subdivision_crossing_list    = subdivision_crossing_list_value,
            subdivision_boundary_penalty = subdivision_boundary_penalty,
            n_dfa = n_dfa, seed = seed_val,
            starter_rings = 2
          ), shared_pop_args))
        })
      }
      
      seed_outputs <- build_seed_points_outputs(start_info$seeds_sf)
      grid_sf_value$u5_pop <- cell_pop_value
      
      list(
        district_sf                  = district_sf_value,
        grid_sf                      = grid_sf_value,
        initial_assignments          = as.character(start_info$assignments),
        seed_points_sf               = seed_outputs$seed_points_sf,
        seed_points_df               = seed_outputs$seed_points_df,
        seed_points_list             = seed_outputs$seed_points_list,
        neighbors_list               = neighbors_list_value,
        edge_list                    = edge_list_value,
        max_dim_m                    = grid_info$max_dim_m,
        cell_friction                = friction_to_cost(cell_friction_raw_value),
        cell_friction_raw            = cell_friction_raw_value,
        cumulative_cost              = as.numeric(start_info$cumulative_cost),
        seed_cell_id                 = as.integer(start_info$seed_cell_id),
        barrier_crossing_list        = barrier_crossing_list_value,
        subdivision_crossing_list    = subdivision_crossing_list_value,
        friction_path                = friction_path_value,
        # Drawn from tracks: which cells they decided, and how clear they were
        from_tracks                  = start_info$from_tracks,
        clear_share                  = start_info$clear_share,
        unlinked                     = start_info$unlinked,
        grid_spec                    = grid_info$grid_spec
      )
      })
    })
    
    list(
      scene                 = scene,
      district_sf           = reactive(scene()$district_sf),
      grid_sf               = reactive(scene()$grid_sf),
      initial_assignments   = reactive(scene()$initial_assignments),
      seed_points_sf        = reactive(scene()$seed_points_sf),
      seed_points_df        = reactive(scene()$seed_points_df),
      seed_points_list      = reactive(scene()$seed_points_list),
      neighbors_list        = reactive(scene()$neighbors_list),
      edge_list             = reactive(scene()$edge_list),
      max_dim_m             = reactive(scene()$max_dim_m),
      cell_friction         = reactive(scene()$cell_friction),
      cell_friction_raw     = reactive(scene()$cell_friction_raw),
      cumulative_cost       = reactive(scene()$cumulative_cost),
      seed_cell_id          = reactive(scene()$seed_cell_id),
      barrier_crossing_list        = reactive(scene()$barrier_crossing_list),
      subdivision_crossing_list    = reactive(scene()$subdivision_crossing_list),
      friction_path                = reactive(scene()$friction_path),
      grid_spec                    = reactive(scene()$grid_spec)
    )
  })
}
