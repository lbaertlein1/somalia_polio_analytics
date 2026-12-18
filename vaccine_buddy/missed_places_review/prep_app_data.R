# =============================================================================
# prep_app_data.R -- data bundle for the Missed places review app
#
# Builds missed_places_review/app_data.rds:
#   places     the review blocks (make_review_blocks.R: mop-up target areas
#              joined into blocks of <= 500 U5) -- the missed places to review
#   cells      the round's GTS targeted-area grid (data/gts_grids/, rounds.csv),
#              for painting new missed places onto the map
#   health_areas, districts   the cleaned health areas uploaded to GTS (HA_ZIP),
#              districts dissolved from them
#   tracks     GTS valid team routes, all days of the round so far: lines
#              (simplified segments, each with its bounding box) and points (lon, lat, team,
#              time) -- from the GTS points the VM saves in the database
#
# Run from vaccine_buddy/ (needs R/00_config.R, R/gts.R, .env; DB tunnel on
# localhost:15432 from this PC):
#   Rscript missed_places_review/prep_app_data.R [<review_blocks zip> [<campaign_id>]]
# Default blocks: data/gts_data/mopup_2026-12-03/review_blocks_2026-12-03.zip;
# default campaign: the one in rounds.csv with the latest day 1.
# Re-run to bring the tracks up to date, then redeploy.
# =============================================================================

suppressPackageStartupMessages({ library(sf); library(dplyr) })
sf_use_s2(FALSE)
if (!file.exists('R/gts.R')) stop('Run from vaccine_buddy/.')
source('R/00_config.R'); source('R/gts.R')
local({ was <- Sys.getenv(); dotenv::load_dot_env('.env'); set <- was[nzchar(was)]; do.call(Sys.setenv, as.list(set)) })   # already-set variables (e.g. the tunnel) win

args <- commandArgs(trailingOnly = TRUE)
blocks_zip <- if (length(args) >= 1) args[1] else 'data/gts_data/mopup_2026-12-03/review_blocks_2026-12-03.zip'
rounds <- utils::read.csv(file.path(GTS_GRID_DIR, 'rounds.csv'), colClasses = 'character')
campaign_id <- if (length(args) >= 2) args[2] else rounds$campaign_id[which.max(as.Date(rounds$day1))]
r <- gts_round_for(campaign_id)
if (is.null(r)) stop('Campaign ', campaign_id, ' is not in ', file.path(GTS_GRID_DIR, 'rounds.csv'), '.')
cat('Campaign', campaign_id, '- GTS round', r$round_id, '- grid', basename(r$grid_file), '- blocks', basename(blocks_zip), '\n')

# --- Places: the review blocks ----------------------------------------------------
pl <- st_read(paste0('/vsizip/', blocks_zip), quiet = TRUE) |> st_zm() |> st_transform(4326)
pt <- st_coordinates(suppressWarnings(st_point_on_surface(st_geometry(pl))))
places <- st_sf(place_id = pl$block_id, district = pl$district, ha_names = pl$ha_names, n_tas = as.integer(pl$n_tas),
                u5 = as.numeric(pl$u5), lon = pt[, 1], lat = pt[, 2], geometry = st_geometry(pl))

HA_ZIP <- 'data/gts_data/banadir_health_areas_2026-11-20_cleaned.zip'   # health areas as uploaded to GTS

# --- Grid cells and outlines --------------------------------------------------------
g <- gts_grid(r$grid_file)
cells <- st_sf(tgt_id = as.character(g$tgt_id), district = g$district, health_area = g$health_area,
               team_area = ifelse(g$team_area == g$health_area, NA_character_, g$team_area),
               cell_no = g$cell_no, u5_pop = round(g$u5_pop, 1), lon = g$lon, lat = g$lat, geometry = st_geometry(g))
utm <- 32600 + floor((mean(cells$lon) + 180) / 6) + 1   # UTM zone, northern hemisphere (Somalia)
# Outlines: the cleaned health areas uploaded to GTS; districts dissolved from them
ha <- st_read(paste0('/vsizip/', HA_ZIP), quiet = TRUE) |> st_zm() |> st_make_valid()
ha <- st_sf(district = ha$district, health_area = ha$ha_name, geometry = st_geometry(ha)) |> st_transform(4326)
districts <- st_transform(ha, utm) |> st_buffer(2) |> group_by(district) |> summarise(.groups = 'drop') |>
  st_buffer(-2) |> st_simplify(dTolerance = 5) |> st_make_valid() |> st_transform(4326)

# --- Tracks: valid GTS points (as Vaccine Buddy's maps: GTS Valid, accuracy
# <= max_accuracy_m, ignored teams left out), joined into lines per phone
# where consecutive points are <= max_gap_min and <= max_link_m apart -------------
con <- DBI::dbConnect(RPostgres::Postgres(), host = env_first(c('VB_DB_HOST', 'DB_HOST')),
                      port = as.integer(env_first(c('VB_DB_PORT', 'DB_PORT'), '5432')), dbname = env_first('VB_DB_NAME', 'vaccine_buddy'),
                      user = env_first(c('VB_DB_USER', 'DB_USER')), password = env_first(c('VB_DB_PASSWORD', 'DB_PASSWORD')),
                      sslmode = env_first(c('VB_DB_SSL', 'DB_SSL'), 'require'))
P <- DEFAULT_PARAMS
pts <- DBI::dbGetQuery(con,
  "SELECT p.device_id, p.team_name, p.ts, p.lon, p.lat
     FROM gts_points p LEFT JOIN team_roles r ON r.campaign_id = $2 AND r.team_name = p.team_name
    WHERE p.round_id = $1 AND p.valid AND p.lon IS NOT NULL AND p.lat IS NOT NULL
      AND (p.accuracy_m IS NULL OR p.accuracy_m <= $3)
      AND CASE WHEN r.role IN ('area', 'no_area') THEN TRUE WHEN r.role = 'ignore' THEN FALSE
               ELSE coalesce(p.team_name, '') NOT ILIKE $4 END
    ORDER BY p.device_id, p.ts", list(r$round_id, as.integer(campaign_id), P$max_accuracy_m, paste0('%', IGNORE_TEAMS_DEFAULT, '%')))
DBI::dbDisconnect(con)
cat(nrow(pts), 'valid points,', length(unique(pts$device_id)), 'phones,',
    format(min(pts$ts), '%d %b'), 'to', format(max(pts$ts), '%d %b %H:%M', tz = ODK_TZ), '\n')

xy <- sf_project(st_crs(4326), st_crs(utm), cbind(pts$lon, pts$lat))   # metres, for steps
n <- nrow(pts)
same <- c(FALSE, pts$device_id[-1] == pts$device_id[-n])
step_m <- c(NA, sqrt(diff(xy[, 1])^2 + diff(xy[, 2])^2))
gap_min <- c(NA, as.numeric(diff(pts$ts), units = 'mins'))
seg <- cumsum(!same | gap_min > P$max_gap_min | step_m > P$max_link_m)
keep <- seg %in% seg[duplicated(seg)]   # segments of 2+ points
lines <- sfheaders::sf_linestring(data.frame(seg = seg[keep], x = xy[keep, 1], y = xy[keep, 2]), x = 'x', y = 'y', linestring_id = 'seg')
lines <- st_set_crs(lines, utm) |> st_simplify(dTolerance = 3)
lines$team_name <- pts$team_name[match(lines$seg, seg)]
lines <- st_transform(lines, 4326)
# each segment's bounding box, so the app picks what's on screen without geometry work
bb <- vapply(st_geometry(lines), function(g) as.numeric(st_bbox(g)), numeric(4))
lines$xmin <- bb[1, ]; lines$ymin <- bb[2, ]; lines$xmax <- bb[3, ]; lines$ymax <- bb[4, ]
cat(nrow(lines), 'track segments,', nrow(st_coordinates(lines)), 'vertices after simplifying
')

track_pts <- data.frame(lon = round(pts$lon, 6), lat = round(pts$lat, 6), team = pts$team_name, ts = pts$ts)

dat <- list(campaign_id = as.integer(campaign_id), round_id = r$round_id, grid_file = basename(r$grid_file),
            blocks_file = basename(blocks_zip), built = format(Sys.time(), '%Y-%m-%d %H:%M'),
            tracks_to = max(pts$ts), places = places, cells = cells, health_areas = ha, districts = districts,
            track_lines = lines, track_points = track_pts)
out <- 'missed_places_review/app_data.rds'
saveRDS(dat, out)
cat(sprintf('Saved %s: %d places, %d cells, %d health areas, %d districts, tracks (%.1f MB)\n', out, nrow(places), nrow(cells),
            nrow(ha), nrow(districts), file.size(out) / 1e6))
