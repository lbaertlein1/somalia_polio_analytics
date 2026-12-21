# Copies the November 2026 district maps (campaign 10) from the database into
# tests/data/ for the tests. Read-only: the session refuses any write.
# Needs the SSH tunnel (localhost:15432) and .env. Run from the app folder:
#   Rscript tests/fetch_data.R            # everything
#   Rscript tests/fetch_data.R teams 0 4  # one part (see `parts`), quarter 0 of 4
# tests/data/ is git-ignored (this repository is public) -- never commit it.
suppressMessages({ library(DBI); library(dotenv) })
load_dot_env('.env')
CAMPAIGN <- 10L
OUT <- 'tests/data'; dir.create(OUT, showWarnings = FALSE)
arg <- commandArgs(TRUE)
part <- if (length(arg)) arg[1] else c('health_areas', 'teams', 'drafts', 'outlines')
slice <- if (length(arg) == 3) as.integer(arg[2:3]) else c(0L, 1L)

con <- dbConnect(RPostgres::Postgres(), host = 'localhost', port = 15432, dbname = Sys.getenv('DB_NAME'),
                 user = Sys.getenv('DB_USER'), password = Sys.getenv('DB_PASSWORD'), connect_timeout = 10)
invisible(dbExecute(con, 'SET default_transaction_read_only = on'))
stopifnot(dbGetQuery(con, 'SHOW default_transaction_read_only')[[1]] == 'on')

# Selected coordination sites only (name + point), from both facility layers.
sites <- "(SELECT jsonb_agg(jsonb_build_object('name', f->'properties'->>'facility_name', 'xy', f->'geometry'->'coordinates'))
           FROM (SELECT jsonb_array_elements(COALESCE(odk_sf->'features', '[]') || COALESCE(app_sf->'features', '[]')) f) s
           WHERE f->'properties'->>'polio_sia_coordination_site' = 'Yes')::text AS sites"
# One outline per version (the refined one, which is what the app shows);
# two_outlines_differ records whether the app's two copies disagree.
ha_sql <- function(where) sprintf("SELECT version_id, district_name, is_shared, last_updated_at, dfa_names::text, team_targets::text,
    paint_grid_spec::text, current_assignments::text, dfa_worldpop_pop::text, scope_target_pop, scope_worldpop_pop, health_area_ids::text,
    COALESCE(smoothed_dfa_sf, saved_dfa_sf)::text AS outline,
    (smoothed_dfa_sf IS NOT NULL AND smoothed_dfa_sf IS DISTINCT FROM saved_dfa_sf) AS two_outlines_differ, %s
  FROM mapping_versions WHERE campaign_id = %d AND archived_at IS NULL AND %s AND version_id %% %d = %d ORDER BY version_id", sites, CAMPAIGN, where, slice[2], slice[1])
sql <- list(
  health_areas = ha_sql('is_shared'),
  # Drafts as the app saved them, from the two districts where Refine left overlaps
  drafts = ha_sql("NOT is_shared AND saved_dfa_sf IS NOT NULL AND district_name IN ('Belet Weyne', 'Danyile')"),
  teams = sprintf("SELECT team_version_id, district_name, health_area_name, health_area_id, based_on_health_area_version_id, team_names::text, team_ids::text,
      team_worldpop_pop::text, paint_grid_spec::text, current_team_assignments::text, COALESCE(smoothed_team_sf, saved_team_sf)::text AS outline,
      (smoothed_team_sf IS NOT NULL AND smoothed_team_sf IS DISTINCT FROM saved_team_sf) AS two_outlines_differ
    FROM team_area_versions WHERE campaign_id = %d AND is_shared AND archived_at IS NULL AND team_version_id %% %d = %d ORDER BY team_version_id", CAMPAIGN, slice[2], slice[1]))
for (p in part) {
  if (p == 'outlines') suppressWarnings(suppressMessages({
    # The area each map has to fill, as the app works it out: the saved In
    # Scope area, or the whole district when no scope was saved.
    s <- dbGetQuery(con, sprintf("SELECT version_id, district_name, scope_saved_dfa_sf::text AS scope FROM mapping_versions
      WHERE campaign_id = %d AND archived_at IS NULL AND (is_shared OR (saved_dfa_sf IS NOT NULL AND district_name IN ('Belet Weyne', 'Danyile')))", CAMPAIGN))
    set <- dbGetQuery(con, sprintf('SELECT boundary_set FROM campaigns WHERE campaign_id = %d', CAMPAIGN))[[1]]
    suppressMessages({ library(sf); library(dplyr) }); invisible(suppressMessages(sf_use_s2(FALSE))); source('helpers/app_helpers.R')
    shp <- st_transform(readRDS(file.path('data/boundary_sets', set, 'districts_shp.Rds')), 4326)
    s$canvas <- vapply(seq_len(nrow(s)), function(i) {
      g <- NULL
      if (!is.na(s$scope[i])) { g <- geojsonsf::geojson_sf(s$scope[i]); g <- g[g$dfa_name == 'In Scope', ]; if (!nrow(g) || all(st_is_empty(g))) g <- NULL }
      if (is.null(g)) g <- shp[shp$district_name == s$district_name[i], ]
      g <- suppressWarnings(suppressMessages(st_collection_extract(safe_make_valid(st_sf(geometry = st_union(safe_make_valid(g)))), 'POLYGON')))
      as.character(geojsonsf::sf_geojson(st_sf(geometry = st_union(g)), digits = 9)) }, '')
    s$scope <- !is.na(s$scope); saveRDS(s, file.path(OUT, 'outlines.rds')); cat(sprintf('outlines: %d (%d with a saved scope)\n', nrow(s), sum(s$scope)))
  }))
  if (p == 'outlines') next
  t0 <- Sys.time(); d <- dbGetQuery(con, sql[[p]])
  f <- file.path(OUT, paste0(p, if (slice[2] > 1) paste0('_', slice[1]), '.rds')); saveRDS(d, f)
  cat(sprintf('%s: %d rows, %.0f s\n', f, nrow(d), as.numeric(Sys.time() - t0, units = 'secs')))
}
dbDisconnect(con)
