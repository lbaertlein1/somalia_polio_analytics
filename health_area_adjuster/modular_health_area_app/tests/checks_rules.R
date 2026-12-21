# Fixed November bugs, publishing rules, and checks waiting for a later stage.
check_fixed_bugs <- function(H) {
  tryok <- function(e) tryCatch(isTRUE(e), error = function(z) FALSE)
  w <- H[H$district_name == 'Waberi', ]; canvas <- read_shape(w$canvas); g <- ha_grid(canvas, NA)
  one <- tryok({ p <- quiet(build_dfa_polygons_from_assignments(g, rep('Only area', nrow(g)), canvas)); nrow(p) == 1 && all(sf::st_is(p, 'MULTIPOLYGON')) })
  pts <- sf::st_sf(facility_name = c('Same name', 'same  name ', 'Other'), geometry = sf::st_geometry(quiet(sf::st_centroid(g[c(5, 50, 100), ]))))
  nm <- tryok({ s <- quiet(normalize_sites(pts, g)); length(unique(tolower(gsub('\\s+', ' ', trimws(s$dfa_name))))) == 3 })
  # team areas: every requested team gets a starting point, even in a tiny health area
  sd <- tryok({ s <- quiet(compute_team_area_seeds(g[1:3, ], NULL, 6)); nrow(s) == 6 && !anyDuplicated(sf::st_as_text(sf::st_geometry(s))) })
  rbind(result('Fixed bug - one health area can cover a district', 'Waberi', one, '', 2L),
        result('Fixed bug - repeated site names stay separate', 'made-up sites', nm, '', 5L),
        result('Fixed bug - every requested team gets a start', 'tiny area', sd, '', 3L)) }

# Which November tracks may be used for drawing (helpers/track_drawing.R): made-up
# rows for each rule, then the real Banadir tracks when they are on this computer.
check_tracks <- function(dir = '../../vaccine_buddy/data/gts_data/pull_1256') {
  source('helpers/track_drawing.R'); days <- TRACK_DAYS[['10']]; R <- function(k, item, ok, v = '') result(paste('Tracks -', k), item, ok, v, 3L)
  h <- data.frame(team = c('A_T1', 'B_FETP_1', 'C_T1'), district = 'D', health_area = c('A', 'B', NA), team_no = 1L)
  p <- data.frame(team = c('A_T1', 'A_T1', 'A_T1', 'B_FETP_1', 'b_fetp_1', 'C_T1', 'Z_T9'), day = as.Date(c('2026-12-02', '2026-12-03', '2026-11-29', rep('2026-11-29', 4))),
                  valid = c(TRUE, TRUE, FALSE, TRUE, TRUE, TRUE, TRUE), lon = 45, lat = 2)
  u <- usable_tracks(p, h, days)
  out <- R('only valid points, Days 1-4, no FETP, matched teams', 'made-up tracks', nrow(u) == 1 && u$team == 'A_T1' && u$day == as.Date('2026-12-02'))
  f <- file.path(dir, 'report_days_1_5_team_data.rds'); if (!file.exists(f)) return(rbind(out, R('real tracks', 'not run: tracks not on this computer', NA)))
  hm <- as.data.frame(readRDS(f)$homes); hm$team <- hm$team_name
  t <- do.call(rbind, lapply(c('2026-12-02', '2026-12-03'), function(d) { a <- readRDS(file.path(dir, sprintf('track_%s.rds', d))); b <- readRDS(file.path(dir, sprintf('raw_track_%s.rds', d)))
    data.frame(team = a$Team_Code, day = as.Date(d), valid = a$id %in% b$id[b$Valid == 1], lon = as.numeric(a$Lon), lat = as.numeric(a$Lat)) }))
  u <- usable_tracks(t, hm, days)
  rbind(out, R('nothing after Day 4', 'Banadir, Days 4 and 5', nrow(u) > 0 && max(u$day) <= as.Date('2026-12-02')), R('no FETP teams', 'Banadir, Days 4 and 5', any(grepl('FETP', t$team)) && !any(grepl('FETP', u$team, ignore.case = TRUE)))) }

# Rivers (helpers/rivers.R) on a made-up 4 x 4 km district with the river down
# the middle: 'West' has a 100 m strip on the east bank, 'East' the rest of it.
check_rivers <- function() {
  source('helpers/rivers.R', local = globalenv()); source('helpers/boundary_engine.R', local = globalenv())
  R <- function(k, ok) result(paste('River -', k), 'made-up district', ok, '', 2L); m <- function(g) sf::st_transform(sf::st_sfc(g, crs = 32638), 4326)
  box <- function(x1, x2) sf::st_polygon(list(rbind(c(x1, 5e5), c(x2, 5e5), c(x2, 504e3), c(x1, 504e3), c(x1, 5e5)))); river <- sf::st_linestring(cbind(502e3, c(499e3, 505e3)))
  x <- sf::st_sf(dfa_name = c('West', 'East'), geometry = m(list(box(5e5, 502100), box(502100, 504e3)))); canvas <- sf::st_sf(geometry = m(list(box(5e5, 504e3))))
  west <- function(cross, x1 = NULL) { y <- x; if (!is.null(x1)) y <- sf::st_sf(dfa_name = x$dfa_name, geometry = m(list(box(5e5, x1), box(x1, 504e3))))
    z <- quiet(clean_boundaries(y, canvas, river = list(lines = m(list(river)), crossings = cross, depth = RIVER_DEPTH_M)))
    list(right = round(sf::st_bbox(sf::st_transform(z[z$dfa_name == 'West', ], 32638))[['xmax']] - 5e5), told = 'West' %in% attr(z, 'report')$river_parts) }
  none <- m(list(sf::st_point(c(502e3, 498e3)))); bridge <- m(list(sf::st_point(c(502e3, 502e3))))
  rbind(R('a strip on the far bank goes to the neighbour there', west(none)$right == 2000), R('kept when there is a bridge', west(bridge)$right == 2100),
        R('ground far past the river is kept and reported', { w <- west(none, 503000); w$right == 3000 && w$told })) }

# Publishing rules, on session-only temporary copies of the tables (needs the
# tunnel). Nothing real is written: every table name is checked to be temporary.
check_publishing <- function() {
  quiet({ library(DBI); library(pool) }); dotenv::load_dot_env('.env'); quiet(source('helpers/mod_db_v2.R'))
  pool <- tryCatch(dbPool(RPostgres::Postgres(), host = 'localhost', port = 15432, dbname = Sys.getenv('DB_NAME'), user = Sys.getenv('DB_USER'),
                          password = Sys.getenv('DB_PASSWORD'), minSize = 1, maxSize = 1, connect_timeout = 10), error = function(e) NULL)
  if (is.null(pool)) return(result('Publishing rules', 'not run: no database tunnel', NA, '', 5L)); on.exit(poolClose(pool))
  q <- function(s) { k <- poolCheckout(pool); on.exit(poolReturn(k)); dbGetQuery(k, s) }; x <- function(s) { k <- poolCheckout(pool); on.exit(poolReturn(k)); dbExecute(k, s) }
  D <- 'Bondere'
  x("CREATE TEMP TABLE campaigns AS SELECT *, TRUE AS team_areas_enabled FROM public.campaigns")
  for (t in c('mapping_versions', 'team_area_versions')) x(sprintf("CREATE TEMP TABLE %s AS SELECT * FROM public.%s WHERE campaign_id = 10 AND district_name = '%s'", t, t, D))
  stopifnot(all(q("SELECT relpersistence::text p FROM pg_class WHERE oid IN ('campaigns'::regclass,'mapping_versions'::regclass,'team_area_versions'::regclass)")$p == 't'))
  alt <- q("SELECT version_id v FROM mapping_versions WHERE NOT is_shared AND archived_at IS NULL ORDER BY version_id DESC LIMIT 1")$v
  tv <- q("SELECT team_version_id v FROM team_area_versions WHERE is_shared LIMIT 1")$v; n <- function() q("SELECT count(*)::int n FROM team_area_versions WHERE is_shared")$n
  fails <- function(e) { r <- NULL; capture.output(r <- tryCatch({ e; FALSE }, error = function(z) TRUE)); r }
  n0 <- n(); R <- function(k, ok) result(paste('Publishing -', k), D, ok, '', 5L); out <- list()
  out[[1]] <- R('health areas can be published while team maps exist', !fails(db_publish_version(pool, alt)))
  x("UPDATE mapping_versions SET is_shared = (version_id <> (SELECT max(version_id) FROM mapping_versions WHERE NOT is_shared)) AND is_shared")
  invisible(capture.output(db_set_campaign_team_areas(pool, 10, FALSE)))
  out[[2]] <- R('team areas off: health areas publish', !fails(db_publish_version(pool, alt)))
  out[[3]] <- R('team areas off: team maps kept', n() == n0)
  out[[4]] <- R('team areas off: team maps cannot publish', fails(db_publish_team_area(pool, tv)))
  k <- NULL; invisible(capture.output(k <- db_set_campaign_team_areas(pool, 10, TRUE)))
  out[[5]] <- R('team areas back on: outdated team maps unpublished', k == n0 && n() == 0)
  do.call(rbind, out) }

# Agreed behaviour that has no code yet. Each becomes a real check in its stage.
PLANNED <- data.frame(stage = c(5, 5, 5, 6, 6), item = c(
  'Health area changes refit, unpublish or keep each team map; one transaction',
  'Publishing lock set per campaign',
  'Changed coordination sites clear old areas, with a warning',
  'PDF maps build for every November district',
  'Vaccine Buddy reads "Team area N"'))
