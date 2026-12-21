# Stores a campaign's team tracks in the campaign_tracks table on the VM, for
# "Where teams went" drawing (helpers/track_drawing.R). Run once per campaign,
# from the app folder, with the database tunnel open:
#   Rscript scripts/store_campaign_tracks.R <campaign_id> <folder with the pull>
# Only what drawing needs is stored: valid points on TRACK_DAYS, from teams with
# a known health area, no FETP monitors, no device or user names.
# Safe to run again: it replaces that campaign's tracks in one transaction.
suppressMessages({ library(DBI); library(dotenv) })
args <- commandArgs(TRUE); campaign <- as.integer(args[1]); dir <- args[2]
source('helpers/track_drawing.R'); load_dot_env('.env')
days <- TRACK_DAYS[[as.character(campaign)]]; if (is.null(days)) stop('Add the days to use to TRACK_DAYS in helpers/track_drawing.R first')

homes <- as.data.frame(readRDS(file.path(dir, 'report_days_1_5_team_data.rds'))$homes)
homes$team <- homes$team_name; homes <- homes[homes$role == 'area', ]
points <- do.call(rbind, lapply(as.character(days), function(d) {
  a <- readRDS(file.path(dir, sprintf('track_%s.rds', d))); r <- readRDS(file.path(dir, sprintf('raw_track_%s.rds', d)))
  data.frame(team = a$Team_Code, day = as.Date(d), valid = a$id %in% r$id[r$Valid == 1], lon = as.numeric(a$Lon), lat = as.numeric(a$Lat), at = a$GPS_Timestamp_UTC) }))
u <- usable_tracks(points, homes, days); u <- u[!duplicated(u[c('team', 'at', 'lon', 'lat')]), ]
x <- data.frame(campaign_id = campaign, district_name = u$district, health_area_name = u$health_area, team_no = as.integer(u$team_no), track_day = u$day, lon = u$lon, lat = u$lat)

if (!length(homes$team)) stop('No team list in this folder')
con <- dbConnect(RPostgres::Postgres(), host = 'localhost', port = as.integer(Sys.getenv('BUILD_DB_PORT', '15432')), dbname = Sys.getenv('DB_NAME'), user = Sys.getenv('DB_USER'), password = Sys.getenv('DB_PASSWORD'))
dbWithTransaction(con, {
  dbExecute(con, 'CREATE TABLE IF NOT EXISTS campaign_tracks (
    campaign_id integer NOT NULL, district_name text NOT NULL, health_area_name text NOT NULL,
    team_no integer, track_day date NOT NULL, lon double precision NOT NULL, lat double precision NOT NULL)')
  dbExecute(con, 'CREATE INDEX IF NOT EXISTS campaign_tracks_place ON campaign_tracks (district_name, health_area_name)')
  dbExecute(con, 'DELETE FROM campaign_tracks WHERE campaign_id = $1', list(campaign))
  dbAppendTable(con, 'campaign_tracks', x, copy = TRUE)
})
r <- dbGetQuery(con, 'SELECT count(*)::int points, count(DISTINCT district_name)::int districts, count(DISTINCT (district_name, health_area_name))::int health_areas, min(track_day)::text AS first_day, max(track_day)::text AS last_day, pg_size_pretty(pg_total_relation_size(\'campaign_tracks\')) size FROM campaign_tracks WHERE campaign_id = $1', list(campaign))
stopifnot(r$points == nrow(x)); print(r); dbDisconnect(con)
