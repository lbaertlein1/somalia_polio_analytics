# =============================================================================
# gts_sync.R -- copy GTS team GPS into the Vaccine Buddy database. Runs on the
# VM only (cron, every 15 minutes); the app never calls GTS for track points,
# it reads what this script saved (gts_points / gts_days). All fields of track and raw_track are kept in gts_raw.
#
#   Rscript scripts/gts_sync.R            every round in data/gts_grids/rounds.csv
#                                         that is running now
#   Rscript scripts/gts_sync.R 1256       one round, whatever the date
#
# Which days: Somalia local days from 3 days before the round's day 1 to today
# (no later than day 1 + plan days + 14). Today is read on every run; an
# earlier day is read again at most once an hour until a copy taken
# GTS_CACHE_AFTER_H (48 h, R/gts.R) after the day ended is saved -- phones
# upload late -- and is then final and left alone. Every track and raw_track
# row is kept with all its fields (gts_raw), and gts_points is refreshed for the app.
#
# Run from the vaccine_buddy/ folder (it reads .env, R/gts.R and R/vb_db.R).
# Needs R packages DBI, RPostgres, pool, httr2, jsonlite, dplyr, lubridate
# (not the app's spatial packages). Crontab line: scripts/crontab.txt.
# Exits non-zero if any day failed.
# =============================================================================

if (file.exists('.env')) readRenviron('.env')
Sys.setenv(GTS_FETCH = '1')                     # this process reads GTS (R/gts.R .gts_fetch_on())
args <- commandArgs(TRUE)

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a
env_first <- function(keys, default = '') {
  for (k in keys) { v <- Sys.getenv(k); if (nzchar(v)) return(v) }
  default
}
ODK_TZ <- Sys.getenv('ODK_TZ', 'Africa/Mogadishu')
source('R/gts.R'); source('R/vb_db.R')
vb_pool <- vb_connect()
say <- function(...) cat(format(Sys.time(), '%Y-%m-%d %H:%M:%S', tz = ODK_TZ), ' [gts_sync] ', ..., '\n', sep = '')   # Somalia time

rounds <- utils::read.csv(file.path(GTS_GRID_DIR, 'rounds.csv'), stringsAsFactors = FALSE, colClasses = 'character')
rounds <- rounds[nzchar(rounds$day1), ]
today <- as.Date(lubridate::with_tz(Sys.time(), ODK_TZ))
if (length(args)) rounds <- rounds[rounds$tracking_round_id %in% args, ]

failed <- 0
for (i in seq_len(nrow(rounds))) {
  rid <- as.integer(rounds$tracking_round_id[i]); day1 <- as.Date(rounds$day1[i])
  last <- day1 + as.integer(rounds$plan_days[i] %||% 4) + 14
  if (!length(args) && (today < day1 - 3 || today > last)) next          # not running now
  for (d in as.list(seq(day1 - 3, min(today, last), by = 'day'))) {
    st <- vb_gts_day_status(rid, d)
    final_after <- as.POSIXct(format(d + 1), tz = ODK_TZ) + GTS_CACHE_AFTER_H * 3600
    if (!is.null(st) && st$pulled_at >= final_after) next                 # final copy already saved
    # today: every run; earlier days still within 48 h: at most once an hour
    if (d < today && !is.null(st) && difftime(Sys.time(), st$pulled_at, units = 'mins') < 60) next
    t0 <- Sys.time()
    n <- tryCatch(NROW(.gts_day(rid, d, force = TRUE, raw = TRUE)),   # track + raw_track, all fields (gts_raw)
                  error = function(e) { say('round ', rid, ' ', format(d), ' FAILED: ', conditionMessage(e)); NA })
    if (is.na(n)) { failed <- failed + 1; next }
    say('round ', rid, ' ', format(d), ': ', n, ' points saved (', round(as.numeric(difftime(Sys.time(), t0, units = 'secs'))), ' s)',
        if (Sys.time() >= final_after) ' -- final' else '')
  }
}
pool::poolClose(vb_pool)
if (failed) quit(status = 1)
