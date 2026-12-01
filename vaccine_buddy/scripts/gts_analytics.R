# =============================================================================
# gts_analytics.R -- compute the Analytics tab's team checks on the VM and save
# them in the database (gts_analytics), so the app only loads them instead of
# computing them (~4 min) when the tab opens. Run by cron after each GTS sync
# (scripts/crontab.txt: gts_sync.R && gts_analytics.R).
#
#   Rscript scripts/gts_analytics.R          every campaign in rounds.csv whose
#                                            round is running now
#   Rscript scripts/gts_analytics.R 10       one campaign, whatever the date
#
# Same calculation and inputs as the app (R/ui_analytics.R load_data()): the
# round's saved GPS (gts_points, day 1 to today), the GTS grid
# (data/gts_grids/<grid_file>), the campaign's published health / team areas
# (adjuster database) and the team roles set on the Admin page.
#
# Run from the vaccine_buddy/ folder. Needs, besides the GTS sync's packages:
# sf, terra, lwgeom, memoise, cachem, blob. Exits non-zero if a campaign failed.
# =============================================================================

if (file.exists('.env')) readRenviron('.env')
args <- commandArgs(TRUE)
suppressPackageStartupMessages({ library(sf); library(dplyr) })
for (f in c('R/00_config.R', 'R/odk.R', 'R/clean.R', 'R/gts.R', 'R/vb_db.R', 'R/adjuster_data.R', 'R/analysis.R', 'R/team_analytics.R', 'R/messages.R'))
  source(f)
say <- function(...) cat(format(Sys.time(), '%Y-%m-%d %H:%M:%S', tz = ODK_TZ), ' [gts_analytics] ', ..., '\n', sep = '')
vb_pool <- vb_connect(); adj_pool <- adj_connect()

rounds <- utils::read.csv(file.path(GTS_GRID_DIR, 'rounds.csv'), stringsAsFactors = FALSE, colClasses = 'character')
rounds <- rounds[nzchar(rounds$day1), ]
today <- as.Date(lubridate::with_tz(Sys.time(), ODK_TZ))
if (length(args)) rounds <- rounds[rounds$campaign_id %in% args, ]

failed <- 0
for (i in seq_len(nrow(rounds))) {
  cid <- as.integer(rounds$campaign_id[i]); g <- gts_round_for(cid)
  last <- g$day1 + g$plan_days + 14
  if (!length(args) && (today < g$day1 - 3 || today > last)) next       # not running now
  t0 <- Sys.time()
  ok <- tryCatch({
    to <- min(today, last)
    pts <- gts_points(g$round_id, g$day1, to)
    if (nrow(pts) == 0) stop('no team GPS saved yet')
    roles <- team_roles(pts$team_name, tryCatch(vb_get_team_roles(cid), error = function(e) NULL))
    R <- ta_round(pts, gts_grid(g$grid_file), adj_load_campaign(cid), g$day1, g$plan_days, roles,
                  team_counts = tryCatch(vb_get_team_counts(cid), error = function(e) NULL))
    R$to <- to; R$campaign_id <- cid
    R$read_at <- lubridate::with_tz(vb_gts_last_pull(g$round_id), ODK_TZ)   # when the VM last copied GTS
    vb_save_analytics(cid, g$round_id, to, R)
    TRUE
  }, error = function(e) { say('campaign ', cid, ' FAILED: ', conditionMessage(e)); FALSE })
  if (!ok) { failed <- failed + 1; next }
  say('campaign ', cid, ' (round ', g$round_id, '): saved, GPS to ', format(to), ' (',
      round(as.numeric(difftime(Sys.time(), t0, units = 'secs'))), ' s)')
}
pool::poolClose(vb_pool); pool::poolClose(adj_pool)
if (failed) quit(status = 1)
