# Save everything GTS has for some days of a round into the Vaccine Buddy
# database (gts_raw: track, raw_track and the Vaccine Buddy forms, all
# fields; gts_points refreshed too). Prints progress as it goes.
#
#   Rscript scripts/gts_archive.R <round_id> <first day> [<last day>]
#   e.g. Rscript scripts/gts_archive.R 1256 2026-11-27 2026-11-29
#
# Run from the app folder. Uses the database settings in .env.

args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 2) stop('usage: gts_archive.R <round_id> <first day> [<last day>]')
source('global.R')
if (is.null(vb_pool)) stop('No Vaccine Buddy database connection.')
days <- seq(as.Date(args[2]), as.Date(if (length(args) > 2) args[3] else args[2]), by = 'day')
for (d in seq_along(days)) gts_archive_day(as.integer(args[1]), days[d])
print(DBI::dbGetQuery(vb_pool, 'SELECT source, COUNT(*) AS n, MIN(ts) AS first, MAX(ts) AS last FROM gts_raw WHERE round_id = $1 GROUP BY 1',
                      list(as.integer(args[1]))))
print(DBI::dbGetQuery(vb_pool, "SELECT pg_size_pretty(pg_total_relation_size('gts_raw')) AS gts_raw_size,
                                       pg_size_pretty(pg_database_size(current_database())) AS db_size"))
