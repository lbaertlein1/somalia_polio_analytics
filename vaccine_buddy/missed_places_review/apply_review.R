# =============================================================================
# apply_review.R -- download the Missed places review results and drop the
# mop-up target areas reviewers marked as not missed
#
# Run from vaccine_buddy/ (DB tunnel on localhost:15432 from this PC):
#   Rscript missed_places_review/apply_review.R
# Writes to data/gts_data/mopup_2026-12-03/review_results_<today>/:
#   marks, log, comments, added places (csv; added places also as .gpkg),
#   block_review.csv (every block with its latest mark),
#   mopup_target_areas_2026-12-03_reviewed.zip (TA shapefile; TAs whose block
#   is marked Team Likely Visited, No Under 5 Population or Inaccessible dropped;
#   Truly Missed and unreviewed kept), dropped_target_areas.csv
# =============================================================================
suppressPackageStartupMessages({ library(sf); library(dplyr) })
sf_use_s2(FALSE)
local({ was <- Sys.getenv(); dotenv::load_dot_env('.env'); set <- was[nzchar(was)]; do.call(Sys.setenv, as.list(set)) })
DIR <- 'data/gts_data/mopup_2026-12-03'
TA_ZIP <- file.path(DIR, 'mopup_target_areas_2026-12-03.zip')
DROP <- c('team_visited', 'no_u5', 'inaccessible')
LABEL <- c(truly_missed = 'Truly Missed', team_visited = 'Team Likely Visited',
           no_u5 = 'No Under 5 Population', inaccessible = 'Inaccessible')
out <- file.path(DIR, paste0('review_results_', format(Sys.Date(), '%Y-%m-%d')))
dir.create(out, showWarnings = FALSE)

round_id <- readRDS('missed_places_review/app_data.rds')$round_id
e <- function(v) Sys.getenv(v)
con <- DBI::dbConnect(RPostgres::Postgres(), host = e('VB_DB_HOST'), port = as.integer(e('VB_DB_PORT')),
                      dbname = e('VB_DB_NAME'), user = e('VB_DB_USER'), password = e('VB_DB_PASSWORD'),
                      sslmode = if (nzchar(e('VB_DB_SSL'))) e('VB_DB_SSL') else 'require')
q <- function(sql) DBI::dbGetQuery(con, sql, list(round_id))
marks    <- q('SELECT * FROM mp_marks WHERE round_id = $1 ORDER BY place_id')
log      <- q('SELECT * FROM mp_log WHERE round_id = $1 ORDER BY log_id')
comments <- q('SELECT * FROM mp_comments WHERE round_id = $1 ORDER BY comment_id')
added    <- q('SELECT * FROM mp_added WHERE round_id = $1 ORDER BY added_id')
DBI::dbDisconnect(con)
for (nm in c('marks', 'log', 'comments', 'added'))
  utils::write.csv(get(nm), file.path(out, paste0('review_', nm, '.csv')), row.names = FALSE, na = '')
live <- added[is.na(added$removed_at) & !is.na(added$geom), ]
if (nrow(live)) {
  ag <- st_as_sf(live, wkt = 'geom', crs = 4326)
  ag$place_id <- paste0('ADD-', ag$added_id)
  ag$mark <- marks$mark[match(ag$place_id, marks$place_id)]
  st_write(ag, file.path(out, 'review_added_places.gpkg'), delete_dsn = TRUE, quiet = TRUE)
}

# Blocks and their latest marks
map <- utils::read.csv(file.path(DIR, 'review_blocks_2026-12-03.csv'), colClasses = 'character')
blocks <- st_drop_geometry(st_read(paste0('/vsizip/', file.path(DIR, 'review_blocks_2026-12-03.zip')), quiet = TRUE))
blocks$mark <- marks$mark[match(blocks$block_id, marks$place_id)]
blocks$mark_label <- ifelse(is.na(blocks$mark), 'Not reviewed', LABEL[blocks$mark])
blocks$marked_by <- marks$marked_by[match(blocks$block_id, marks$place_id)]
blocks$marked_at <- format(marks$marked_at[match(blocks$block_id, marks$place_id)], '%Y-%m-%d %H:%M')
nc <- table(comments$place_id)
blocks$n_comments <- as.integer(ifelse(blocks$block_id %in% names(nc), nc[blocks$block_id], 0))
utils::write.csv(blocks, file.path(out, 'block_review.csv'), row.names = FALSE, na = '')

# Target areas: drop those in blocks marked not missed
ta <- st_read(paste0('/vsizip/', TA_ZIP), quiet = TRUE)
ta_block <- map$block_id[match(ta$tgt_id, map$tgt_id)]
if (anyNA(ta_block)) stop(sum(is.na(ta_block)), ' target areas have no block.')
ta_mark <- blocks$mark[match(ta_block, blocks$block_id)]
drop <- !is.na(ta_mark) & ta_mark %in% DROP
dropped <- data.frame(st_drop_geometry(ta[drop, c('tgt_id', 'district', 'ha_name')]), block_id = ta_block[drop],
                      mark = LABEL[ta_mark[drop]], row.names = NULL)
utils::write.csv(dropped, file.path(out, 'dropped_target_areas.csv'), row.names = FALSE)
kept <- ta[!drop, ]
nm <- 'mopup_target_areas_2026-12-03_reviewed'
tmp <- file.path(tempdir(), nm); dir.create(tmp, showWarnings = FALSE)
st_write(kept, file.path(tmp, paste0(nm, '.shp')), quiet = TRUE, layer_options = 'ENCODING=UTF-8')
zf <- normalizePath(file.path(out, paste0(nm, '.zip')), mustWork = FALSE); unlink(zf)
zip::zip(zf, list.files(tmp, full.names = TRUE), mode = 'cherry-pick'); unlink(tmp, recursive = TRUE)

cat('Marks:', nrow(marks), ' log rows:', nrow(log), ' comments:', nrow(comments), ' added places:', nrow(live),
    '(', sum(!is.na(added$removed_at)), 'removed )\n')
print(table(blocks$mark_label, useNA = 'ifany'))
u5col <- intersect(c('place_u5', 'est_pop'), names(ta))
cat('\nTarget areas:', nrow(ta), '->', nrow(kept), 'kept,', sum(drop), 'dropped\n')
print(st_drop_geometry(ta) |> mutate(drp = drop) |> group_by(district) |>
        summarise(tas = n(), dropped = sum(drp), kept = tas - dropped, u5_dropped = round(sum(est_pop[drp])),
                  u5_kept = round(sum(est_pop[!drp])), .groups = 'drop'), n = 50)
cat('Wrote', out, '\n')
