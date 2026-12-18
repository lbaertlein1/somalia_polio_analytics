# =============================================================================
# gts_mopup_compare.R -- compare the mop-up target areas (gts_mopup_target_areas.R)
# with the targeted areas GTS counts as missed in the round.
#
#   Rscript scripts/gts_mopup_compare.R [<round_id> [<mop-up date>]]
#
# Each GTS cell is missed by GTS and/or by our method (our missed 50 m cells
# cover >= OURS_PCT of it). GTS missed = a cell of the round's grid with fewer than 2 valid track points
# tagged with its Targeted_Area_ID, all days so far (the rule in R/gts.R,
# gts_find_missed).
#
# OUTPUT  data/gts_data/mopup_<date>/
#   compare_gts_<date>.csv    one row per district
#   compare_gts_<date>.gpkg   gts_cells (with category), our_missed_cells
# =============================================================================
suppressPackageStartupMessages({ library(sf); library(data.table) })
sf_use_s2(FALSE)
args     <- commandArgs(trailingOnly = TRUE)
ROUND_ID <- if (length(args) >= 1) as.integer(args[1]) else 1256L
DAY      <- if (length(args) >= 2) args[2] else format(Sys.Date())
UTM      <- 32638
MIN_PTS  <- 2L
dir      <- file.path('data', 'gts_data', paste0('mopup_', DAY))
say <- function(...) { cat(format(Sys.time(), '%H:%M:%S '), ..., '\n', sep = ''); flush.console() }

# grid of the round
rounds <- read.csv('data/gts_grids/rounds.csv', stringsAsFactors = FALSE)
grid <- st_read(paste0('/vsizip/data/gts_grids/', rounds$grid_file[rounds$tracking_round_id == ROUND_ID][1]), quiet = TRUE)
grid <- st_make_valid(st_transform(st_zm(grid), UTM))[, c('tgt_id', 'tgt_name', 'district', 'ha_name', 'est_pop')]

# GTS visited / missed
pull <- file.path('data', 'gts_data', sprintf('pull_%d', ROUND_ID))
days <- sub('^track_(.*)[.]rds$', '\\1', list.files(pull, '^track_[0-9]{4}-[0-9]{2}-[0-9]{2}[.]rds$'))
tr <- rbindlist(lapply(days, function(d) {
  t <- readRDS(file.path(pull, sprintf('track_%s.rds', d))); w <- readRDS(file.path(pull, sprintf('raw_track_%s.rds', d)))
  if (!NROW(t) || !NROW(w)) return(NULL)
  as.data.table(t)[id %in% w$id[as.integer(w$Valid) %in% 1L], .(id, tgt = Targeted_Area_ID)]
}))
tr <- tr[!duplicated(id) & !is.na(tgt) & tgt != '']
npts <- tr[, .N, by = tgt]
grid$gts_pts <- npts$N[match(grid$tgt_id, npts$tgt)]; grid$gts_pts[is.na(grid$gts_pts)] <- 0L
gm <- grid[grid$gts_pts < MIN_PTS, ]
say(nrow(gm), ' of ', nrow(grid), ' GTS cells missed (< ', MIN_PTS, ' valid points)')

# mop-up target areas
ta <- st_transform(st_read(file.path(dir, sprintf('mopup_%s.gpkg', DAY)), 'target_areas', quiet = TRUE), UTM)

# each GTS cell: missed by GTS (< MIN_PTS valid points) and/or by our method
# (our missed cells -- the mop-up target areas -- cover >= OURS_PCT of it)
OURS_PCT <- 10
ours_u <- st_union(ta)
gi <- suppressWarnings(st_collection_extract(st_intersection(grid[, 'tgt_id'], ours_u), 'POLYGON'))
grid$pct_ours <- 0
if (nrow(gi)) { a <- tapply(as.numeric(st_area(gi)), gi$tgt_id, sum); i <- match(names(a), grid$tgt_id); grid$pct_ours[i] <- round(100 * a / as.numeric(st_area(grid[i, ]))) }
grid$gts_missed  <- grid$gts_pts < MIN_PTS
grid$ours_missed <- grid$pct_ours >= OURS_PCT
grid$category <- ifelse(grid$gts_missed & grid$ours_missed, 'both missed',
                 ifelse(grid$gts_missed, 'GTS only', ifelse(grid$ours_missed, 'ours only', 'neither')))
print(table(grid$category))

# summary by district
d <- as.data.table(st_drop_geometry(grid))
sm <- d[, .(gts_cells = .N, u5 = round(sum(est_pop)),
            gts_missed_cells = sum(gts_missed), gts_missed_u5 = round(sum(est_pop[gts_missed])),
            ours_missed_cells = sum(ours_missed), ours_missed_u5 = round(sum(est_pop[ours_missed])),
            both_cells = sum(category == 'both missed'), both_u5 = round(sum(est_pop[category == 'both missed'])),
            gts_only_cells = sum(category == 'GTS only'), gts_only_u5 = round(sum(est_pop[category == 'GTS only'])),
            ours_only_cells = sum(category == 'ours only'), ours_only_u5 = round(sum(est_pop[category == 'ours only']))), by = district]
tm <- as.data.table(st_drop_geometry(ta))[, .(mopup_areas = .N, mopup_missed_u5 = round(sum(est_pop))), by = district]
sm <- merge(sm, tm, by = 'district', all.x = TRUE)
for (c in names(sm)[-1]) set(sm, which(is.na(sm[[c]])), c, 0)
sm <- rbind(sm[order(district)], sm[, lapply(.SD, sum), .SDcols = -1][, district := 'TOTAL'], use.names = TRUE)
sm[, pct_gts_missed_also_ours := round(100 * both_cells / pmax(gts_missed_cells, 1))]
sm[, pct_ours_also_gts_missed := round(100 * both_cells / pmax(ours_missed_cells, 1))]
print(sm)
fwrite(sm, file.path(dir, sprintf('compare_gts_%s.csv', DAY)))

gp <- file.path(dir, sprintf('compare_gts_%s.gpkg', DAY)); unlink(gp)
g4 <- st_transform(grid, 4326); ta4 <- st_transform(ta, 4326)
st_write(g4, gp, 'gts_cells', quiet = TRUE)
st_write(ta4, gp, 'our_missed_cells', quiet = TRUE, append = TRUE)

say('Done: ', file.path(dir, sprintf('compare_gts_%s.csv', DAY)))
