# =============================================================================
# gts_mopup_review_overlay.R -- exploration: the current GTS targeted areas
# (round grid cells, visited / not visited) over the reviewed mop-up target
# areas (missed_places_review/apply_review.R). GTS not-visited cells that
# overlap or border (within TOUCH_M) a reviewed target area are kept; the parts of them outside the
# reviewed target areas are what would be added.
#
#   Rscript scripts/gts_mopup_review_overlay.R      (DB tunnel on localhost:15432)
#
# Visited = >= 2 valid GTS points tagged with the cell's tgt_id, all days
# (rule in R/gts.R, gts_find_missed), from the GTS points saved in the database.
# OUTPUT data/gts_data/mopup_2026-12-03/review_results_2026-12-04/
#   mopup_target_areas_2026-12-03_reviewed_plus_gts.zip  reviewed TAs + added pieces
#   gts_overlay_cells.csv   GTS cells: visited, overlaps reviewed TA, kept
#   gts_overlay_map.html    current TA / new TA / added, toggleable
# =============================================================================
suppressPackageStartupMessages({ library(sf); library(leaflet) })
sf_use_s2(FALSE)
local({ was <- Sys.getenv(); dotenv::load_dot_env('.env'); set <- was[nzchar(was)]; do.call(Sys.setenv, as.list(set)) })
ROUND_ID <- 1256L; UTM <- 32638; MIN_PTS <- 2L; MIN_OVERLAP_M2 <- 1; TOUCH_M <- 2
out <- 'data/gts_data/mopup_2026-12-03/review_results_2026-12-04'
new_zip <- file.path(out, 'mopup_target_areas_2026-12-03_reviewed.zip')

rounds <- read.csv('data/gts_grids/rounds.csv', stringsAsFactors = FALSE)
grid <- st_read(paste0('/vsizip/data/gts_grids/', rounds$grid_file[rounds$tracking_round_id == ROUND_ID][1]), quiet = TRUE)
grid <- st_make_valid(st_transform(st_zm(grid), UTM))[, c('tgt_id', 'tgt_name', 'district', 'ha_name', 'est_pop')]

e <- Sys.getenv
con <- DBI::dbConnect(RPostgres::Postgres(), host = e('VB_DB_HOST'), port = as.integer(e('VB_DB_PORT')), dbname = e('VB_DB_NAME'),
                      user = e('VB_DB_USER'), password = e('VB_DB_PASSWORD'), sslmode = 'require')
np <- DBI::dbGetQuery(con, "SELECT tgt_id, count(*)::int n, max(ts) mx FROM gts_points WHERE round_id = $1 AND valid AND tgt_id IS NOT NULL GROUP BY tgt_id", list(ROUND_ID))
DBI::dbDisconnect(con)
cat('GTS points to', format(max(np$mx), '%d %b %H:%M UTC'), '\n')
grid$gts_pts <- np$n[match(grid$tgt_id, np$tgt_id)]; grid$gts_pts[is.na(grid$gts_pts)] <- 0L
grid$visited <- grid$gts_pts >= MIN_PTS

new <- st_make_valid(st_transform(st_zm(st_read(paste0('/vsizip/', new_zip), quiet = TRUE)), UTM))
new_u <- st_union(new)
# overlap of each GTS cell with the reviewed TAs
gi <- suppressWarnings(st_collection_extract(st_intersection(grid[, 'tgt_id'], new_u), 'POLYGON'))
ov <- tapply(as.numeric(st_area(gi)), gi$tgt_id, sum)
grid$overlap_m2 <- round(as.numeric(ov[grid$tgt_id])); grid$overlap_m2[is.na(grid$overlap_m2)] <- 0
grid$kept <- !grid$visited & lengths(st_intersects(grid, st_buffer(new_u, TOUCH_M))) > 0   # overlapping or bordering

kept <- grid[grid$kept, ]
add <- suppressWarnings(st_collection_extract(st_make_valid(st_difference(kept, new_u)), 'POLYGON'))
add <- add[as.numeric(st_area(add)) >= MIN_OVERLAP_M2, ]
add$area_m2 <- round(as.numeric(st_area(add)))
add$est_pop <- round(add$est_pop * add$area_m2 / as.numeric(st_area(grid[match(add$tgt_id, grid$tgt_id), ])), 1)   # share of the cell's U5

utils::write.csv(st_drop_geometry(grid), file.path(out, 'gts_overlay_cells.csv'), row.names = FALSE)
comb <- rbind(
  st_sf(id = new$tgt_id, source = 'reviewed TA', district = new$district, ha_name = new$ha_name, est_pop = new$est_pop, geometry = st_geometry(new)),
  st_sf(id = add$tgt_id, source = 'GTS not visited', district = add$district, ha_name = add$ha_name, est_pop = add$est_pop, geometry = st_geometry(add)))
nm <- 'mopup_target_areas_2026-12-03_reviewed_plus_gts'
tmp <- file.path(tempdir(), nm); dir.create(tmp, showWarnings = FALSE)
st_write(st_transform(comb, 4326), file.path(tmp, paste0(nm, '.shp')), quiet = TRUE, layer_options = 'ENCODING=UTF-8')
zf <- normalizePath(file.path(out, paste0(nm, '.zip')), mustWork = FALSE); unlink(zf)
zip::zip(zf, list.files(tmp, full.names = TRUE), mode = 'cherry-pick'); unlink(tmp, recursive = TRUE)

# summary by district
d <- st_drop_geometry(grid)
s <- do.call(rbind, lapply(split(seq_len(nrow(d)), d$district), function(i) data.frame(
  district = d$district[i[1]], gts_cells = length(i), not_visited = sum(!d$visited[i]),
  not_visited_u5 = round(sum(d$est_pop[i][!d$visited[i]])), kept_cells = sum(d$kept[i]),
  new_ta_u5 = round(sum(new$est_pop[new$district == d$district[i[1]]])),
  added_u5 = round(sum(add$est_pop[add$district == d$district[i[1]]])))))
s <- rbind(s, data.frame(district = 'TOTAL', t(colSums(s[, -1]))))
print(s, row.names = FALSE)

# map
to4 <- function(x) st_transform(x, 4326)
gv <- to4(grid)
lab_cell <- sprintf('%s<br>%s / %s<br>%s (%d valid points)<br>~%s U5%s', gv$tgt_id, gv$district, gv$ha_name,
                    ifelse(gv$visited, 'Visited', 'Not visited'), gv$gts_pts, round(gv$est_pop),
                    ifelse(gv$kept, '<br><b>Kept: overlaps or borders a new TA</b>', ''))
nv <- to4(new)
lab_new <- sprintf('%s<br>%s / %s<br>~%s U5', nv$tgt_id, nv$district, nv$ha_name, round(nv$est_pop))
av <- to4(add)
lab_add <- sprintf('Added from GTS cell %s<br>%s / %s<br>~%s U5 (share of cell)', av$tgt_id, av$district, av$ha_name, av$est_pop)
tot <- s[s$district == 'TOTAL', ]
m <- leaflet(options = leafletOptions(preferCanvas = TRUE)) |>
  addProviderTiles('Esri.WorldImagery', group = 'Satellite') |>
  addProviderTiles('OpenStreetMap', group = 'Streets') |>
  addPolygons(data = gv, group = 'Current TA (GTS)', weight = 1, opacity = .9, fillOpacity = .25,
              color = ifelse(gv$visited, '#39ff14', '#00e5ff'), fillColor = ifelse(gv$visited, '#39ff14', '#00e5ff'),
              label = lapply(lab_cell, htmltools::HTML)) |>
  addPolygons(data = nv, group = 'New TA (reviewed)', weight = 1.5, color = '#ff00e6', opacity = 1,
              fillColor = '#ff00e6', fillOpacity = .45, label = lapply(lab_new, htmltools::HTML)) |>
  addPolygons(data = av, group = 'Would be added', weight = 1.5, color = '#fff200', opacity = 1,
              fillColor = '#fff200', fillOpacity = .6, label = lapply(lab_add, htmltools::HTML)) |>
  addLegend('bottomright', opacity = .9,
            colors = c('#39ff14', '#00e5ff', '#ff00e6', '#fff200'),
            labels = c('Current TA: visited', sprintf('Current TA: not visited (~%s U5)', format(tot$not_visited_u5, big.mark = ',')),
                       sprintf('New TA (~%s U5)', format(tot$new_ta_u5, big.mark = ',')),
                       sprintf('Would be added (~%s U5)', format(tot$added_u5, big.mark = ',')))) |>
  addLayersControl(baseGroups = c('Satellite', 'Streets'), overlayGroups = c('Current TA (GTS)', 'New TA (reviewed)', 'Would be added'),
                   options = layersControlOptions(collapsed = FALSE))
owd <- setwd(out)
hf <- 'gts_overlay_map.html'
htmlwidgets::saveWidget(m, hf, selfcontained = FALSE, libdir = 'map_lib', title = 'Mop-up TA overlay')
# one file: library scripts and styles written into the page (as scripts/gts_mopup_overlap_map.R)
h <- paste(readLines(hf, warn = FALSE, encoding = 'UTF-8'), collapse = '\n')
rd <- function(f) paste(readLines(f, warn = FALSE, encoding = 'UTF-8'), collapse = '\n')
for (s1 in regmatches(h, gregexpr('<script src="map_lib/[^"]+"></script>', h))[[1]]) {
  f <- sub('^<script src="([^"]+)".*$', '\\1', s1)
  h <- sub(s1, paste0('<script>', gsub('</script>', '<\\\\/script>', rd(f), fixed = TRUE), '</script>'), h, fixed = TRUE)
}
for (s1 in regmatches(h, gregexpr('<link href="map_lib/[^"]+" rel="stylesheet" />', h))[[1]]) {
  f <- sub('^<link href="([^"]+)".*$', '\\1', s1); css <- rd(f)
  for (u in unique(regmatches(css, gregexpr('url\\([^)]+\\)', css))[[1]])) {
    r <- gsub('^url\\([\'"]?|[\'"]?\\)$', '', u); q <- file.path(dirname(f), sub('[?#].*$', '', r))
    if (!grepl('^(data:|http|#)', r) && file.exists(q))
      css <- gsub(u, sprintf('url("data:%s;base64,%s")', if (grepl('svg$', q)) 'image/svg+xml' else 'image/png',
                             jsonlite::base64_enc(readBin(q, 'raw', file.size(q)))), css, fixed = TRUE)
  }
  h <- sub(s1, paste0('<style>', css, '</style>'), h, fixed = TRUE)
}
writeLines(h, hf, useBytes = TRUE)
unlink('map_lib', recursive = TRUE)
setwd(owd)
cat('Wrote', file.path(out, hf), sprintf('(%.1f MB)', file.size(file.path(out, hf)) / 1e6), '\n')
