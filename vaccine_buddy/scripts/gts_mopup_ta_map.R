# gts_mopup_ta_map.R -- single-file Leaflet map of the mop-up target areas (TAs)
# from the GTS shapefile, plus the distribution of TA size and population.
#   Rscript scripts/gts_mopup_ta_map.R [<date>]
# Population = the shapefile's est_pop (under-5 raster x district factor).
suppressPackageStartupMessages({ library(sf); library(leaflet); library(data.table) })
sf_use_s2(FALSE)
args <- commandArgs(trailingOnly = TRUE)
DAY  <- if (length(args) >= 1) args[1] else format(Sys.Date())
dir  <- file.path('data', 'gts_data', paste0('mopup_', DAY))

ta <- st_transform(st_read(paste0('/vsizip/', file.path(dir, sprintf('mopup_target_areas_%s.zip', DAY))), quiet = TRUE), 32638)
ta$u5_cells <- ta$est_pop   # raster x district factor, from gts_mopup_target_areas.R
ta$area_ha <- round(as.numeric(st_area(ta)) / 1e4, 2)

d <- as.data.table(st_drop_geometry(ta))
q <- function(v) round(quantile(v, c(0, .1, .25, .5, .75, .9, 1)), 1)
cat('Target areas:', nrow(d), ' total U5 (cells):', round(sum(d$u5_cells)), ' total area:', round(sum(d$area_ha)), 'ha\n')
print(rbind(`50 m cells` = q(d$n_cells), `area (ha)` = q(d$area_ha), `U5 (cells)` = q(d$u5_cells)))
cat('\nU5 (cells) per TA:\n'); print(table(cut(d$u5_cells, c(-Inf, 25, 50, 75, 100, 150, 200, Inf))))
cat('\nCells per TA:\n'); print(table(cut(d$n_cells, c(0, 1, 2, 4, 8, 16, Inf))))
fwrite(d[, .(tgt_id, district, ha_name, n_cells, area_ha, u5_cells)], file.path(dir, sprintf('ta_size_population_%s.csv', DAY)))

t4 <- st_transform(ta, 4326)
m <- leaflet(options = leafletOptions(preferCanvas = TRUE)) |>
  addProviderTiles('Esri.WorldImagery', group = 'Satellite') |>
  addProviderTiles('Esri.WorldStreetMap', group = 'Streets') |>
  addPolygons(data = t4, color = '#ff00ff', weight = 1.5, opacity = 1, fillColor = '#ff00ff', fillOpacity = .35,
              group = 'Target areas', label = t4$tgt_id,
              popup = sprintf('<b>%s</b><br>%s<br>%d cells of 50 m, %.2f ha<br>~%s U5', t4$tgt_id, t4$tgt_name, t4$n_cells, t4$area_ha, format(round(t4$u5_cells)))) |>
  addLayersControl(baseGroups = c('Satellite', 'Streets'), overlayGroups = 'Target areas', options = layersControlOptions(collapsed = FALSE))

owd <- setwd(dir)
hf <- sprintf('ta_map_%s.html', DAY)
htmlwidgets::saveWidget(m, hf, selfcontained = FALSE, libdir = 'ta_map_lib', title = sprintf('Mop-up target areas %s', DAY))
# one file to send: library scripts and styles (with their images) written into the page
h  <- paste(readLines(hf, warn = FALSE, encoding = 'UTF-8'), collapse = '\n')
rd <- function(f) paste(readLines(f, warn = FALSE, encoding = 'UTF-8'), collapse = '\n')
for (s in regmatches(h, gregexpr('<script src="ta_map_lib/[^"]+"></script>', h))[[1]]) {
  f <- sub('^<script src="([^"]+)".*$', '\\1', s)
  h <- sub(s, paste0('<script>', gsub('</script>', '<\\\\/script>', rd(f), fixed = TRUE), '</script>'), h, fixed = TRUE)
}
for (s in regmatches(h, gregexpr('<link href="ta_map_lib/[^"]+" rel="stylesheet" />', h))[[1]]) {
  f <- sub('^<link href="([^"]+)".*$', '\\1', s); css <- rd(f)
  for (u in unique(regmatches(css, gregexpr('url\\([^)]+\\)', css))[[1]])) {
    r <- gsub('^url\\([\'"]?|[\'"]?\\)$', '', u); qf <- file.path(dirname(f), sub('[?#].*$', '', r))
    if (!grepl('^(data:|http|#)', r) && file.exists(qf))
      css <- gsub(u, sprintf('url("data:%s;base64,%s")', if (grepl('svg$', qf)) 'image/svg+xml' else 'image/png',
                             jsonlite::base64_enc(readBin(qf, 'raw', file.size(qf)))), css, fixed = TRUE)
  }
  h <- sub(s, paste0('<style>', css, '</style>'), h, fixed = TRUE)
}
writeLines(h, hf, useBytes = TRUE)
unlink('ta_map_lib', recursive = TRUE)
setwd(owd)
cat('Map: ', file.path(dir, hf), '\n')
