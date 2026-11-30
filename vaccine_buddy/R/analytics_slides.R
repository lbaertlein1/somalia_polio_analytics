# =============================================================================
# analytics_slides.R -- the Analytics dashboard as slides (.pptx)
#
# A report for the level being viewed: its summary slide, then one slide per
# unit one level down -- all districts: a slide per district; a district: a
# slide per health area; a health area: a slide per team; a team: its slide.
# Each slide is a printout of the dashboard at that level (ana_scope(),
# R/analytics_scope.R): the headline figures, a map, the problems ranked and
# the units one level down. Maps over street tiles use .map_tiles() (R/exports.R).
# =============================================================================

.sl_theme <- function() ggplot2::theme_minimal(base_family = 'sans', base_size = 9) +
  ggplot2::theme(text = ggplot2::element_text(colour = ANA_COL$ink2), panel.grid.major.y = ggplot2::element_blank(),
                 panel.grid.minor = ggplot2::element_blank(), panel.grid.major.x = ggplot2::element_line(colour = ANA_COL$grid, linewidth = 0.3),
                 plot.background = ggplot2::element_rect(fill = 'white', colour = NA))

.sl_name <- function(s) switch(s$level, round = 'All districts', district = s$district, ha = sprintf('%s, %s', s$ha, s$district),
                               team = sprintf('%s, %s', s$team, s$district))

#' The headline figures as one picture (a row of tiles with status dot and word).
.sl_kpis <- function(kpis, file) {
  n <- length(kpis)
  st <- c(good = 'On track', warning = 'Watch', serious = 'Problem', critical = 'Behind', none = '')
  stc <- c(good = ANA_COL$good, warning = ANA_COL$warning, serious = ANA_COL$serious, critical = ANA_COL$critical, none = NA)
  d <- data.frame(x = seq_len(n), lab = vapply(kpis, `[[`, '', 'label'), val = vapply(kpis, `[[`, '', 'value'),
                  sub = vapply(kpis, `[[`, '', 'sub'), status = vapply(kpis, `[[`, '', 'status'))
  d$word <- ifelse(d$status == 'critical' & grepl('area|days|problems', d$lab, ignore.case = TRUE), 'Problem', st[d$status])
  g <- ggplot2::ggplot(d) +
    ggplot2::geom_rect(ggplot2::aes(xmin = x - 0.47, xmax = x + 0.47, ymin = 0, ymax = 1), fill = ANA_COL$surface, colour = ANA_COL$grid, linewidth = 0.4) +
    ggplot2::geom_text(ggplot2::aes(x = x - 0.42, y = 0.86, label = lab), hjust = 0, size = 2.7, colour = ANA_COL$ink2) +
    ggplot2::geom_text(ggplot2::aes(x = x - 0.42, y = 0.56, label = val), hjust = 0, size = 5.6, fontface = 'bold', colour = ANA_COL$ink) +
    ggplot2::geom_text(ggplot2::aes(x = x - 0.42, y = 0.30, label = sub), hjust = 0, size = 2.4, colour = ANA_COL$muted) +
    ggplot2::geom_point(data = d[!is.na(stc[d$status]), ], ggplot2::aes(x = x - 0.40, y = 0.12), colour = stc[d$status[!is.na(stc[d$status])]], size = 2) +
    ggplot2::geom_text(ggplot2::aes(x = x - 0.36, y = 0.12, label = word), hjust = 0, size = 2.4, fontface = 'bold', colour = ANA_COL$ink2) +
    ggplot2::scale_x_continuous(limits = c(0.5, n + 0.5), expand = c(0, 0)) + ggplot2::scale_y_continuous(limits = c(0, 1), expand = c(0, 0)) +
    ggplot2::theme_void()
  ggplot2::ggsave(file, g, width = 9.4, height = 0.95, dpi = 200, bg = 'white')
  file
}

#' Background tiles as a ggplot layer for a 3857 bbox (NULL if unavailable).
.sl_tiles <- function(bb, px = 1100) {
  zoom <- min(17, max(10, round(log2(156543.03 * px / (bb[['xmax']] - bb[['xmin']])))))
  tiles <- tryCatch(.map_tiles(sf::st_as_sfc(bb), zoom, 'osm'), error = function(e) NULL)
  if (is.null(tiles)) return(NULL)
  v <- terra::values(tiles[[1:3]], mat = TRUE); v[is.na(v)] <- 255; v <- pmin(pmax(v, 0), 255)
  # lightened, so the data stands out
  v <- 255 - (255 - v) * 0.55
  pic <- grDevices::as.raster(matrix(grDevices::rgb(v[, 1], v[, 2], v[, 3], maxColorValue = 255), nrow = terra::nrow(tiles), byrow = TRUE))
  e <- as.vector(terra::ext(tiles))
  ggplot2::annotation_raster(pic, xmin = e[['xmin']], xmax = e[['xmax']], ymin = e[['ymin']], ymax = e[['ymax']])
}

#' A square-ish 3857 frame around `x` (sf) and the points lon/lat, if any.
.sl_box <- function(x, pad = 0.03, lon = NULL, lat = NULL) {
  bb <- sf::st_bbox(sf::st_transform(x, 3857))
  if (length(lon)) {
    xy <- sf::sf_project('EPSG:4326', 'EPSG:3857', cbind(lon, lat))
    bb[c('xmin', 'ymin')] <- pmin(bb[c('xmin', 'ymin')], c(min(xy[, 1]), min(xy[, 2])))
    bb[c('xmax', 'ymax')] <- pmax(bb[c('xmax', 'ymax')], c(max(xy[, 1]), max(xy[, 2])))
  }
  w <- max(bb[['xmax']] - bb[['xmin']], bb[['ymax']] - bb[['ymin']], 400)
  cx <- mean(bb[c('xmin', 'xmax')]); cy <- mean(bb[c('ymin', 'ymax')]); h <- w * (0.5 + pad)
  sf::st_bbox(c(xmin = cx - h * 1.06, ymin = cy - h, xmax = cx + h * 1.06, ymax = cy + h), crs = sf::st_crs(3857))
}

#' The level's map as a picture.
.sl_map <- function(R, sc, areas, grid, metric, file) {
  lvl <- sc$scope$level
  g <- ggplot2::ggplot()
  if (lvl %in% c('round', 'district')) {
    shapes <- if (lvl == 'round') { x <- areas$districts; if (is.null(x)) return(NULL); x$key <- x$district_name; x[x$key %in% sc$children$key, ] }
              else { x <- ana_dissolve(areas$health_areas[areas$health_areas$district_name == sc$scope$district, ], 'health_area'); x$key <- x$health_area; x }
    ch <- sc$children[match(shapes$key, sc$children$key), ]
    v <- switch(metric, pop = 100 * (ch$pop - ch$target), geo = 100 * (ch$geo - ch$target), problems = ch$problem_rate)
    shapes$v <- if (metric == 'problems') pmin(v, 1.5) else pmax(pmin(v, 50), -50)
    shapes <- sf::st_transform(shapes, 3857)
    lab <- suppressWarnings(sf::st_point_on_surface(shapes))
    g <- g + ggplot2::geom_sf(data = shapes, ggplot2::aes(fill = v), colour = 'white', linewidth = 0.5) +
      (if (metric == 'problems') ggplot2::scale_fill_gradientn(colours = ANA_COL$problems, limits = c(0, 1.5), na.value = '#e1e0d9', name = 'Problems\nper team-day')
       else ggplot2::scale_fill_gradientn(colours = ANA_COL$diverging, limits = c(-50, 50), na.value = '#e1e0d9',
                                          name = sprintf('%s coverage\nvs plan (points)', if (metric == 'pop') 'Population' else 'Geo'))) +
      ggplot2::geom_sf_text(data = lab, ggplot2::aes(label = sub(' (Health Center|Coordination Site|HC)$', '', key)), size = 2.2, colour = ANA_COL$ink) +
      ggplot2::coord_sf(datum = NA) + ggplot2::theme_void(base_size = 8) + ggplot2::theme(legend.position = 'bottom', legend.key.width = ggplot2::unit(1.2, 'cm'),
                                                                                 legend.key.height = ggplot2::unit(0.25, 'cm'))
    ggplot2::ggsave(file, g, width = 5.6, height = 5.0, dpi = 170, bg = 'white')
    return(file)
  }
  r <- R$results[[sc$scope$district]]
  ha <- ana_dissolve(areas$health_areas[areas$health_areas$district_name == sc$scope$district, ], 'health_area')
  this <- ha[ha$health_area == sc$scope$ha, ]
  ta <- areas$team_areas; if (!is.null(ta)) ta <- ana_dissolve(ta[ta$district_name == sc$scope$district & ta$health_area == sc$scope$ha, ], 'team_area')
  # framed on the health area and where its teams (or the team) went
  pp <- r$points[!is.na(r$points$team) & (is.na(sc$day) | r$points$day_no == sc$day) &
                   (if (lvl == 'ha') r$points$health_area %in% sc$scope$ha else r$points$team %in% sc$scope$team), ]
  # the selected place (a team: its own team area, else its health area), widened only to take in the routes
  place <- this
  if (lvl == 'team' && !is.null(ta) && nrow(ta)) {
    own <- ta[.ta_no(ta$team_area) %in% r$teams$team_no[r$teams$team == sc$scope$team][1], ]
    if (nrow(own)) place <- own
  }
  bb <- .sl_box(place, lon = pp$lon, lat = pp$lat)
  tl <- .sl_tiles(bb)
  if (!is.null(tl)) g <- g + tl
  if (lvl == 'ha') {
    cells <- r$cells[r$cells$health_area == sc$scope$ha, ]
    cg <- grid[match(cells$tgt_id, grid$tgt_id), ]
    ks <- if (is.na(sc$day)) ANA_CELL_ALL else ANA_CELL_DAY
    cg$state <- factor(ana_cell_state(cells, r$cell_days, sc$day, sc$cov_day, r$cell_time, R$under_rate), levels = ks)
    g <- g + ggplot2::geom_sf(data = sf::st_transform(cg, 3857), ggplot2::aes(fill = state), colour = NA, alpha = 0.6) +
      ggplot2::scale_fill_manual(values = setNames(vapply(ks, function(k) ANA_CELL[[k]]$col, ''), ks),
                                 labels = vapply(ks, function(k) ANA_CELL[[k]]$label, ''), name = NULL, drop = FALSE)
    p <- r$points[r$points$health_area %in% sc$scope$ha & !is.na(r$points$team) & (is.na(sc$day) | r$points$day_no == sc$day), ]
    if (nrow(p)) {
      p <- p[order(p$team, p$device_id, p$ts), ]
      xy <- sf::sf_project('EPSG:4326', 'EPSG:3857', cbind(p$lon, p$lat))
      p$x <- xy[, 1]; p$y <- xy[, 2]; p$grp <- paste(p$team, p$device_id, p$day_no)
      g <- g + ggplot2::geom_path(data = p, ggplot2::aes(x = x, y = y, group = grp), colour = ANA_COL$route, linewidth = 0.35, alpha = 0.8)
    }
  } else {
    tr <- ana_team_track(R, sc$scope$district, sc$scope$team, if (is.na(sc$day)) R$days$day_no else sc$day)
    if (!is.null(ta) && nrow(ta)) {
      own <- ta[.ta_no(ta$team_area) %in% r$teams$team_no[r$teams$team == sc$scope$team][1], ]
      if (nrow(own)) g <- g + ggplot2::geom_sf(data = sf::st_transform(own, 3857), fill = ANA_COL$blue_light, alpha = 0.35, colour = ANA_COL$ink, linewidth = 0.6)
    }
    if (!is.null(tr)) {
      pr <- function(lon, lat) sf::sf_project('EPSG:4326', 'EPSG:3857', cbind(lon, lat))
      s <- tr$segments; a0 <- pr(s$lon0, s$lat0); a1 <- pr(s$lon1, s$lat1)
      s$x0 <- a0[, 1]; s$y0 <- a0[, 2]; s$x1 <- a1[, 1]; s$y1 <- a1[, 2]
      pt <- tr$points; xy <- pr(pt$lon, pt$lat); pt$x <- xy[, 1]; pt$y <- xy[, 2]
      pt$where <- ifelse(pt$own_ha, 'In own health area', 'Outside own health area')
      st <- tr$stops[tr$stops$minutes >= R$params$stop_max_min / 2, ]
      g <- g + ggplot2::geom_segment(data = s[s$kind == 'active', ], ggplot2::aes(x = x0, y = y0, xend = x1, yend = y1), colour = ANA_COL$route, linewidth = 0.5) +
        ggplot2::geom_segment(data = s[s$kind == 'long gap', ], ggplot2::aes(x = x0, y = y0, xend = x1, yend = y1), colour = ANA_COL$critical, linewidth = 0.6, linetype = 'dashed') +
        ggplot2::geom_point(data = pt, ggplot2::aes(x = x, y = y, fill = where), shape = 21, colour = 'white', stroke = 0.2, size = 1.3) +
        ggplot2::scale_fill_manual(values = c(`In own health area` = ANA_COL$route, `Outside own health area` = ANA_COL$outside), name = NULL)
      if (nrow(st)) { xs <- pr(st$lon, st$lat)
        g <- g + ggplot2::geom_point(data = data.frame(x = xs[, 1], y = xs[, 2]), ggplot2::aes(x = x, y = y), shape = 21, size = 6, colour = ANA_COL$ink, fill = NA, stroke = 0.8) }
    }
  }
  g <- g + ggplot2::geom_sf(data = sf::st_transform(sf::st_cast(ha, 'MULTILINESTRING'), 3857), colour = ANA_COL$ink2, linewidth = 0.3) +
    ggplot2::geom_sf(data = sf::st_transform(sf::st_cast(this, 'MULTILINESTRING'), 3857), colour = ANA_COL$ink, linewidth = 0.9)
  if (!is.null(ta) && nrow(ta)) g <- g + ggplot2::geom_sf(data = sf::st_transform(sf::st_cast(ta, 'MULTILINESTRING'), 3857), colour = ANA_COL$ink, linewidth = 0.3, linetype = 'dashed')
  g <- g + ggplot2::coord_sf(crs = 3857, xlim = bb[c('xmin', 'xmax')], ylim = bb[c('ymin', 'ymax')], expand = FALSE, datum = NA) +
    ggplot2::theme_void(base_size = 8) + ggplot2::theme(legend.position = 'bottom')
  ggplot2::ggsave(file, g, width = 5.6, height = 5.0, dpi = 170, bg = 'white')
  file
}

#' Bars of the units one level down (coverage with the plan line, or problems).
.sl_bars <- function(sc, metric, file) {
  ch <- sc$children[!sc$children$no_data, ]
  if (sc$child_level == 'day') {   # a team: active hours by day
    return(NULL)
  }
  v <- switch(metric, pop = 100 * ch$pop, geo = 100 * ch$geo, problems = ch$problem_rate)
  if (all(is.na(v))) { metric <- 'problems'; v <- ch$problem_rate }
  d <- data.frame(name = sub(' (Health Center|Coordination Site)$', '', ch$name), v = v)[!is.na(v), ]
  if (!nrow(d)) return(NULL)
  d$name <- factor(d$name, levels = d$name[order(d$v)])
  g <- ggplot2::ggplot(d, ggplot2::aes(x = v, y = name)) +
    ggplot2::geom_col(fill = if (metric == 'problems') ANA_COL$orange else ANA_COL$blue, width = 0.65) +
    ggplot2::labs(x = if (metric == 'problems') 'problems per team-day' else sprintf('%s coverage %%', if (metric == 'pop') 'population' else 'geo'), y = NULL) + .sl_theme()
  if (metric != 'problems') {
    g <- g + ggplot2::scale_x_continuous(limits = c(0, 104), breaks = seq(0, 100, 25), expand = c(0, 0)) +
      ggplot2::scale_y_discrete(expand = ggplot2::expansion(add = c(0.6, 1.2)))
    if (!is.na(sc$target)) g <- g + ggplot2::geom_vline(xintercept = 100 * sc$target, linetype = 'dashed', colour = ANA_COL$ink, linewidth = 0.5) +
      ggplot2::annotate('text', x = 100 * sc$target, y = nrow(d) + 0.75, label = 'plan', size = 2.4, colour = ANA_COL$ink2, vjust = 0)
  }
  ggplot2::ggsave(file, g, width = 3.7, height = 2.35, dpi = 200, bg = 'white')
  file
}

#' A team's active stretches by day.
.sl_timeline <- function(R, sc, file) {
  tr <- ana_team_track(R, sc$scope$district, sc$scope$team, R$days$day_no)
  if (is.null(tr)) return(NULL)
  s <- tr$segments[tr$segments$kind == 'active', ]
  if (!nrow(s)) return(NULL)
  s <- s[order(s$day_no, s$from), ]
  s$run <- cumsum(c(TRUE, s$day_no[-1] != s$day_no[-nrow(s)] | s$from[-1] > s$to[-nrow(s)]))
  runs <- dplyr::summarise(dplyr::group_by(s, run, day_no), from = min(from), to = max(to), .groups = 'drop')
  tod <- function(t) as.numeric(format(t, '%H', tz = ODK_TZ)) + as.numeric(format(t, '%M', tz = ODK_TZ)) / 60
  runs$a <- tod(runs$from); runs$b <- tod(runs$to); runs$day <- factor(sprintf('Day %d', runs$day_no), levels = sprintf('Day %d', base::sort(base::unique(runs$day_no), decreasing = TRUE)))
  g <- ggplot2::ggplot(runs) + ggplot2::geom_segment(ggplot2::aes(x = a, xend = b, y = day, yend = day), colour = ANA_COL$blue, linewidth = 3.2) +
    ggplot2::scale_x_continuous(limits = c(5, 20), breaks = seq(6, 20, 2), labels = sprintf('%02d:00', seq(6, 20, 2))) +
    ggplot2::labs(x = 'time of day (active stretches)', y = NULL) + .sl_theme()
  ggplot2::ggsave(file, g, width = 3.7, height = 2.35, dpi = 200, bg = 'white')
  file
}

#' One slide for a level.
.sl_slide <- function(doc, R, sc, areas, grid, metric, tmp) {
  day_txt <- if (is.na(sc$day)) sprintf('All days (to day %d)', sc$cov_day) else sprintf('Day %d – %s', sc$day, format(R$days$day[sc$day], '%a %d %b %Y'))
  f <- function(x) file.path(tmp, sprintf('%s_%s.png', x, as.integer(stats::runif(1) * 1e9)))
  doc <- officer::add_slide(doc, layout = 'Blank', master = 'Office Theme')
  doc <- officer::ph_with(doc, officer::fpar(officer::ftext(.sl_name(sc$scope), officer::fp_text(font.size = 20, bold = TRUE, color = ANA_COL$ink)),
                                             officer::ftext(paste0('   ', day_txt), officer::fp_text(font.size = 11, color = ANA_COL$ink2))),
                          location = officer::ph_location(left = 0.3, top = 0.15, width = 9.4, height = 0.55))
  doc <- officer::ph_with(doc, officer::external_img(.sl_kpis(sc$kpis, f('kpi')), width = 9.4, height = 0.95),
                          location = officer::ph_location(left = 0.3, top = 0.75, width = 9.4, height = 0.95))
  mp <- .sl_map(R, sc, areas, grid, metric, f('map'))
  if (!is.null(mp)) doc <- officer::ph_with(doc, officer::external_img(mp, width = 5.6, height = 5.0),
                                            location = officer::ph_location(left = 0.3, top = 1.85, width = 5.6, height = 5.0))
  pr <- sc$problems
  head_p <- officer::fpar(officer::ftext(sprintf('Problems (%d)', nrow(pr)), officer::fp_text(font.size = 11, bold = TRUE, color = ANA_COL$ink)))
  items <- if (nrow(pr)) lapply(utils::head(pr$text, 9), function(t) officer::fpar(officer::ftext(paste0('• ', t), officer::fp_text(font.size = 8.5, color = ANA_COL$ink))))
           else list(officer::fpar(officer::ftext('No problems found.', officer::fp_text(font.size = 9, color = ANA_COL$ink2))))
  if (nrow(pr) > 9) items <- c(items, list(officer::fpar(officer::ftext(sprintf('… and %d more', nrow(pr) - 9), officer::fp_text(font.size = 8, italic = TRUE, color = ANA_COL$muted)))))
  doc <- officer::ph_with(doc, do.call(officer::block_list, c(list(head_p), items)),
                          location = officer::ph_location(left = 6.05, top = 1.85, width = 3.7, height = 2.6))
  ch <- if (sc$scope$level == 'team') .sl_timeline(R, sc, f('tl')) else .sl_bars(sc, metric, f('bars'))
  if (!is.null(ch)) doc <- officer::ph_with(doc, officer::external_img(ch, width = 3.7, height = 2.35),
                                            location = officer::ph_location(left = 6.05, top = 4.5, width = 3.7, height = 2.35))
  doc <- officer::ph_with(doc, officer::fpar(officer::ftext(sprintf('Vaccine Buddy team checks · GPS copied from GTS %s', format(R$read_at %||% Sys.time(), '%d %b %Y %H:%M')),
                                                            officer::fp_text(font.size = 7, color = ANA_COL$muted))),
                          location = officer::ph_location(left = 0.3, top = 7.05, width = 9.4, height = 0.3))
  doc
}

#' The report for level `s` on day `d` (NA = all days), written to `file`.
analytics_slides <- function(R, s, d, areas, grid, file, metric = 'pop', progress = function(i, n, what) NULL) {
  tmp <- file.path(tempdir(), paste0('slides_', as.integer(Sys.time())))
  dir.create(tmp, showWarnings = FALSE); on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  sc <- ana_scope(R, s, d)
  kids <- switch(sc$child_level,
    district = lapply(sc$children$key[!sc$children$no_data], function(k) list(level = 'district', district = k)),
    ha = lapply(sc$children$key, function(k) list(level = 'ha', district = s$district, ha = k)),
    team = lapply(sc$children$key, function(k) list(level = 'team', district = s$district, ha = s$ha, team = k)),
    day = list())
  n <- 1 + length(kids)
  doc <- officer::read_pptx()
  progress(1, n, .sl_name(s)); doc <- .sl_slide(doc, R, sc, areas, grid, metric, tmp)
  for (i in seq_along(kids)) {
    progress(i + 1, n, .sl_name(kids[[i]]))
    doc <- .sl_slide(doc, R, ana_scope(R, kids[[i]], d), areas, grid, metric, tmp)
  }
  print(doc, target = file)
  invisible(file)
}
