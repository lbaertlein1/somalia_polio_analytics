# =============================================================================
# analytics_scope.R -- what the Analytics dashboard (and its slides) shows
# at one level: the round (all districts), a district, a health area or a
# team, on one campaign day or all days.
#
# ana_scope() turns ta_round() (R/team_analytics.R) into: headline figures
# (kpis), one row per unit one level down (children: districts, health
# areas, teams, or a team's days), the problems ranked (problems), and
# coverage by day against plan (progress). Both the dashboard
# (R/ui_analytics.R) and the slides (R/analytics_slides.R) draw from it.
# =============================================================================

ANA_LEVELS <- c('round', 'district', 'ha', 'team')

# Colours (dataviz reference palette): status, blue sequential, orange
# sequential (problems), blue<->red diverging around grey (coverage vs plan)
ANA_COL <- list(
  ink = '#0b0b0b', ink2 = '#52514e', muted = '#898781', grid = '#e1e0d9', surface = '#fcfcfb',
  good = '#0ca30c', warning = '#fab219', serious = '#ec835a', critical = '#d03b3b',
  blue = '#2a78d6', blue_light = '#9ec5f4', orange = '#eb6834',
  visited = '#3987e5', visited_new = '#1c5cab', visited_before = '#9ec5f4', missed = '#e34948', route = '#2a78d6', route_sel = '#eb6834', outside = '#eb6834',
  diverging = c('#9e2a2a', '#e34948', '#f3b1ae', '#f0efec', '#9ec5f4', '#3987e5', '#1c5cab'),
  problems = c('#fdeee6', '#f9c9b0', '#f39a6d', '#eb6834', '#c04d1e', '#8a3311')
)

#' The coverage target at the end of day d (NA on mop-up days); d = NA (all days)
#' means the last day with data.
.ana_target <- function(R, d) { t <- R$days$target[match(d, R$days$day_no)]; if (length(t)) t else NA_real_ }

.ana_last_day <- function(R) max(R$reporting$day_no[R$reporting$reported], na.rm = TRUE)

#' Rows of table `x` inside the scope (district / health area / team).
.ana_in <- function(x, s) {
  if (!is.null(s$district)) x <- x[x$district == s$district, , drop = FALSE]
  if (!is.null(s$ha)) x <- x[x$health_area %in% s$ha, , drop = FALSE]
  if (!is.null(s$team) && 'team' %in% names(x)) x <- x[x$team %in% s$team, , drop = FALSE]
  x
}

#' Coverage (geo, pop) of the health areas in `pr` (progress rows) at day d.
.ana_cov <- function(pr, d) {
  pr <- pr[pr$day_no == d, ]
  if (!nrow(pr)) return(c(geo = NA_real_, pop = NA_real_))
  c(geo = sum(pr$geo * pr$cells) / sum(pr$cells), pop = sum(pr$pop * pr$u5) / max(sum(pr$u5), 1e-9))
}

#' Coverage of one team's own team area at day d (NA if it has none).
.ana_team_cov <- function(R, district, team, d) {
  r <- R$results[[district]]; if (is.null(r)) return(c(geo = NA_real_, pop = NA_real_))
  tm <- r$teams[r$teams$team == team, ][1, ]
  if (is.na(tm$team_no) || all(is.na(r$cells$team_area))) return(c(geo = NA_real_, pop = NA_real_))
  c_t <- r$cells[r$cells$health_area == tm$health_area & .ta_no(r$cells$team_area) %in% tm$team_no, ]
  if (!nrow(c_t)) return(c(geo = NA_real_, pop = NA_real_))
  v <- !is.na(c_t$first_day) & c_t$first_day <= d
  c(geo = mean(v), pop = sum(c_t$u5_pop[v]) / max(sum(c_t$u5_pop), 1e-9))
}

#' Status of coverage against plan: 'good', 'warning' (under plan), 'critical'
#' (behind_pts or more under), 'none' (no plan that day).
.ana_cov_status <- function(x, target, tol) ifelse(is.na(target) | is.na(x), 'none',
                                              ifelse(100 * x < 100 * target - tol, 'critical', ifelse(x < target - 1e-9, 'warning', 'good')))

#' Status of a count of problem team-days out of n team-days.
.ana_count_status <- function(k, n) ifelse(is.na(k) | n == 0, 'none', ifelse(k == 0, 'good', ifelse(k / n < 0.1, 'warning', 'serious')))

#' Per team-day problem flags (location / activity / route) in the scope at day d (NA: every day to d_last).
.ana_team_days <- function(R, s, d) {
  key <- c('district', 'team', 'health_area', 'day_no')
  loc <- .ana_in(R$location, s); act <- .ana_in(R$activity, s); rt <- .ana_in(R$route, s)
  td <- merge(merge(loc[, c(key, 'flag_ha', 'flag_ta')],
                    transform(act[, c(key, 'enough')], short = act$flag_low | act$flag_late | act$flag_early), by = key, all = TRUE),
              transform(rt[, key], route = rt$flag_drive | rt$flag_gap | rt$flag_jumps | rt$flag_stop | rt$flag_cells | rt$flag_invalid),
              by = key, all = TRUE)
  for (k in c('flag_ha', 'flag_ta', 'short', 'route')) td[[k]][is.na(td[[k]])] <- FALSE
  if (!is.na(d)) td <- td[td$day_no == d, ]
  td
}

#' Everything one level shows. s = list(level, district, ha, team); d = day (NA = all days).
ana_scope <- function(R, s, d = NA_integer_) {
  p <- R$params
  last <- .ana_last_day(R)
  dd <- if (is.na(d)) last else d               # day for coverage
  # all days: against the plan to the last day with data (100% once the planned days are over)
  target <- if (is.na(d)) min(1, last / R$plan_days) else .ana_target(R, dd)
  planned <- if (is.na(d)) seq_len(min(last, R$plan_days)) else if (d <= R$plan_days) d else integer(0)

  rep <- .ana_in(R$reporting, s); rep_p <- rep[rep$day_no %in% planned, ]
  td <- .ana_team_days(R, s, d)
  pr <- .ana_in(R$progress, s)
  cov <- if (s$level == 'team') .ana_team_cov(R, s$district, s$team, dd) else .ana_cov(pr, dd)
  fl <- .ana_in(R$flags, s); if (!is.na(d)) fl <- fl[fl$day_no == d, ]
  n_td <- nrow(td)
  unit <- if (is.na(d)) 'team-days' else 'teams'

  kpis <- list(
    list(id = 'reporting', label = 'Teams reported', value = if (nrow(rep_p)) sprintf('%d / %d', sum(rep_p$reported), nrow(rep_p)) else '–',
         sub = if (!nrow(rep_p)) 'no planned day' else if (is.na(d)) 'team-days, planned days' else 'expected teams',
         status = if (!nrow(rep_p)) 'none' else { r <- mean(rep_p$reported); if (r == 1) 'good' else if (r >= 0.9) 'warning' else 'critical' }),
    list(id = 'pop', label = if (s$level == 'team') 'Population coverage (team area)' else 'Population coverage',
         value = if (is.na(cov[['pop']])) '–' else sprintf('%.0f%%', 100 * cov[['pop']]),
         sub = if (is.na(target)) 'mop-up: no plan' else sprintf('plan %.0f%% by day %d', 100 * target, dd),
         status = .ana_cov_status(cov[['pop']], target, p$behind_pts)),
    list(id = 'geo', label = if (s$level == 'team') 'Geo coverage (team area)' else 'Geo coverage',
         value = if (is.na(cov[['geo']])) '–' else sprintf('%.0f%%', 100 * cov[['geo']]),
         sub = if (is.na(target)) 'mop-up: no plan' else sprintf('plan %.0f%% by day %d', 100 * target, dd),
         status = .ana_cov_status(cov[['geo']], target, p$behind_pts)),
    list(id = 'location', label = 'Outside own area', value = sprintf('%d', sum(td$flag_ha | td$flag_ta)),
         sub = sprintf('of %d %s', n_td, unit), status = .ana_count_status(sum(td$flag_ha | td$flag_ta), n_td)),
    list(id = 'activity', label = 'Short or late days', value = sprintf('%d', sum(td$short)),
         sub = sprintf('of %d %s', n_td, unit), status = .ana_count_status(sum(td$short), n_td)),
    list(id = 'route', label = 'Route problems', value = sprintf('%d', sum(td$route)),
         sub = sprintf('of %d %s', n_td, unit), status = .ana_count_status(sum(td$route), n_td)))

  # ---- one row per unit one level down ------------------------------------------------
  child_level <- switch(s$level, round = 'district', district = 'ha', ha = 'team', team = 'day')
  ch_key <- switch(child_level, district = 'district', ha = 'health_area', team = 'team', day = 'day_no')
  units <- switch(child_level,
    district = base::sort(c(names(R$results), R$no_data)),
    ha = base::sort(base::unique(R$results[[s$district]]$summary$health_area)),
    team = base::sort(base::unique(c(rep$team, td$team))),
    day = base::sort(base::unique(c(rep$day_no[rep$reported], td$day_no))))
  if (child_level == 'team') units <- units[order(suppressWarnings(as.integer(sub('.* T([0-9]+)$', '\\1', units))), units)]
  children <- dplyr::bind_rows(lapply(units, function(u) {
    s2 <- switch(child_level, district = list(level = 'district', district = u), ha = list(level = 'ha', district = s$district, ha = u),
                 team = list(level = 'team', district = s$district, ha = s$ha, team = u), day = s)
    no_data <- child_level == 'district' && u %in% R$no_data
    if (child_level == 'day') {
      rr <- rep[rep$day_no == u, ]; t2 <- td[td$day_no == u, ]; cv <- .ana_team_cov(R, s$district, s$team, u); tg <- .ana_target(R, u)
      ex <- nrow(rr[rr$day_no %in% seq_len(R$plan_days), ])
    } else if (no_data) {
      rr <- rep[0, ]; t2 <- td[0, ]; cv <- c(geo = NA, pop = NA); tg <- target; ex <- 0
    } else {
      rr <- .ana_in(rep_p, s2); t2 <- .ana_in(td, s2)
      cv <- if (child_level == 'team') .ana_team_cov(R, s$district, u, dd) else .ana_cov(.ana_in(pr, s2), dd); tg <- target; ex <- nrow(rr)
    }
    nf <- nrow(t2)
    data.frame(key = as.character(u), name = if (child_level == 'day') sprintf('Day %d', u) else as.character(u),
               no_data = no_data, teams_expected = ex, teams_reported = if (ex) sum(rr$reported[rr$day_no %in% seq_len(R$plan_days)]) else NA_integer_,
               geo = cv[['geo']], pop = cv[['pop']], target = tg,
               outside = sum(t2$flag_ha | t2$flag_ta), short = sum(t2$short), route = sum(t2$route), team_days = nf,
               problems = sum(t2$flag_ha | t2$flag_ta) + sum(t2$short) + sum(t2$route) + if (ex) ex - sum(rr$reported) else 0,
               stringsAsFactors = FALSE)
  }))
  if (nrow(children)) children$problem_rate <- ifelse(children$team_days > 0, children$problems / pmax(children$team_days, children$teams_expected), NA_real_)

  # ---- problems, ranked ---------------------------------------------------------------------
  problems <- ana_problems(R, s, d, fl, children, child_level, target, dd)

  # ---- coverage by day against plan --------------------------------------------------------------
  progress <- if (s$level == 'team') dplyr::bind_rows(lapply(R$days$day_no[R$days$day_no <= last], function(k) {
      cv <- .ana_team_cov(R, s$district, s$team, k); data.frame(day_no = k, geo = cv[['geo']], pop = cv[['pop']]) }))
    else dplyr::bind_rows(lapply(R$days$day_no[R$days$day_no <= last], function(k) { cv <- .ana_cov(pr, k); data.frame(day_no = k, geo = cv[['geo']], pop = cv[['pop']]) }))
  progress$target <- R$days$target[match(progress$day_no, R$days$day_no)]

  list(scope = s, day = d, cov_day = dd, target = target, kpis = kpis, child_level = child_level, children = children,
       problems = problems, progress = progress, flags = fl, team_days = td)
}

#' Areas merged into one shape each, for drawing outlines: drawn health areas
#' can be stored as a mosaic of grid squares, whose every edge would otherwise
#' be drawn. `key`: the column naming each area. Kept per process.
.ana_dissolved <- new.env()
ana_dissolve <- function(x, key) {
  if (is.null(x) || !nrow(x)) return(x)
  k <- paste(key, nrow(x), paste(utils::head(x[[key]], 3), collapse = '|'), round(sum(sf::st_bbox(x)), 6))
  if (!is.null(.ana_dissolved[[k]])) return(.ana_dissolved[[k]])
  y <- suppressWarnings(sf::st_make_valid(x)) |> dplyr::group_by(dplyr::across(dplyr::all_of(key))) |> dplyr::summarise(.groups = 'drop')
  .ana_dissolved[[k]] <- y
  y
}

#' Each cell's state on the map. On one day: 'new' (first visited that day),
#' 'again' (visited before and again that day), 'before' (visited on earlier
#' days only) or 'not' (not visited yet). On all days (day = NA): 'visited' or
#' 'not' by the end of cov_day. `cells`: rows of a team_analytics() cells
#' table; `cell_days`: its cell_days (every day each cell had a valid point).
#' A visited area is 'under' (visited, inadequate coverage) when its total
#' time to date (all teams, all days to that day; cell_time) is under
#' min_rate minutes per under-5 of the area (TA_PARAMS$under_min_per_u5 = 1).
ana_cell_state <- function(cells, cell_days, day, cov_day, cell_time = NULL, min_rate = NA_real_) {
  f <- cells$first_day
  to <- if (is.na(day)) cov_day else day
  st <- if (is.na(day)) ifelse(!is.na(f) & f <= cov_day, 'visited', 'not') else {
    today <- cells$tgt_id %in% cell_days$tgt_id[cell_days$day_no == day]
    ifelse(is.na(f) | f > day, 'not', ifelse(f == day, 'new', ifelse(today, 'again', 'before')))
  }
  if (!is.null(cell_time) && !is.na(min_rate)) {
    t <- ana_cell_minutes(cells, cell_time, to)
    st[st != 'not' & t < min_rate * cells$u5_pop] <- 'under'
  }
  st
}
#' Minutes spent in each of `cells` to the end of day `to` (all teams).
ana_cell_minutes <- function(cells, cell_time, to) {
  ct <- cell_time[cell_time$day_no <= to, ]
  m <- tapply(ct$minutes, ct$tgt_id, sum)
  v <- as.numeric(m[cells$tgt_id]); v[is.na(v)] <- 0; v
}
ANA_CELL_DAY <- c('new', 'again', 'before', 'under', 'not')    # legend order on one day
ANA_CELL_ALL <- c('visited', 'under', 'not')                    # ... on all days
ANA_CELL <- list(new = list(col = '#0d366b', label = 'First visited this day'), again = list(col = '#3987e5', label = 'Visited before and again this day'),
                 before = list(col = '#b7d3f6', label = 'Visited on earlier days only'),
                 visited = list(col = '#3987e5', label = 'Visited'),
                 under = list(col = '#fab219', label = 'Visited, inadequate coverage (under 1 min per under-5)'),
                 not = list(col = '#e34948', label = 'Not visited yet'))

# --- Overview visuals: visits, working hours, problems by unit and day ------------------

.ana_short_ha <- function(x) sub(' (Health Center|Health Centre|Coordination Site|HC)$', '', x)
.ana_tno <- function(x) sub('^.* (T[0-9]+)$', '\\1', x)

#' The targeted areas of a level with their unit one level down (key) and,
#' for the chosen day, visit class (ana_cell_state). data.frame(key, tgt_id, u5_pop, first_day, class).
.ana_level_cells <- function(R, s, d) {
  dd <- if (is.na(d)) .ana_last_day(R) else d
  ds <- if (s$level == 'round') names(R$results) else s$district
  dplyr::bind_rows(lapply(ds, function(dn) {
    r <- R$results[[dn]]; c <- r$cells
    if (!is.null(s$ha)) c <- c[c$health_area == s$ha, ]
    key <- switch(s$level, round = rep(dn, nrow(c)), district = c$health_area,
                  ha = ifelse(is.na(.ta_no(c$team_area)), NA_character_, sprintf('%s T%d', c$health_area, .ta_no(c$team_area))),
                  team = rep(s$team, nrow(c)))
    if (s$level == 'team') { tm <- r$teams[r$teams$team == s$team, ][1, ]; c <- c[.ta_no(c$team_area) %in% tm$team_no & c$health_area == tm$health_area, ]; key <- rep(s$team, nrow(c)) }
    if (!nrow(c)) return(NULL)
    data.frame(key = key, tgt_id = c$tgt_id, u5_pop = c$u5_pop, first_day = c$first_day,
               class = unname(ana_cell_state(c, r$cell_days, d, dd, r$cell_time, R$under_rate)), stringsAsFactors = FALSE)
  }))
}

#' Share of targeted areas (geo) or under-5s (pop) in each visit class, per unit one level down.
ana_visits_by_unit <- function(R, s, d, metric = 'pop') {
  x <- .ana_level_cells(R, s, d)
  if (is.null(x) || !nrow(x) || s$level == 'team') return(NULL)
  x <- x[!is.na(x$key), ]
  if (!nrow(x)) return(NULL)
  x$w <- if (metric == 'geo') 1 else x$u5_pop
  out <- dplyr::summarise(dplyr::group_by(x, key, class), w = sum(w), .groups = 'drop')
  tot <- dplyr::summarise(dplyr::group_by(x, key), total = sum(w), .groups = 'drop')
  out <- dplyr::left_join(out, tot, by = 'key'); out$share <- out$w / pmax(out$total, 1e-9)
  out
}

#' Coverage by day for the level, split into what earlier days covered and what each day added.
ana_visits_by_day <- function(R, s, metric = 'pop') {
  x <- .ana_level_cells(R, s, NA_integer_)
  if (is.null(x) || !nrow(x)) return(NULL)
  w <- if (metric == 'geo') rep(1, nrow(x)) else x$u5_pop
  days <- R$days$day_no[R$days$day_no <= .ana_last_day(R)]
  data.frame(day_no = days,
             before = vapply(days, function(k) sum(w[!is.na(x$first_day) & x$first_day < k]), 0) / sum(w),
             new = vapply(days, function(k) sum(w[!is.na(x$first_day) & x$first_day == k]), 0) / sum(w),
             target = R$days$target[match(days, R$days$day_no)])
}

#' Active stretches (GPS points no more than active_gap_min apart) of the
#' level's teams, one row per stretch: row (the chart row: district at round
#' level, team below, day at team level), team, day_no, from, to (hours of
#' the day), flagged (that team-day started late, stopped early or was short).
ana_runs <- function(R, s, d) {
  p <- R$params
  ds <- if (s$level == 'round') names(R$results) else s$district
  out <- dplyr::bind_rows(lapply(ds, function(dn) {
    r <- R$results[[dn]]
    x <- r$points[!is.na(r$points$team) & r$points$team %in% r$teams$team[r$teams$role == 'area'], c('team', 'health_area', 'device_id', 'day_no', 'ts')]
    if (!is.null(s$ha)) x <- x[x$health_area %in% s$ha, ]
    if (!is.null(s$team)) x <- x[x$team %in% s$team, ]
    if (!is.na(d) && s$level != 'team') x <- x[x$day_no == d, ]
    if (!nrow(x)) return(NULL)
    x <- x[order(x$team, x$device_id, x$ts), ]
    n <- nrow(x)
    gap <- c(Inf, as.numeric(diff(x$ts), units = 'mins'))
    brk <- c(TRUE, x$team[-1] != x$team[-n] | x$device_id[-1] != x$device_id[-n] | x$day_no[-1] != x$day_no[-n]) | gap > p$active_gap_min
    x$run <- cumsum(brk)
    runs <- dplyr::summarise(dplyr::group_by(x, run, team, health_area, day_no), from = min(ts), to = max(ts), .groups = 'drop')
    runs$district <- dn
    runs
  }))
  if (is.null(out) || !nrow(out)) return(NULL)
  tod <- function(t) as.numeric(format(t, '%H', tz = ODK_TZ)) + as.numeric(format(t, '%M', tz = ODK_TZ)) / 60
  out$from_h <- tod(out$from); out$to_h <- tod(out$to)
  out <- out[out$to_h > out$from_h, ]
  act <- R$activity
  fl <- act$flag_low | act$flag_late | act$flag_early
  out$flagged <- paste(out$team, out$day_no) %in% paste(act$team[fl], act$day_no[fl])
  out$row <- switch(s$level, round = out$district, district = paste(.ana_short_ha(out$health_area), .ana_tno(out$team)),
                    ha = .ana_tno(out$team), team = sprintf('Day %d', out$day_no))
  out$key <- switch(s$level, round = out$district, district = out$team, ha = out$team, team = as.character(out$day_no))
  out
}

#' Working hours as a grid, for views with more than one day: rows = teams
#' (round level: districts), columns = days; each cell the hours active (round:
#' the median of the district's teams), first and last GPS, and whether it was
#' flagged (started late, stopped early or short; round: how many teams were).
ana_hours_grid <- function(R, s) {
  a <- .ana_in(R$activity, s)
  a <- a[a$day_no <= .ana_last_day(R), ]
  if (!nrow(a)) return(NULL)
  a$flag <- a$flag_low | a$flag_late | a$flag_early
  hm <- function(m) sprintf('%02d:%02d', as.integer(m %/% 60), as.integer(round(m %% 60)))
  why <- function(x) paste(c(if (x$flag_late) 'started late', if (x$flag_early) 'stopped early', if (x$flag_low) 'short day'), collapse = ', ')
  if (s$level == 'round') {
    g <- dplyr::summarise(dplyr::group_by(a, district, day_no), hours = stats::median(active_min) / 60, teams = dplyr::n(), flagged = sum(flag),
                          first = stats::median(first_min), last = stats::median(last_min), .groups = 'drop')
    g$key <- g$district; g$row <- g$district
    g$hover <- sprintf('<b>%s, day %d</b><br>%d teams; median %.1f h active, %s–%s<br>%d %s started late, stopped early or had a short day',
                       g$district, g$day_no, g$teams, g$hours, hm(g$first), hm(g$last), g$flagged, ifelse(g$flagged == 1, 'team', 'teams'))
    g$flag <- g$flagged > 0
  } else {
    g <- a
    g$hours <- g$active_min / 60; g$key <- g$team
    g$row <- if (s$level == 'district') paste(.ana_short_ha(g$health_area), .ana_tno(g$team)) else .ana_tno(g$team)
    g$hover <- sprintf('<b>%s, day %d</b><br>%.1f h active, first GPS %s, last %s%s', g$row, g$day_no, g$hours, hm(g$first_min), hm(g$last_min),
                       vapply(seq_len(nrow(g)), function(i) { w <- why(g[i, ]); if (nzchar(w)) paste0('<br><b>', w, '</b>') else '' }, ''))
  }
  g[, c('key', 'row', 'day_no', 'hours', 'flag', 'hover', if (s$level != 'round') c('district', 'health_area', 'team'))]
}

#' Problems by unit one level down (rows) and day (columns): the number of
#' team-days with any finding (at team level: the findings by kind). For the
#' "who and when" grid. data.frame(key, row, day_no, n, what).
ana_problem_grid <- function(R, s) {
  fl <- .ana_in(R$flags, s); fl <- fl[fl$check != 'progress' & !is.na(fl$team), ]
  days <- R$days$day_no[R$days$day_no <= .ana_last_day(R)]
  if (s$level == 'team') {
    kinds <- c(reporting = 'Teams reporting', location = 'Own area', activity = 'Timing', route = 'Route')
    g <- expand.grid(check = names(kinds), day_no = days, stringsAsFactors = FALSE)
    g$n <- vapply(seq_len(nrow(g)), function(i) sum(fl$check == g$check[i] & fl$day_no == g$day_no[i]), 0L)
    g$what <- vapply(seq_len(nrow(g)), function(i) paste(fl$detail[fl$check == g$check[i] & fl$day_no == g$day_no[i]], collapse = '<br>'), '')
    g$key <- as.character(g$day_no); g$row <- kinds[g$check]
    return(g)
  }
  unit <- switch(s$level, round = fl$district, district = fl$health_area, ha = fl$team)
  keys <- switch(s$level, round = base::sort(names(R$results)),
                 district = base::sort(base::unique(R$results[[s$district]]$summary$health_area)),
                 ha = { t <- base::unique(.ana_in(R$reporting, s)$team); t[order(suppressWarnings(as.integer(sub('.* T([0-9]+)$', '\\1', t))), t)] })
  g <- expand.grid(key = keys, day_no = days, stringsAsFactors = FALSE)
  td <- base::unique(data.frame(unit = unit, team = fl$team, day_no = fl$day_no))
  g$n <- vapply(seq_len(nrow(g)), function(i) sum(td$unit == g$key[i] & td$day_no == g$day_no[i]), 0L)
  g$what <- vapply(seq_len(nrow(g)), function(i) {
    x <- fl[unit == g$key[i] & fl$day_no == g$day_no[i], ]
    if (!nrow(x)) return('')
    k <- table(x$indicator); paste(sprintf('%d %s', as.integer(k), names(k)), collapse = '<br>') }, '')
  g$row <- switch(s$level, round = g$key, district = .ana_short_ha(g$key), ha = .ana_tno(g$key))
  g
}

#' The problems of a level, most serious first: data.frame(text, key (unit one
#' level down to open, or NA), check, weight).
ana_problems <- function(R, s, d, fl, children, child_level, target, dd) {
  out <- list()
  add <- function(text, key, check, weight) out[[length(out) + 1]] <<- data.frame(text = text, key = key, check = check, weight = weight, stringsAsFactors = FALSE)
  w <- c(reporting = 3, progress = 4, location = 2.5, activity = 1.5, route = 1)
  short_ha <- function(x) sub(' (Health Center|Health Centre|Coordination Site|HC)$', '', x)
  tno <- function(x) sub('^.* (T[0-9]+)$', '\\1', x)
  if (child_level == 'day') {
    # a team: each finding with what happened, by day
    fl <- fl[!is.na(fl$team), ]
    for (i in seq_len(nrow(fl))) add(if (fl$indicator[i] == 'no GPS') sprintf('Day %d: no GPS', fl$day_no[i]) else sprintf('Day %d %s: %s', fl$day_no[i], fl$indicator[i], fl$detail[i]), as.character(fl$day_no[i]), fl$check[i],
                                     w[[fl$check[i]]] - fl$day_no[i] / 100)
    if (length(out)) { o <- dplyr::bind_rows(out); return(o[order(-o$weight), ]) }
    return(data.frame(text = character(0), key = character(0), check = character(0), weight = numeric(0)))
  }
  ch <- children[!children$no_data, ]
  # coverage behind plan
  if (!is.na(target)) {
    b <- ch[!is.na(ch$pop) & (100 * ch$pop < 100 * target - R$params$behind_pts | 100 * ch$geo < 100 * target - R$params$behind_pts), ]
    if (child_level != 'team' && nrow(b)) for (i in seq_len(nrow(b)))
      add(sprintf('%s: pop %.0f%%, geo %.0f%% (plan %.0f%%)', short_ha(b$name[i]), 100 * b$pop[i], 100 * b$geo[i], 100 * target),
          b$key[i], 'progress', w[['progress']] + (100 * target - 100 * min(b$pop[i], b$geo[i])) / 10)
  }
  # visited targeted areas with inadequate coverage (under 1 min per under-5 to date), per unit
  lc <- .ana_level_cells(R, s, d)
  if (!is.null(lc) && any(lc$class == 'under')) {
    u <- lc[lc$class == 'under', ]
    if (all(is.na(u$key))) u$key <- if (!is.null(s$ha)) s$ha else NA_character_
    g <- dplyr::summarise(dplyr::group_by(u, key), n = dplyr::n(), u5 = sum(u5_pop), .groups = 'drop')
    for (i in seq_len(nrow(g)))
      add(sprintf('%s: %d %s visited with inadequate coverage, ~%s U5',
                  if (is.na(g$key[i])) 'Health area' else if (child_level == 'team' && grepl(' T[0-9]+$', g$key[i])) .ana_tno(g$key[i]) else .ana_short_ha(g$key[i]),
                  g$n[i], if (g$n[i] == 1) 'area' else 'areas', format(round(g$u5[i]), big.mark = ',')),
          if (child_level == 'team' && !is.na(g$key[i])) g$key[i] else if (child_level == 'team') NA_character_ else g$key[i], 'progress', 2 + g$n[i] / 20)
  }
  # findings grouped by unit and kind, each naming the worst cases and what happened
  fl <- fl[fl$check != 'progress', ]
  if (nrow(fl)) {
    fl$unit <- switch(child_level, district = fl$district, ha = fl$health_area, team = fl$team)
    # who each case is, seen from this level: "Basar T1" (round), "T1" (district), the day (health area)
    fl$who <- switch(child_level, district = paste(short_ha(fl$health_area), tno(fl$team)), ha = tno(fl$team), team = sprintf('d%d', fl$day_no))
    if (is.na(d) && child_level != 'team') fl$who <- sprintf('%s d%d', fl$who, fl$day_no)
    keys <- base::unique(fl[, c('unit', 'check', 'indicator')])
    for (i in seq_len(nrow(keys))) {
      x <- fl[fl$unit == keys$unit[i] & fl$indicator == keys$indicator[i], ]
      x <- x[order(-x$sev, x$day_no), ]
      n <- nrow(x); show <- utils::head(x, if (child_level == 'team') 4 else 3)
      # "who detail" per case (no GPS has no detail beyond who)
      cases <- paste(ifelse(show$indicator == 'no GPS', show$who, sprintf('%s %s', show$who, show$detail)), collapse = '; ')
      more <- if (n > nrow(show)) sprintf('; +%d', n - nrow(show)) else ''
      head_txt <- if (child_level == 'team') sprintf('%s %s', tno(keys$unit[i]), keys$indicator[i])
                  else sprintf('%s – %d %s %s', short_ha(keys$unit[i]), n, if (is.na(d)) 'team-days' else if (n == 1) 'team' else 'teams', keys$indicator[i])
      add(sprintf('%s: %s%s', head_txt, cases, more), keys$unit[i], keys$check[i], w[[keys$check[i]]] * n)
    }
  }
  if (!length(out)) return(data.frame(text = character(0), key = character(0), check = character(0), weight = numeric(0)))
  o <- dplyr::bind_rows(out)
  o[order(-o$weight), ]
}

#' One team's GPS for a day, as a track: points (in own health area / team area),
#' active segments and gaps, the longest stop. For the team map and timeline.
ana_team_track <- function(R, district, team, day_no) {
  r <- R$results[[district]]; p <- R$params
  x <- map_points(r$points[r$points$team %in% team & r$points$day_no %in% day_no, ])
  x <- x[order(x$device_id, x$ts), ]
  if (!nrow(x)) return(NULL)
  tm <- r$teams[r$teams$team == team, ][1, ]
  own_ta <- if (is.na(tm$team_no)) NA_character_ else { k <- r$cells$team_area[r$cells$health_area == tm$health_area & .ta_no(r$cells$team_area) %in% tm$team_no]; if (length(k)) k[1] else NA_character_ }
  x$own_ha <- x$ha_at %in% tm$health_area
  x$own_ta <- if (is.na(own_ta)) NA else x$ta_at %in% own_ta
  n <- nrow(x)
  same <- c(FALSE, x$device_id[-1] == x$device_id[-n] & x$day_no[-1] == x$day_no[-n])
  gap <- c(NA, as.numeric(diff(x$ts), units = 'mins')); gap[!same] <- NA
  seg <- data.frame(day_no = x$day_no[-1], from = x$ts[-n], to = x$ts[-1], lon0 = x$lon[-n], lat0 = x$lat[-n], lon1 = x$lon[-1], lat1 = x$lat[-1],
                    gap = gap[-1])[same[-1], ]
  seg$kind <- ifelse(seg$gap <= p$active_gap_min, 'active', ifelse(seg$gap > p$gap_max_min, 'long gap', 'gap'))
  # longest stop per day (within stop_m of its first point)
  xy <- sf::st_coordinates(sf::st_transform(sf::st_as_sf(x[, c('lon', 'lat')], coords = c('lon', 'lat'), crs = 4326), .utm_epsg(mean(x$lon), mean(x$lat))))
  stops <- dplyr::bind_rows(lapply(base::split(seq_len(n), x$day_no), function(i) {
    best <- c(0, i[1], i[1]); s0 <- i[1]
    for (j in i[-1]) {
      if (sqrt(sum((xy[j, ] - xy[s0, ])^2)) > p$stop_m || x$device_id[j] != x$device_id[s0]) s0 <- j
      else { m <- as.numeric(difftime(x$ts[j], x$ts[s0], units = 'mins')); if (m > best[1]) best <- c(m, s0, j) }
    }
    data.frame(day_no = x$day_no[i[1]], minutes = best[1], lon = x$lon[best[2]], lat = x$lat[best[2]], from = x$ts[best[2]], to = x$ts[best[3]])
  }))
  list(points = x, segments = seg, stops = stops, own_ta = own_ta, health_area = tm$health_area)
}
