# Checks on the November maps as they are stored now.
check_health_areas <- function(H) do.call(rbind, lapply(seq_len(nrow(H)), function(i) {
  h <- H[i, ]; map <- read_shape(h$outline); canvas <- read_shape(h$canvas); nm <- js_vec(h$dfa_names)
  r <- map_results('Stored health areas', h$district_name, measure(map, canvas, read_sites(h$sites)), 6L)
  # painted cells vs outline: how much of the painting agrees with the stored outline
  g <- ha_grid(canvas, h$paint_grid_spec); cells <- js_vec(h$current_assignments)
  same <- if (length(cells) == nrow(g)) mean(cells == team_assignments_from_shapes(g, map)) else NA
  real <- setdiff(nm, EXTRA); tt <- if (is.na(h$team_targets)) list() else js_json(h$team_targets)
  # population shares: the areas' scaled figures add up to the district's field figure
  wp <- if (is.na(h$dfa_worldpop_pop)) NULL else vapply(js_json(h$dfa_worldpop_pop), function(v) as.numeric(v[[1]] %||% NA), 0)
  snap <- list(scope_target_pop = h$scope_target_pop, scope_worldpop_pop = h$scope_worldpop_pop, dfa_worldpop_pop = as.list(wp))
  k <- if (length(wp)) tryCatch(scope_pop_scale(snap, 10L), error = function(e) NA_real_) else NA_real_
  rbind(r,
    result('Stored health areas - painting matches outline', h$district_name, !is.na(same) && same >= .98,
           if (is.na(same)) sprintf('%d cells stored, grid has %d', length(cells), nrow(g)) else sprintf('%.1f%%', 100 * same), 3L),
    result('Stored health areas - one version of the outline', h$district_name, !isTRUE(h$two_outlines_differ), '', 3L),
    result('Stored health areas - names and shapes agree', h$district_name, setequal(real, setdiff(map$dfa_name, EXTRA)), '', 3L),
    if (!is.na(k)) result('Population - areas add up to field figure', h$district_name,
                          abs(sum(wp[names(wp) != 'Unpopulated'], na.rm = TRUE) * k - h$scope_target_pop) < 1, '', 6L)) }))

check_teams <- function(T, H) do.call(rbind, lapply(seq_len(nrow(T)), function(i) {
  t <- T[i, ]; item <- paste(t$district_name, '/', t$health_area_name)
  h <- H[H$version_id == t$based_on_health_area_version_id, ]; if (!nrow(h)) return(result('Team maps - drawn on the published health areas', item, FALSE, '', 5L))
  ha <- read_shape(h$outline); ha <- ha[ha$dfa_name == t$health_area_name, ]
  if (!nrow(ha)) return(result('Team maps - health area exists', item, FALSE, '', 5L))
  map <- read_shape(t$outline); real <- setdiff(js_vec(t$team_names), EXTRA)
  tt <- js_json(h$team_targets %||% '{}')[[t$health_area_name]]; req <- suppressWarnings(as.numeric(unlist(tt$requested_teams)[1])); if (!length(req)) req <- NA_real_  # no team target stored
  # numbering: consecutive team areas (1-2, 2-3, ...) share a border
  no <- suppressWarnings(as.integer(sub('^\\D*([0-9]+)\\D*$', '\\1', real))); next_to <- NA
  if (length(real) > 1 && !anyNA(no) && !anyDuplicated(no)) quiet({ o <- real[order(no)]; crs <- utm_for(ha)
    g <- lapply(o, function(n) to_utm(map[map$dfa_name == n, ], crs))
    next_to <- mean(vapply(seq_len(length(o) - 1), function(k) as.numeric(sf::st_distance(g[[k]], g[[k + 1]])) < 5, TRUE)) })
  rbind(map_results('Stored team maps', item, measure(map, ha), 6L),
    result('Stored team maps - every listed team has an area', item, setequal(real, setdiff(map$dfa_name, EXTRA)), '', 3L),
    if (!is.na(req)) result('Stored team maps - as many teams as requested', item, length(real) == req, sprintf('%d drawn, %g requested', length(real), req), 6L),
    result('Naming - called "Team area N"', item, all(grepl('^Team area [0-9]+$', real)), '', 3L),
    if (!is.na(next_to)) result('Numbering - next number is next door', item, next_to == 1, sprintf('%.0f%% of steps', 100 * next_to), 3L)) }))
