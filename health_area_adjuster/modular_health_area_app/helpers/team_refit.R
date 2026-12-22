# =============================================================================
# What happens to published team maps when a district's health areas are
# published again. Replaces the old district-wide lock (published team maps
# used to block any health-area publish).
#
# For each published team map, its health area's outline in the version it
# was drawn on is compared with the outline in the version being published
# (matched by health_area_id, so a renamed health area is still the same one):
#   - unchanged (less than TEAM_REFIT_SAME of its area moved): kept, renamed
#     if the health area was renamed
#   - small change (less than TEAM_REFIT_MAX_HA): team areas refitted to the
#     new outline with clean_boundaries() -- ground outside is dropped, new
#     ground goes to the neighbouring team area -- and published again,
#     unless a team area would lose more than TEAM_REFIT_MAX_LOSS of itself
#   - larger change, split, merge, a team area lost: unpublished, kept as a
#     draft for its owner to redraw
#   - health area no longer in the new version: unpublished
#
# plan_team_refit() works this out (no writes) so the user can see a summary
# first; db_publish_version() (mod_db_v2.R) applies it in the same
# transaction as the health-area publish.
# =============================================================================

TEAM_REFIT_SAME     <- 0.001   # share of the health area that moved: below this, "unchanged"
TEAM_REFIT_MAX_HA   <- 0.10    # at or above this, team map unpublished
TEAM_REFIT_MAX_LOSS <- 0.25    # a team area losing more than this: unpublished

.tr_sf <- function(txt) {
  if (is.null(txt) || is.na(txt) || !nzchar(txt)) return(NULL)
  tryCatch(geojsonsf::geojson_sf(txt), error = function(e) NULL)
}

# One health area's outline (EPSG:4326 sfc), or NULL
.tr_area <- function(x, name) {
  if (is.null(x) || !'dfa_name' %in% names(x)) return(NULL)
  g <- sf::st_geometry(x)[as.character(x$dfa_name) == name]
  if (!length(g)) return(NULL)
  suppressMessages(sf::st_union(sf::st_make_valid(sf::st_transform(g, 4326))))
}

.tr_utm <- function(g) {
  ctr <- colMeans(matrix(sf::st_bbox(sf::st_transform(g, 4326)), 2, byrow = TRUE))
  (if (ctr[2] < 0) 32700L else 32600L) + as.integer(floor((ctr[1] + 180) / 6) + 1)
}

.tr_empty_plan <- function(version_id) list(
  to_version_id = as.integer(version_id), from_version_id = NA_integer_, refits = list(),
  rows = data.frame(team_version_id = integer(0), old_name = character(0), new_name = character(0),
                    action = character(0), reason = character(0), stringsAsFactors = FALSE))

#' What publishing health-area version `version_id` would do to the district's
#' published team maps. Returns list(to_version_id, from_version_id (the
#' currently published version, or NA), rows = one per published team map
#' with action keep / rename / refit / unpublish and a reason, refits = list
#' keyed by team_version_id of the refitted team areas (sf, EPSG:4326)).
#' progress: optional function(i, n) called per team map.
plan_team_refit <- function(pool, version_id, progress = NULL) {
  plan <- .tr_empty_plan(version_id)
  tgt <- .db_query(pool, "
    SELECT campaign_id, district_name, COALESCE(smoothed_dfa_sf, saved_dfa_sf)::text g, health_area_ids::text ids
    FROM mapping_versions WHERE version_id = ?v", list(v = as.integer(version_id)))
  if (!nrow(tgt)) return(plan)
  cur <- .db_query(pool, "
    SELECT version_id FROM mapping_versions
    WHERE campaign_id = ?c AND district_name = ?d AND is_shared = TRUE AND archived_at IS NULL",
    list(c = tgt$campaign_id[1], d = tgt$district_name[1]))
  if (nrow(cur)) plan$from_version_id <- as.integer(cur$version_id[1])
  teams <- .db_query(pool, paste0("
    SELECT t.team_version_id, t.health_area_name, t.health_area_id, t.based_on_health_area_version_id AS b,
           COALESCE(t.smoothed_team_sf, t.saved_team_sf)::text g
    FROM team_area_versions t JOIN campaigns c ON c.campaign_id = t.campaign_id
    WHERE t.campaign_id = ?c AND t.district_name = ?d AND t.is_shared = TRUE AND t.archived_at IS NULL
      AND ", .TEAM_AREAS_ON_SQL, "
    ORDER BY t.health_area_name"), list(c = tgt$campaign_id[1], d = tgt$district_name[1]))
  teams <- teams[as.integer(teams$b) != as.integer(version_id), , drop = FALSE]   # already drawn on it
  if (!nrow(teams)) return(plan)

  new_sf  <- .tr_sf(tgt$g[1])
  new_ids <- .from_json_db(tgt$ids[1]) %||% list()
  id_of   <- vapply(new_ids, function(o) as.character(o$health_area_id %||% NA_character_)[1], character(1))
  old_g   <- list()   # outlines of the versions the team maps were drawn on, read once each
  old_sf  <- function(b) {
    k <- as.character(b)
    if (is.null(old_g[[k]])) old_g[[k]] <<- .tr_sf(.db_query(pool,
      "SELECT COALESCE(smoothed_dfa_sf, saved_dfa_sf)::text g FROM mapping_versions WHERE version_id = ?v",
      list(v = as.integer(b)))$g[1]) %||% FALSE
    if (isFALSE(old_g[[k]])) NULL else old_g[[k]]
  }

  old_s2 <- suppressMessages(sf::sf_use_s2(FALSE)); on.exit(suppressMessages(sf::sf_use_s2(old_s2)))
  rows <- vector('list', nrow(teams))
  for (i in seq_len(nrow(teams))) {
    if (is.function(progress)) progress(i, nrow(teams))
    t <- teams[i, ]; old_name <- t$health_area_name
    row <- function(new_name, action, reason) data.frame(team_version_id = as.integer(t$team_version_id),
      old_name = old_name, new_name = new_name %||% NA_character_, action = action, reason = reason, stringsAsFactors = FALSE)
    # Same health area in the new version: by ID, else by name
    new_name <- if (!is.na(t$health_area_id) && any(id_of %in% t$health_area_id)) names(id_of)[match(t$health_area_id, id_of)]
                else if (!is.null(new_sf) && old_name %in% new_sf$dfa_name) old_name else NA_character_
    if (is.na(new_name)) { rows[[i]] <- row(NA, 'unpublish', 'health area removed'); next }
    og <- .tr_area(old_sf(t$b), old_name); ng <- .tr_area(new_sf, new_name)
    if (is.null(og) || is.null(ng)) { rows[[i]] <- row(new_name, 'unpublish', 'outline not found'); next }
    crs <- .tr_utm(ng); ou <- sf::st_transform(og, crs); nu <- sf::st_transform(ng, crs)
    a_old <- as.numeric(sf::st_area(ou))
    moved <- suppressWarnings(as.numeric(sf::st_area(sf::st_sym_difference(ou, nu)))) / max(a_old, 1)
    if (!length(moved)) moved <- 0
    renamed <- !identical(new_name, old_name)
    if (moved < TEAM_REFIT_SAME) { rows[[i]] <- row(new_name, if (renamed) 'rename' else 'keep', if (renamed) 'renamed' else 'unchanged'); next }
    if (moved >= TEAM_REFIT_MAX_HA) {
      rows[[i]] <- row(new_name, 'unpublish', sprintf('outline changed by %s%%', formatC(100 * moved, format = 'f', digits = 0))); next
    }
    tm <- .tr_sf(t$g)
    cl <- if (!is.null(tm) && 'dfa_name' %in% names(tm)) tryCatch(suppressMessages(suppressWarnings(
      clean_boundaries(sf::st_transform(tm, 4326)[, 'dfa_name'], sf::st_sf(geometry = ng)))), error = function(e) NULL)
    if (is.null(cl) || !nrow(cl)) { rows[[i]] <- row(new_name, 'unpublish', 'team areas could not be refitted'); next }
    # How much of itself each team area keeps
    tu <- sf::st_transform(sf::st_make_valid(tm), crs); cu <- sf::st_transform(cl, crs)
    loss <- vapply(seq_len(nrow(tu)), function(j) {
      k <- which(as.character(cu$dfa_name) == as.character(tu$dfa_name[j])); a <- as.numeric(sf::st_area(tu[j, ]))
      if (!length(k) || a <= 0) return(1)
      1 - sum(as.numeric(sf::st_area(suppressWarnings(sf::st_intersection(sf::st_geometry(tu[j, ]), sf::st_geometry(cu[k, ])))))) / a
    }, numeric(1))
    if (any(loss > TEAM_REFIT_MAX_LOSS)) {
      j <- which.max(loss)
      rows[[i]] <- row(new_name, 'unpublish', sprintf('%s would lose %s%%', tu$dfa_name[j], formatC(100 * loss[j], format = 'f', digits = 0))); next
    }
    k <- match(as.character(cl$dfa_name), as.character(tm$dfa_name))
    plan$refits[[as.character(t$team_version_id)]] <- sf::st_sf(sf::st_drop_geometry(tm)[k, , drop = FALSE], geometry = sf::st_geometry(cl))
    rows[[i]] <- row(new_name, 'refit', sprintf('outline changed by %s%%', formatC(100 * moved, format = 'f', digits = 1)))
  }
  plan$rows <- do.call(rbind, rows)
  plan
}

#' The summary shown before publishing; NULL when no team map is affected.
team_plan_summary_ui <- function(plan) {
  r <- plan$rows
  if (is.null(r) || !nrow(r) || all(r$action == 'keep')) return(NULL)
  item <- function(a, fmt) { x <- r[r$action == a, , drop = FALSE]; if (!nrow(x)) return(NULL)
    lapply(seq_len(nrow(x)), function(i) tags$li(fmt(x[i, ]))) }
  section <- function(title, a, fmt) { li <- item(a, fmt); if (is.null(li)) NULL else tagList(tags$p(style = 'margin:8px 0 2px;', tags$strong(title)), tags$ul(style = 'margin:0;padding-left:18px;', li)) }
  tagList(
    tags$p(style = 'margin:10px 0 0;', 'Published team maps in this district:'),
    section('Refitted to the new outline, stay published', 'refit', function(x) paste0(x$new_name, ' (', x$reason, ')')),
    section('Renamed', 'rename', function(x) paste0(x$old_name, ' \u2192 ', x$new_name)),
    section('Unpublished, kept as drafts to redraw', 'unpublish', function(x) paste0(x$old_name, ' (', x$reason, ')')),
    if (any(r$action == 'keep')) tags$p(style = 'margin:8px 0 0;color:#64748b;', sprintf('%d unchanged, kept as they are.', sum(r$action == 'keep')))
  )
}

#' Applies a plan inside db_publish_version()'s transaction (conn). Refitted
#' team maps become new versions (same owner, submitted_by = actor) so the
#' one published before stays in the history.
.apply_team_plan <- function(conn, plan, actor = NULL) {
  r <- plan$rows; if (is.null(r) || !nrow(r)) return(invisible(NULL))
  still <- DBI::dbGetQuery(conn, sprintf("SELECT team_version_id FROM team_area_versions WHERE is_shared = TRUE AND team_version_id IN (%s)",
                                         paste(as.integer(r$team_version_id), collapse = ',')))$team_version_id
  if (!all(r$team_version_id %in% still)) stop('Team maps in this district changed while you were reviewing. Please publish again.')
  to <- as.integer(plan$to_version_id)
  for (i in seq_len(nrow(r))) {
    id <- as.integer(r$team_version_id[i])
    if (r$action[i] %in% c('keep', 'rename')) {
      DBI::dbExecute(conn, "UPDATE team_area_versions SET based_on_health_area_version_id = $1, health_area_name = $2, last_updated_at = NOW()
                            WHERE team_version_id = $3", list(to, r$new_name[i], id))
    } else if (r$action[i] == 'unpublish') {
      DBI::dbExecute(conn, "UPDATE team_area_versions SET is_shared = FALSE, last_updated_at = NOW() WHERE team_version_id = $1", list(id))
    } else if (r$action[i] == 'refit') {
      src <- DBI::dbGetQuery(conn, "SELECT owner_username, campaign_id, district_name FROM team_area_versions WHERE team_version_id = $1", list(id))
      ver <- .next_team_version_number(conn, src$owner_username[1], src$campaign_id[1], src$district_name[1], r$new_name[i])
      js  <- .to_json_for_db(plan$refits[[as.character(id)]])
      if (is.na(js)) stop('could not store a refitted team map')
      # No painting (current_team_assignments): the team tab rebuilds it from
      # these outlines on the new health-area grid. WorldPop per team is
      # recomputed when read (NULL = not stored).
      DBI::dbExecute(conn, "
        INSERT INTO team_area_versions (
          owner_username, campaign_id, district_name, health_area_name,
          based_on_health_area_version_id, version_number, branched_from_id, submitted_by,
          saved_team_sf, team_names, current_team_assignments, smoothed_team_sf, smoothing_generated_at,
          team_field_pop_overrides, team_worldpop_pop, health_area_id, facility_id, team_ids, paint_grid_spec,
          is_shared, shared_at)
        SELECT owner_username, campaign_id, district_name, $2, $3, $4, team_version_id, COALESCE($5, submitted_by),
               CAST($6 AS jsonb), team_names, NULL, CAST($6 AS jsonb), NOW(),
               team_field_pop_overrides, NULL, health_area_id, facility_id, team_ids, paint_grid_spec,
               TRUE, NOW()
        FROM team_area_versions WHERE team_version_id = $1",
        list(id, r$new_name[i], to, ver, actor %||% NA_character_, js))
      DBI::dbExecute(conn, "UPDATE team_area_versions SET is_shared = FALSE, last_updated_at = NOW() WHERE team_version_id = $1", list(id))
    }
  }
  invisible(NULL)
}
