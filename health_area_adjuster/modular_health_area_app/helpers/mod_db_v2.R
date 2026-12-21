# =============================================================================
# mod_db_v2.R  —  Database connection + all read/write helpers (v2 schema)
#
# Replaces mod_db.R. Built fresh against create_db_v2.R rather than adapted
# in place — the ownership/publish/branch model is a different paradigm from
# the old single-lineage-per-district version chain, not a variation of it.
#
# Core concepts:
#   - Every row in mapping_versions is OWNED by a user. Users are never
#     scoped to specific districts.
#   - A user's own versions are always editable by them, published or not.
#     Editing a version that is_shared = TRUE forks a NEW row instead of
#     mutating the shared one in place (db_submit_stage_v2 handles this).
#   - Publishing (db_publish_version) is a transaction: unshare whatever was
#     previously shared for that (district_name, campaign_id), then mark the
#     new version shared. Never more than one shared version per
#     district+campaign at a time.
#   - "Branch from a shared version" and "carry forward from a prior
#     campaign" are the same underlying operation (db_branch_version) — the
#     source version's campaign_id may differ from the new version's.
#   - Facilities/boundary snapshots are locked once (at first facilities-
#     stage submit, or explicit refresh) and never silently re-fetched.
#   - No practice/actual mode. No user_districts / district scoping.
#
#   - TEAM AREAS ARE A SEPARATE TABLE (team_area_versions), SECTION 13+
#     below — not columns on mapping_versions. Independently versioned and
#     published per (owner, campaign, district, health_area_name), pinned
#     to a specific health-area version via based_on_health_area_version_id.
#     Team areas can ONLY ever be drawn against a district's CURRENT
#     health-area version — no branch/carry-forward choice at that level,
#     unlike mapping_versions. See db_create_team_area_draft().
#   - LOCKING: once any health area in a district has a current
#     (is_shared=TRUE) team-area version, db_publish_version() refuses
#     UNCONDITIONALLY for the WHOLE district — no admin override. To
#     publish a different health-area version, the current team-area
#     version(s) must first be unshared (db_unshare_team_area_version()),
#     an explicit admin action, not an automatic swap. See
#     db_district_has_locked_team_areas().
#   - STALENESS: a team-area version is stale when its
#     based_on_health_area_version_id no longer matches the district's
#     current shared mapping_versions.version_id. Checked uniformly for
#     published AND unpublished/draft rows — see
#     db_check_team_area_staleness() — both at draft-open time (caller's
#     responsibility) and again, authoritatively, inside
#     db_publish_team_area() itself. There is no reconciliation: a stale
#     version simply can't be published as current until its pinned
#     health-area version is made current again.
#   - CAMPAIGN_DISTRICTS: campaigns no longer implicitly apply to every
#     district — see SECTION 14.
# =============================================================================

library(pool)
library(DBI)
library(RPostgres)


# =============================================================================
# Connection pool (unchanged from mod_db.R)
# =============================================================================

db_connect <- function() {
  pool::dbPool(
    drv      = RPostgres::Postgres(),
    host     = Sys.getenv('DB_HOST'),
    port     = as.integer(Sys.getenv('DB_PORT', '5432')),
    dbname   = Sys.getenv('DB_NAME'),
    user     = Sys.getenv('DB_USER'),
    password = Sys.getenv('DB_PASSWORD'),
    sslmode  = Sys.getenv('DB_SSL', 'require'),
    minSize  = 1L,
    maxSize  = 5L,
    idleTimeout = 300000L
  )
}

.db_query <- function(pool, sql, params = list()) {
  conn <- pool::poolCheckout(pool)
  on.exit(pool::poolReturn(conn))
  DBI::dbGetQuery(conn, DBI::sqlInterpolate(conn, sql, .dots = params))
}

.db_execute <- function(pool, sql, params = list()) {
  conn <- pool::poolCheckout(pool)
  on.exit(pool::poolReturn(conn))
  DBI::dbExecute(conn, DBI::sqlInterpolate(conn, sql, .dots = params))
}


# =============================================================================
# Drafts: unsubmitted work on a map, one per person, map kind and version
# (helpers/boundary_editor.R). key = list(kind, version_id, username).
# =============================================================================
MAP_AUTOSAVES_DDL <- "CREATE TABLE IF NOT EXISTS map_autosaves (
    kind text NOT NULL, version_id integer NOT NULL, username text NOT NULL,
    saved_at timestamptz NOT NULL DEFAULT NOW(), state text NOT NULL,
    PRIMARY KEY (kind, version_id, username))"

#' Returns when it was stored, in milliseconds since 1970 (for the browser).
db_put_autosave <- function(pool, key, state) {
  txt <- gsub('\n', '', jsonlite::base64_enc(memCompress(serialize(state, NULL), 'gzip')), fixed = TRUE)
  .db_query(pool, "
    INSERT INTO map_autosaves (kind, version_id, username, saved_at, state) VALUES (?k, ?v, ?u, NOW(), ?s)
    ON CONFLICT (kind, version_id, username) DO UPDATE SET saved_at = NOW(), state = EXCLUDED.state
    RETURNING EXTRACT(EPOCH FROM saved_at)::float8 * 1000 AS at",
    list(k = key$kind, v = as.integer(key$version_id), u = key$username, s = txt))$at
}

db_get_autosave <- function(pool, key) {
  r <- .db_query(pool, "SELECT EXTRACT(EPOCH FROM saved_at)::float8 * 1000 AS at, state FROM map_autosaves
    WHERE kind = ?k AND version_id = ?v AND username = ?u", list(k = key$kind, v = as.integer(key$version_id), u = key$username))
  if (!nrow(r)) return(NULL)
  list(at = r$at, state = unserialize(memDecompress(jsonlite::base64_dec(r$state), 'gzip')))
}

db_delete_autosave <- function(pool, key)
  .db_execute(pool, "DELETE FROM map_autosaves WHERE kind = ?k AND version_id = ?v AND username = ?u",
              list(k = key$kind, v = as.integer(key$version_id), u = key$username))


# =============================================================================
# SECTION 1: Users  (district scoping removed — any user, any district)
# =============================================================================

db_get_users <- function(pool) {
  .db_query(pool, "SELECT username, password, display_name, role FROM users ORDER BY username")
}

db_validate_credentials <- function(pool, uname, pword) {
  row <- .db_query(pool,
                   "SELECT username, display_name, role, password FROM users
                    WHERE username = ?u",
                   list(u = uname))
  if (nrow(row) == 0) return(NULL)
  stored <- row$password[1L]
  valid <- if (startsWith(stored, '$2')) {
    tryCatch(bcrypt::checkpw(pword, stored), error = function(e) FALSE)
  } else {
    identical(pword, stored)
  }
  if (!isTRUE(valid)) return(NULL)
  # Legacy plaintext password: still accepted, but replaced with a bcrypt
  # hash now that we know it's correct, so it doesn't stay stored in clear.
  if (!startsWith(stored, '$2'))
    tryCatch(.db_execute(pool, "UPDATE users SET password = ?p, updated_at = NOW() WHERE username = ?u",
                         list(p = bcrypt::hashpw(pword), u = uname)),
             error = function(e) cat('[db] password rehash failed for', uname, ':', conditionMessage(e), '\n'))
  row[1L, c('username', 'display_name', 'role')]
}

db_upsert_user <- function(pool, username, password, display_name, role) {
  if (nzchar(password %||% '')) {
    hashed <- bcrypt::hashpw(password)
    conn   <- pool::poolCheckout(pool)
    on.exit(pool::poolReturn(conn))
    DBI::dbExecute(conn, "
      INSERT INTO users (username, password, display_name, role, updated_at)
      VALUES ($1, $2, $3, $4, NOW())
      ON CONFLICT (username) DO UPDATE SET
        password      = EXCLUDED.password,
        display_name  = EXCLUDED.display_name,
        role          = EXCLUDED.role,
        updated_at    = NOW()
    ", list(username, hashed, display_name, role))
  } else {
    .db_execute(pool, "
      UPDATE users SET display_name = ?dn, role = ?r, updated_at = NOW()
      WHERE username = ?u
    ", list(dn = display_name, r = role, u = username))
  }
}

db_delete_user <- function(pool, username) {
  .db_execute(pool, "DELETE FROM users WHERE username = ?u", list(u = username))
}


# =============================================================================
# SECTION 2: Campaigns  (admin-created, shared across all users)
# =============================================================================

# Whether campaign row `c` maps team areas. Read through to_jsonb() so a
# database without the team_areas_enabled column yet counts as on.
.TEAM_AREAS_ON_SQL <- "COALESCE((to_jsonb(c)->>'team_areas_enabled')::boolean, TRUE)"

# Is the team_areas_enabled column there? Only the owner of the campaigns table
# can add it (scripts/create_db_v2.R). Without it every campaign has team areas.
.has_team_areas_column <- function(pool) {
  nrow(.db_query(pool, "SELECT 1 FROM pg_attribute WHERE attrelid = 'campaigns'::regclass
                        AND attname = 'team_areas_enabled' AND NOT attisdropped")) > 0
}

db_get_campaigns <- function(pool, active_only = TRUE) {
  sql <- paste0("SELECT campaign_id, campaign_name, description, start_date, boundary_set, created_by, created_at, is_active, ",
                .TEAM_AREAS_ON_SQL, " AS team_areas_enabled
          FROM campaigns c")
  if (active_only) sql <- paste(sql, "WHERE is_active = TRUE")
  sql <- paste(sql, "ORDER BY start_date DESC NULLS LAST, created_at DESC")   # practice campaign (no date) last
  tryCatch(.db_query(pool, sql), error = function(e) { cat('[db] get_campaigns error:', e$message, '\n'); NULL })
}

#' start_date is required (a Date or "YYYY-MM-DD"). It decides which prior
#' campaign a district is carried forward from -- see
#' db_get_carry_forward_source().
#'
#' The campaign's district boundary set is whichever set is current at
#' creation (boundary_sets.is_current) and never changes afterwards on its
#' own -- loading a newer set later doesn't move existing campaigns.
db_create_campaign <- function(pool, campaign_name, description, created_by, start_date, team_areas_enabled = FALSE) {
  tryCatch({
    start_date <- as.Date(start_date)
    if (length(start_date) != 1 || is.na(start_date)) stop('start_date is required')
    cur_set <- .db_query(pool, "SELECT set_label FROM boundary_sets WHERE is_current")
    if (nrow(cur_set) == 0) stop('no boundary set is marked current')
    vals <- list(n = campaign_name, d = description %||% NA_character_, u = created_by, s = format(start_date))
    has_col <- .has_team_areas_column(pool)
    if (has_col) vals$t <- isTRUE(team_areas_enabled)
    row <- .db_query(pool, sprintf("
      INSERT INTO campaigns (campaign_name, description, created_by, start_date, boundary_set%s)
      VALUES (?n, ?d, ?u, ?s, (SELECT set_label FROM boundary_sets WHERE is_current)%s)
      RETURNING campaign_id
    ", if (has_col) ', team_areas_enabled' else '', if (has_col) ', ?t' else ''), vals)
    as.integer(row$campaign_id[1])
  }, error = function(e) { cat('[db] create_campaign error:', e$message, '\n'); NULL })
}

#' Does this campaign map team areas? TRUE when unknown.
db_campaign_has_team_areas <- function(pool, campaign_id) {
  if (is.null(campaign_id) || length(campaign_id) != 1 || is.na(campaign_id)) return(TRUE)
  r <- tryCatch(.db_query(pool, paste0("SELECT ", .TEAM_AREAS_ON_SQL, " AS on_ FROM campaigns c WHERE campaign_id = ?c"),
                          list(c = as.integer(campaign_id))),
                error = function(e) { cat('[db] campaign_has_team_areas error:', e$message, '\n'); NULL })
  is.null(r) || nrow(r) == 0 || isTRUE(r$on_[1])
}

#' Turn team areas on or off for a campaign. Off hides them and stops them
#' blocking health-area publishing; nothing is deleted. Health areas may
#' have been republished while off, so turning back on unpublishes (keeps
#' as drafts) any team map not drawn on the current health-area version.
#' Returns how many were unpublished.
db_set_campaign_team_areas <- function(pool, campaign_id, enabled) {
  if (!.has_team_areas_column(pool)) stop('the database is not set up for this setting yet.')
  conn <- pool::poolCheckout(pool)
  on.exit(pool::poolReturn(conn))
  cid <- as.integer(campaign_id)
  tryCatch({
    DBI::dbBegin(conn)
    DBI::dbExecute(conn, "UPDATE campaigns SET team_areas_enabled = $1 WHERE campaign_id = $2",
                   list(isTRUE(enabled), cid))
    n <- if (!isTRUE(enabled)) 0L else DBI::dbExecute(conn, "
      UPDATE team_area_versions t SET is_shared = FALSE, last_updated_at = NOW()
      WHERE t.campaign_id = $1 AND t.is_shared = TRUE
        AND NOT EXISTS (SELECT 1 FROM mapping_versions m
                        WHERE m.version_id = t.based_on_health_area_version_id
                          AND m.is_shared = TRUE AND m.archived_at IS NULL)
    ", list(cid))
    DBI::dbCommit(conn)
    as.integer(n)
  }, error = function(e) {
    tryCatch(DBI::dbRollback(conn), error = function(e2) NULL)
    stop(e)
  })
}

#' Change a campaign's name, start date and description. The start date may
#' only be left blank if it already was (the practice campaign has none). The
#' district boundary set can't be changed: maps are drawn on it.
db_update_campaign <- function(pool, campaign_id, campaign_name, start_date, description = '') {
  nm <- trimws(campaign_name %||% ''); if (!nzchar(nm)) stop('Campaign name is required.')
  sd <- if (length(start_date) == 1 && !is.na(start_date)) format(as.Date(start_date)) else NA_character_
  n <- .db_execute(pool, "
    UPDATE campaigns SET campaign_name = ?n, description = ?d, start_date = CAST(?s AS date)
    WHERE campaign_id = ?c AND (CAST(?s AS date) IS NOT NULL OR start_date IS NULL)",
    list(n = nm, d = trimws(description %||% ''), s = sd, c = as.integer(campaign_id)))
  if (!isTRUE(n == 1)) stop('Start date is required.')
  invisible(TRUE)
}

db_set_campaign_active <- function(pool, campaign_id, is_active) {
  .db_execute(pool, "UPDATE campaigns SET is_active = ?a WHERE campaign_id = ?c",
              list(a = is_active, c = as.integer(campaign_id)))
}


# =============================================================================
# SECTION 3: JSON helpers  (unchanged from mod_db.R)
# =============================================================================

.to_json_for_db <- function(x) {
  if (is.null(x)) return(NA_character_)
  if (inherits(x, 'sf') || inherits(x, 'sfc')) {
    # Stored boundaries must be valid on the sphere too, not just on a flat
    # map -- see s2_repair_polygons() (app_helpers.R).
    x <- tryCatch(s2_repair_polygons(x, 'save to database'), error = function(e) x)
    tryCatch(geojsonsf::sf_geojson(x), error = function(e) NA_character_)
  } else {
    tryCatch(jsonlite::toJSON(x, auto_unbox = TRUE, null = 'null'),
             error = function(e) NA_character_)
  }
}

.from_json_sf_db <- function(x) {
  if (is.na(x) || !nzchar(x)) return(NULL)
  tryCatch(geojsonsf::geojson_sf(x), error = function(e) NULL)
}

.from_json_db <- function(x) {
  if (is.na(x) || !nzchar(x)) return(NULL)
  tryCatch(jsonlite::fromJSON(x, simplifyVector = FALSE), error = function(e) NULL)
}

.from_json_vec_db <- function(x) {
  if (is.na(x) || !nzchar(x)) return(NULL)
  tryCatch(jsonlite::fromJSON(x, simplifyVector = TRUE), error = function(e) NULL)
}

.from_json_df_db <- function(x) {
  if (is.na(x) || !nzchar(x)) return(NULL)
  tryCatch(
    as.data.frame(jsonlite::fromJSON(x, simplifyVector = TRUE, simplifyDataFrame = TRUE),
                  stringsAsFactors = FALSE),
    error = function(e) NULL
  )
}


# =============================================================================
# SECTION 4: Row (de)serialisers
# =============================================================================

# Metadata-only column list (no blobs) — for pickers/history tables
.mv_meta_cols <- paste(
  "version_id, owner_username, campaign_id, district_name, version_number,",
  "branched_from_id, is_shared, shared_at, created_at, last_updated_at,",
  "archived_at, facilities_locked_at, boundary_locked_at,",
  "has_landmarks, has_facilities, has_idp, has_health_areas,",
  "submitted_by, dist_uid"
)

# Full column list (includes blobs) — for edit/restore/branch
.mv_full_cols <- paste(
  .mv_meta_cols, ",",
  "odk_sf, app_sf, district_boundary_sf,",
  "saved_dfa_sf, dfa_names, current_assignments, team_targets,",
  "smoothed_dfa_sf, smoothing_generated_at,",
  "landmarks, idp_settlements, dfa_worldpop_pop,",
  "scope_saved_dfa_sf, scope_dfa_names, scope_current_assignments, scope_locked_at, has_scope,",
  "scope_target_pop, scope_worldpop_pop, health_area_ids, paint_grid_spec"
)

.parse_mv_row <- function(r) {
  list(
    version_id           = as.integer(r$version_id),
    owner_username        = r$owner_username,
    campaign_id            = as.integer(r$campaign_id),
    district_name           = r$district_name,
    # District ID from the campaign's boundary set (set by trigger).
    dist_uid                = if (is.null(r$dist_uid) || is.na(r$dist_uid)) NULL else r$dist_uid,
    version_number            = as.integer(r$version_number),
    branched_from_id            = if (is.na(r$branched_from_id)) NULL else as.integer(r$branched_from_id),
    is_shared                     = isTRUE(r$is_shared),
    shared_at                      = r$shared_at,
    created_at                      = r$created_at,
    last_updated_at                   = r$last_updated_at,
    archived_at                        = r$archived_at,
    facilities_locked_at                 = r$facilities_locked_at,
    boundary_locked_at                     = r$boundary_locked_at,
    scope_locked_at                          = r$scope_locked_at,
    has_landmarks                            = isTRUE(r$has_landmarks),
    has_facilities                             = isTRUE(r$has_facilities),
    has_idp                                      = isTRUE(r$has_idp),
    has_health_areas                               = isTRUE(r$has_health_areas),
    has_scope                                        = isTRUE(r$has_scope),
    submitted_by                                       = r$submitted_by,
    snap = list(
      odk_sf                = .from_json_sf_db(r$odk_sf %||% NA_character_),
      app_sf                 = .from_json_sf_db(r$app_sf %||% NA_character_),
      district_boundary_sf     = .from_json_sf_db(r$district_boundary_sf %||% NA_character_),
      saved_dfa_sf                = .from_json_sf_db(r$saved_dfa_sf %||% NA_character_),
      dfa_names                     = .from_json_vec_db(r$dfa_names %||% NA_character_),
      current_assignments             = .from_json_vec_db(r$current_assignments %||% NA_character_),
      team_targets                       = .from_json_db(r$team_targets %||% NA_character_),
      smoothed_dfa_sf                    = .from_json_sf_db(r$smoothed_dfa_sf %||% NA_character_),
      landmarks                            = .from_json_df_db(r$landmarks %||% NA_character_),
      idp_settlements                        = .from_json_df_db(r$idp_settlements %||% NA_character_),
      dfa_worldpop_pop                          = .from_json_db(r$dfa_worldpop_pop %||% NA_character_),
      scope_saved_dfa_sf                        = .from_json_sf_db(r$scope_saved_dfa_sf %||% NA_character_),
      scope_dfa_names                              = .from_json_vec_db(r$scope_dfa_names %||% NA_character_),
      scope_current_assignments                      = .from_json_vec_db(r$scope_current_assignments %||% NA_character_),
      # Plain NUMERIC columns, not JSON -- In-Scope Field U5 and the WorldPop
      # U5 it's compared against. NA when no In-Scope Field U5 was entered.
      scope_target_pop                                 = suppressWarnings(as.numeric(r$scope_target_pop %||% NA)),
      scope_worldpop_pop                               = suppressWarnings(as.numeric(r$scope_worldpop_pop %||% NA)),
      # {dfa_name: {health_area_id, facility_id}} -- see .resolve_health_area_ids()
      health_area_ids                                  = .from_json_db(r$health_area_ids %||% NA_character_),
      # Variable paint grid ("finer grid in towns", helpers/variable_grid.R).
      # NULL = the standard grid -- every version saved before this existed.
      paint_grid_spec                                  = normalize_grid_spec(.from_json_db(r$paint_grid_spec %||% NA_character_))
    )
  )
}

# =============================================================================
# SECTION 4b: Health area IDs
# =============================================================================

#' (Re)derive a health-area version's health_area_ids from what's stored on
#' the row, and push the IDs onto the team-area versions pinned to it.
#' Each health area (not Unpopulated/Inaccessible) gets:
#'   facility_id    -- the coordination site (polio_sia_coordination_site =
#'                     'Yes' in odk_sf/app_sf) it was drawn from. Kept if
#'                     still selected; else the selected site of the same
#'                     name; else the one unclaimed selected site inside it.
#'   health_area_id -- kept from the existing entry (by name, or by the
#'                     same facility_id when the area was renamed before
#'                     this save); new only for a genuinely new area.
#' Called after every "areas" save; renames rewrite the key in SQL.
.resolve_health_area_ids <- function(conn, version_id) {
  r <- DBI::dbGetQuery(conn,
    "SELECT dfa_names::text n, health_area_ids::text ids FROM mapping_versions WHERE version_id = $1",
    list(as.integer(version_id)))
  if (nrow(r) == 0) return(invisible(NULL))
  reserved <- if (exists('extra_dfa_names')) extra_dfa_names else c('Inaccessible', 'Unpopulated')
  nm <- setdiff(unique(as.character(unlist(.from_json_vec_db(r$n[1])))), reserved)
  if (length(nm) == 0) return(invisible(NULL))
  old <- .from_json_db(r$ids[1]) %||% list()
  # One string or NULL -- a stored entry can't hand back {} or a list.
  .one <- function(x) if (is.character(x) && length(x) == 1 && !is.na(x) && nzchar(x)) x else NULL
  old <- lapply(old, function(o) list(health_area_id = .one(o$health_area_id), facility_id = .one(o$facility_id)))

  # Only the selected sites' ID/name/point, pulled out in SQL -- parsing
  # the whole facility list (every MHFL facility in the district) and the
  # boundaries in R took seconds per save.
  sites <- DBI::dbGetQuery(conn, "
    SELECT f->'properties'->>'facility_id' AS facility_id, f->'properties'->>'facility_name' AS facility_name,
           (f->'geometry'->'coordinates'->>0)::float8 AS lon, (f->'geometry'->'coordinates'->>1)::float8 AS lat
    FROM mapping_versions m,
         jsonb_array_elements(COALESCE(m.odk_sf->'features', '[]'::jsonb) || COALESCE(m.app_sf->'features', '[]'::jsonb)) f
    WHERE m.version_id = $1 AND f->'properties'->>'polio_sia_coordination_site' = 'Yes'
      AND f->'properties'->>'facility_id' IS NOT NULL", list(as.integer(version_id)))
  fac <- setNames(rep(NA_character_, length(nm)), nm)
  claimed <- character(0)
  if (!is.null(sites) && nrow(sites) > 0) {
    norm <- function(x) gsub('[^a-z0-9]', '', tolower(x))
    # 1. existing link, if that site is still selected
    for (n in nm) { f <- old[[n]]$facility_id %||% NA_character_
      if (!is.na(f) && f %in% sites$facility_id && !f %in% claimed) { fac[n] <- f; claimed <- c(claimed, f) } }
    # 2. same name (exact, then ignoring case/punctuation)
    for (n in nm[is.na(fac)]) {
      k <- which(sites$facility_name == n & !sites$facility_id %in% claimed)
      if (!length(k)) k <- which(norm(sites$facility_name) == norm(n) & !sites$facility_id %in% claimed)
      if (length(k)) { fac[n] <- sites$facility_id[k[1]]; claimed <- c(claimed, fac[n]) } }
    # 3. the unclaimed selected site that sits inside the area
    left <- nm[is.na(fac)]
    # (boundaries only read when a name didn't match -- rare)
    left <- left[length(left) > 0 & any(!sites$facility_id %in% claimed)]
    if (length(left)) tryCatch({
      g <- .from_json_sf_db(DBI::dbGetQuery(conn, "SELECT COALESCE(smoothed_dfa_sf, saved_dfa_sf)::text g FROM mapping_versions WHERE version_id = $1",
                                            list(as.integer(version_id)))$g[1])
      if (!is.null(g) && 'dfa_name' %in% names(g)) {
        pts <- sf::st_as_sf(sites[!is.na(sites$lon) & !is.na(sites$lat), ], coords = c('lon', 'lat'), crs = 4326)
        sites <- pts
        hit <- sf::st_intersects(sites, sf::st_make_valid(g))
        for (n in left) {
          k <- which(vapply(hit, function(h) any(g$dfa_name[h] == n), logical(1)) & !sites$facility_id %in% claimed)
          if (length(k)) { fac[n] <- sites$facility_id[k[1]]; claimed <- c(claimed, fac[n]) } }
      }
    }, error = function(e) cat('[db] resolve_health_area_ids location match error:', conditionMessage(e), '\n'))
  }

  by_fac <- list(); for (o in old) if (!is.null(o$facility_id) && !is.null(o$health_area_id)) by_fac[[o$facility_id]] <- o$health_area_id
  # Generated in Postgres, not R -- the app seeds R's RNG for reproducible
  # generation, which would hand out the same "random" IDs again.
  new_id <- function() DBI::dbGetQuery(conn,
    "SELECT 'HA-' || substr(md5(random()::text || clock_timestamp()::text), 1, 12) AS id")$id[1]
  used <- character(0)
  out <- list()
  for (n in nm) {
    hid <- old[[n]]$health_area_id %||% (if (!is.na(fac[n])) by_fac[[fac[n]]] else NULL)
    if (is.null(hid) || hid %in% used) hid <- new_id()
    used <- c(used, hid)
    # No facility -> no facility_id key at all (a NULL would be stored as {}).
    out[[n]] <- c(list(health_area_id = hid), if (!is.na(fac[n])) list(facility_id = unname(fac[n])))
  }
  DBI::dbExecute(conn, "UPDATE mapping_versions SET health_area_ids = CAST($1 AS jsonb) WHERE version_id = $2",
                 list(as.character(jsonlite::toJSON(out, auto_unbox = TRUE)), as.integer(version_id)))
  .sync_team_area_ids(conn, version_id)
  invisible(out)
}

#' Copy health_area_id / facility_id onto every team-area version pinned to
#' a health-area version, matched by its (current) health_area_name.
.sync_team_area_ids <- function(conn, version_id) {
  DBI::dbExecute(conn, "
    UPDATE team_area_versions t SET
      health_area_id = m.health_area_ids -> t.health_area_name ->> 'health_area_id',
      facility_id    = m.health_area_ids -> t.health_area_name ->> 'facility_id'
    FROM mapping_versions m
    WHERE m.version_id = t.based_on_health_area_version_id
      AND t.based_on_health_area_version_id = $1
      AND m.health_area_ids ? t.health_area_name", list(as.integer(version_id)))
}



# =============================================================================
# SECTION 5: Fetch versions
# =============================================================================

#' The current shared (published) version for a district+campaign, if any.
#' At most one such row can exist at a time — enforced by db_publish_version().
db_get_shared_version <- function(pool, campaign_id, district_name) {
  rows <- tryCatch(
    .db_query(pool, sprintf("
      SELECT %s FROM mapping_versions
      WHERE campaign_id = ?c AND district_name = ?d
        AND is_shared = TRUE AND archived_at IS NULL
      LIMIT 1
    ", .mv_full_cols), list(c = as.integer(campaign_id), d = district_name)),
    error = function(e) { cat('[db] get_shared_version error:', e$message, '\n'); NULL }
  )
  if (is.null(rows) || nrow(rows) == 0) return(NULL)
  .parse_mv_row(rows[1, ])
}

#' All non-blob rows a user owns for a district (across campaigns) — for the
#' "continue my draft" picker. Metadata only.
db_get_owner_versions <- function(pool, owner_username, district_name = NULL) {
  if (is.null(district_name)) {
    .db_query(pool, sprintf("
      SELECT %s FROM mapping_versions
      WHERE owner_username = ?u AND archived_at IS NULL
      ORDER BY last_updated_at DESC
    ", .mv_meta_cols), list(u = owner_username))
  } else {
    .db_query(pool, sprintf("
      SELECT %s FROM mapping_versions
      WHERE owner_username = ?u AND district_name = ?d AND archived_at IS NULL
      ORDER BY version_number DESC
    ", .mv_meta_cols), list(u = owner_username, d = district_name))
  }
}

#' Full version-history table for a district+campaign (admin review). No blobs.
db_get_version_history <- function(pool, district_name, campaign_id = NULL) {
  if (is.null(campaign_id)) {
    .db_query(pool, sprintf("
      SELECT %s FROM mapping_versions
      WHERE district_name = ?d
      ORDER BY created_at DESC
    ", .mv_meta_cols), list(d = district_name))
  } else {
    .db_query(pool, sprintf("
      SELECT %s FROM mapping_versions
      WHERE district_name = ?d AND campaign_id = ?c
      ORDER BY created_at DESC
    ", .mv_meta_cols), list(d = district_name, c = as.integer(campaign_id)))
  }
}

#' A single version by id, full data (admin restore / branch source lookup).
db_get_version_by_id <- function(pool, version_id) {
  rows <- tryCatch(
    .db_query(pool, sprintf("
      SELECT %s FROM mapping_versions WHERE version_id = ?v
    ", .mv_full_cols), list(v = as.integer(version_id))),
    error = function(e) { cat('[db] get_version_by_id error:', e$message, '\n'); NULL }
  )
  if (is.null(rows) || nrow(rows) == 0) return(NULL)
  .parse_mv_row(rows[1, ])
}


# =============================================================================
# SECTION 6: Create / branch / carry-forward
# =============================================================================

.next_version_number <- function(conn, owner_username, campaign_id, district_name) {
  res <- DBI::dbGetQuery(conn, "
    SELECT COALESCE(MAX(version_number), 0) + 1 AS nv FROM mapping_versions
    WHERE owner_username = $1 AND campaign_id = $2 AND district_name = $3
  ", list(owner_username, as.integer(campaign_id), district_name))
  as.integer(res$nv[1])
}

#' Start a brand-new, empty draft (no branched_from_id) — "start blank".
db_create_blank_version <- function(pool, owner_username, campaign_id, district_name) {
  conn <- pool::poolCheckout(pool)
  on.exit(pool::poolReturn(conn))
  tryCatch({
    ver <- .next_version_number(conn, owner_username, campaign_id, district_name)
    row <- DBI::dbGetQuery(conn, "
      INSERT INTO mapping_versions
        (owner_username, campaign_id, district_name, version_number, submitted_by)
      VALUES ($1, $2, $3, $4, $1)
      RETURNING version_id
    ", list(owner_username, as.integer(campaign_id), district_name, ver))
    as.integer(row$version_id[1])
  }, error = function(e) { cat('[db] create_blank_version error:', e$message, '\n'); NULL })
}

#' Branch from a shared version (same mechanism for "carry forward from a
#' prior campaign" — source_version_id's campaign_id may differ from
#' target campaign_id). Copies all working/snapshot geometry into a new
#' row owned by owner_username. The source row is never touched.
#'
#' HEALTH-AREA-ONLY. Team-area versions have their own, separate branch
#' function (db_branch_team_area_version(), SECTION 13) — branching a
#' health-area version never copies team-area data, since none lives here
#' anymore, and a health-area branch says nothing about what should happen
#' to any team-area versions pinned to the ORIGINAL version (that's the
#' locking/staleness mechanism, not something a branch handles).
#'
#' with_areas = FALSE: everything except the health areas and their targets --
#' scope, landmarks and coordination sites -- for a map drawn anew from where
#' that campaign's teams went (helpers/track_drawing.R).
db_branch_version <- function(pool, source_version_id, owner_username,
                              target_campaign_id, district_name, with_areas = TRUE) {
  conn <- pool::poolCheckout(pool)
  on.exit(pool::poolReturn(conn))
  tryCatch({
    ver <- .next_version_number(conn, owner_username, target_campaign_id, district_name)
    row <- DBI::dbGetQuery(conn, sprintf("
      INSERT INTO mapping_versions (
        owner_username, campaign_id, district_name, version_number, branched_from_id,
        submitted_by,
        facilities_locked_at, odk_sf, app_sf,
        boundary_locked_at, district_boundary_sf,
        saved_dfa_sf, dfa_names, current_assignments, team_targets,
        smoothed_dfa_sf, smoothing_generated_at,
        landmarks, idp_settlements, dfa_worldpop_pop,
        has_landmarks, has_facilities, has_idp, has_health_areas,
        scope_saved_dfa_sf, scope_dfa_names, scope_current_assignments, scope_locked_at, has_scope,
        scope_target_pop, scope_worldpop_pop, health_area_ids, paint_grid_spec
      )
      SELECT
        $2, $3, $4, $5, version_id,
        $2,
        facilities_locked_at, odk_sf, app_sf,
        boundary_locked_at, district_boundary_sf,
        %s,
        landmarks, idp_settlements, %s,
        has_landmarks, has_facilities, has_idp, %s,
        -- Campaign scope lives on this row too; without these a fork
        -- (any edit of a published version) or a carry-forward silently
        -- dropped the district's scope.
        scope_saved_dfa_sf, scope_dfa_names, scope_current_assignments, scope_locked_at, has_scope,
        scope_target_pop, scope_worldpop_pop,
        -- Health area / coordination site IDs follow the boundaries.
        health_area_ids,
        -- The paint grid the saved cell assignments belong to.
        %s
      FROM mapping_versions
      WHERE version_id = $1
      RETURNING version_id
    ", if (with_areas) 'saved_dfa_sf, dfa_names, current_assignments, team_targets, smoothed_dfa_sf, smoothing_generated_at' else 'NULL, NULL, NULL, NULL, NULL, NULL',
       if (with_areas) 'dfa_worldpop_pop' else 'NULL', if (with_areas) 'has_health_areas' else 'FALSE', if (with_areas) 'paint_grid_spec' else 'NULL'), list(as.integer(source_version_id), owner_username, as.integer(target_campaign_id),
             district_name, ver))
    if (nrow(row) == 0) stop('source version not found')
    as.integer(row$version_id[1])
  }, error = function(e) { cat('[db] branch_version error:', e$message, '\n'); NULL })
}


# =============================================================================
# SECTION 7: Submit stage  (upsert-in-place for unpublished drafts;
#                           forks a new version if the target is shared)
# =============================================================================

# Sorted "lon,lat" (5 dp) of every selected coordination site in the MHFL +
# app-added layers -- identifies which sites a set of health areas was drawn from.
.coordination_site_key <- function(odk_sf, app_sf) {
  one <- function(x) {
    if (is.null(x) || !inherits(x, 'sf') || nrow(x) == 0 || !'polio_sia_coordination_site' %in% names(x)) return(character())
    x <- x[x$polio_sia_coordination_site %in% 'Yes' & !sf::st_is_empty(x), ]
    if (nrow(x) == 0) return(character())
    xy <- sf::st_coordinates(sf::st_transform(x, 4326))
    sprintf('%.5f,%.5f', xy[, 1], xy[, 2])
  }
  paste(sort(c(one(odk_sf), one(app_sf))), collapse = '|')
}

#' Write one stage of progress. If version_id points at a row the caller owns
#' and that is NOT shared, updates it in place (matches old submit_stage
#' upsert behavior). If the row IS shared, forks a new version first (per
#' "editing after publish always creates a new version") and writes to that
#' instead — the new version_id is returned so the caller can update its
#' session state.
#'
#' stage = "landmarks" | "facilities" | "idp" | "areas"
#' (kept as "areas" — not "health_areas" — to match the stage string
#' mod_health_area_tab.R already sends; only the DB columns are named
#' has_health_areas/saved_dfa_sf etc.)
#'
#' HEALTH-AREA-ONLY (and the landmarks/facilities/idp stages that live on
#' the same row). Team-area submission is a separate function,
#' db_submit_team_area_stage() (SECTION 13) — it was never a "stage" of a
#' mapping_versions row, so it doesn't belong in this stage %in% c(...)
#' dispatch even though the old schema stored it there.
db_submit_stage_v2 <- function(pool, version_id, username, stage, data) {
  conn <- pool::poolCheckout(pool)
  on.exit(pool::poolReturn(conn))

  cur <- DBI::dbGetQuery(conn,
    "SELECT version_id, owner_username, campaign_id, district_name, is_shared
     FROM mapping_versions WHERE version_id = $1",
    list(as.integer(version_id)))
  if (nrow(cur) == 0) stop('version not found')

  target_id <- as.integer(cur$version_id[1])

  # Editing a shared version forks a new one first -- owned by whoever is
  # editing, not the published version's owner, so it shows up as THEIR
  # draft (in their own drafts list), not as someone else's.
  if (isTRUE(cur$is_shared[1])) {
    target_id <- db_branch_version(
      pool, source_version_id = target_id,
      owner_username = if (nzchar(username %||% '')) username else cur$owner_username[1],
      target_campaign_id = cur$campaign_id[1], district_name = cur$district_name[1]
    )
    if (is.null(target_id)) stop('failed to fork version for edit')
  }

  landmarks_json       <- if (stage == "landmarks")     .to_json_for_db(data$landmarks)             else NA_character_
  odk_sf_json          <- if (stage == "facilities")    .to_json_for_db(data$odk_sf)                else NA_character_
  app_sf_json          <- if (stage == "facilities")    .to_json_for_db(data$app_sf)                else NA_character_
  idp_json             <- if (stage == "idp")           .to_json_for_db(data$idp_settlements)       else NA_character_
  saved_dfa_sf_json    <- if (stage == "areas")  .to_json_for_db(data$saved_dfa_sf)          else NA_character_
  dfa_names_json       <- if (stage == "areas")  .to_json_for_db(data$dfa_names)             else NA_character_
  cur_assign_json      <- if (stage == "areas")  .to_json_for_db(data$current_assignments)   else NA_character_
  team_targets_json    <- if (stage == "areas")  .to_json_for_db(data$team_targets)          else NA_character_
  smoothed_dfa_json    <- if (stage == "areas")  .to_json_for_db(data$smoothed_dfa_sf)        else NA_character_
  # Computed WorldPop snapshot, stored so it's never re-extracted from
  # the raster on every read -- only written on the "areas" stage, same
  # lifecycle as the boundary it was computed from.
  dfa_worldpop_json    <- if (stage == "areas")  .to_json_for_db(data$dfa_worldpop_pop)       else NA_character_
  # Campaign scope -- same shape as the health-area grid (a small,
  # gridded painting task with saved polygons + per-cell assignments),
  # locked once facilities begins, same lifecycle as landmarks/
  # facilities/boundary snapshots above -- so these are new columns on
  # THIS table, not a separate versioned table the way team areas are
  # (team areas need independent, per-health-area publishing; scope
  # doesn't).
  scope_saved_dfa_sf_json <- if (stage == "scope") .to_json_for_db(data$scope_saved_dfa_sf)       else NA_character_
  scope_dfa_names_json    <- if (stage == "scope") .to_json_for_db(data$scope_dfa_names)          else NA_character_
  scope_cur_assign_json   <- if (stage == "scope") .to_json_for_db(data$scope_current_assignments) else NA_character_
  # Written on EVERY scope submit, not COALESCEd like the columns above --
  # clearing the In-Scope Field U5 on a resubmit has to clear it here too.
  scope_target_pop   <- if (stage == "scope") suppressWarnings(as.numeric(data$scope_target_pop %||% NA))   else NA_real_
  scope_worldpop_pop <- if (stage == "scope") suppressWarnings(as.numeric(data$scope_worldpop_pop %||% NA)) else NA_real_
  # Paint grid the saved cell assignments belong to. Written only when the
  # caller passes paint_grid_spec explicitly (the Health Areas tab always
  # does: its spec, or NA for the standard grid); a caller that leaves it
  # out (clean-up scripts) keeps the stored spec as it is.
  write_grid_spec <- stage == "areas" && "paint_grid_spec" %in% names(data)
  grid_spec_txt   <- if (write_grid_spec && is.list(data$paint_grid_spec)) grid_spec_json(data$paint_grid_spec) else NA_character_

  # New coordination sites invalidate the saved health areas: they were drawn
  # from the old sites, and reopening the draft would restore them (new sites
  # with no area, removed sites still with one). Same test the Health Areas
  # tab uses to decide a scene is new -- selected site LOCATIONS, so a rename
  # alone keeps the areas. Field targets (team_targets) are kept.
  clear_areas <- FALSE
  if (stage == "facilities") {
    old <- DBI::dbGetQuery(conn, "SELECT odk_sf::text o, app_sf::text a, saved_dfa_sf IS NOT NULL has_areas FROM mapping_versions WHERE version_id = $1",
                           list(target_id))
    if (isTRUE(old$has_areas[1])) {
      from_json <- function(txt) if (is.na(txt) || !nzchar(txt)) NULL else tryCatch(geojsonsf::geojson_sf(txt), error = function(e) NULL)
      clear_areas <- !identical(.coordination_site_key(from_json(old$o[1]), from_json(old$a[1])),
                                .coordination_site_key(data$odk_sf, data$app_sf))
    }
  }

  has_landmarks    <- stage == "landmarks"
  has_facilities   <- stage == "facilities"
  has_idp          <- stage == "idp"
  has_health_areas <- stage == "areas"
  has_scope        <- stage == "scope"

  smoothing_stamp <- stage == "areas"

  tryCatch({
    DBI::dbExecute(conn, sprintf("
      UPDATE mapping_versions SET
        submitted_by              = $2,
        last_updated_at            = NOW(),
        landmarks                   = COALESCE($3,  landmarks),
        odk_sf                       = COALESCE($4,  odk_sf),
        app_sf                        = COALESCE($5,  app_sf),
        idp_settlements                 = COALESCE($6,  idp_settlements),
        saved_dfa_sf                     = COALESCE($7,  saved_dfa_sf),
        dfa_names                          = COALESCE($8,  dfa_names),
        current_assignments                  = COALESCE($9,  current_assignments),
        team_targets                           = COALESCE($10, team_targets),
        smoothed_dfa_sf                          = COALESCE($11, smoothed_dfa_sf),
        dfa_worldpop_pop                           = COALESCE($20, dfa_worldpop_pop),
        scope_saved_dfa_sf                         = COALESCE($16, scope_saved_dfa_sf),
        scope_dfa_names                              = COALESCE($17, scope_dfa_names),
        scope_current_assignments                      = COALESCE($18, scope_current_assignments),
        scope_target_pop   = CASE WHEN $19 THEN $21::numeric ELSE scope_target_pop   END,
        scope_worldpop_pop = CASE WHEN $19 THEN $22::numeric ELSE scope_worldpop_pop END,
        paint_grid_spec    = CASE WHEN $23 THEN $24::jsonb   ELSE paint_grid_spec    END,
        %s
        has_landmarks    = has_landmarks    OR $12,
        has_facilities   = has_facilities   OR $13,
        has_idp          = has_idp          OR $14,
        has_health_areas = has_health_areas OR $15,
        has_scope        = has_scope        OR $19,
        facilities_locked_at = CASE WHEN $13 AND facilities_locked_at IS NULL THEN NOW() ELSE facilities_locked_at END,
        boundary_locked_at   = CASE WHEN $13 AND boundary_locked_at   IS NULL THEN NOW() ELSE boundary_locked_at   END,
        scope_locked_at      = CASE WHEN $19 AND scope_locked_at      IS NULL THEN NOW() ELSE scope_locked_at      END
      WHERE version_id = $1
    ", if (smoothing_stamp) "smoothing_generated_at = NOW()," else ""),
      list(
        target_id, username,
        landmarks_json, odk_sf_json, app_sf_json, idp_json,
        saved_dfa_sf_json, dfa_names_json, cur_assign_json, team_targets_json, smoothed_dfa_json,
        has_landmarks, has_facilities, has_idp, has_health_areas,
        scope_saved_dfa_sf_json, scope_dfa_names_json, scope_cur_assign_json, has_scope,
        dfa_worldpop_json,
        scope_target_pop, scope_worldpop_pop,
        write_grid_spec, grid_spec_txt
      )
    )
  }, error = function(e) {
    cat('[db] submit_stage_v2 UPDATE error (', stage, '):', e$message, '\n')
    stop(e)
  })

  if (clear_areas) {
    DBI::dbExecute(conn, "
      UPDATE mapping_versions SET saved_dfa_sf = NULL, smoothed_dfa_sf = NULL, current_assignments = NULL, dfa_names = NULL,
        dfa_worldpop_pop = NULL, health_area_ids = NULL, has_health_areas = FALSE, smoothing_generated_at = NULL,
        paint_grid_spec = NULL
      WHERE version_id = $1 AND NOT is_shared", list(target_id))
    cat('[db] submit_stage_v2: coordination sites changed on version', target_id, '-- saved health areas cleared\n')
  }

  # Every health area gets (or keeps) its health_area_id + facility_id.
  # Never fails the save itself -- the IDs can be re-derived any time.
  if (stage == "areas")
    tryCatch(.resolve_health_area_ids(conn, target_id),
             error = function(e) cat('[db] resolve_health_area_ids error:', conditionMessage(e), '\n'))

  invisible(target_id)
}

#' Set (or clear, with target_pop = NA) a version's In-Scope Field U5,
#' plus the WorldPop U5 sum over the In Scope area it's compared against.
#' In place on that version, never forking, unlike db_submit_stage_v2()'s
#' "editing a shared version forks" rule: this is a planning figure, not a
#' boundary edit, and forking a published version that already has team
#' areas would strand the figure on a draft that can't be published.
#' This is how a district mapped before (or after) Campaign Scope adds or
#' corrects the figure; a scope submit writes the same two columns.
db_set_scope_population <- function(pool, version_id, target_pop, worldpop_pop) {
  target_pop   <- suppressWarnings(as.numeric(target_pop %||% NA))
  worldpop_pop <- suppressWarnings(as.numeric(worldpop_pop %||% NA))
  n <- .db_execute(pool,
    "UPDATE mapping_versions SET scope_target_pop = ?t, scope_worldpop_pop = ?w, last_updated_at = NOW()
     WHERE version_id = ?v",
    list(t = target_pop, w = worldpop_pop, v = as.integer(version_id)))
  if (!isTRUE(n == 1)) stop('version not found')
  invisible(TRUE)
}

#' Replace a health-area version's team_targets (per health area: Field
#' Target U5 and Field Requested Teams) in place -- same no-fork reasoning
#' as db_set_scope_population() above. Only team_targets is written, so
#' boundaries, smoothing and every team-area version pinned to this one
#' are untouched; re-submitting the "areas" stage to save these (the old
#' way) forked published versions and staled their team areas.
db_set_team_targets <- function(pool, version_id, team_targets) {
  n <- .db_execute(pool,
    "UPDATE mapping_versions SET team_targets = CAST(?j AS jsonb), last_updated_at = NOW()
     WHERE version_id = ?v",
    list(j = as.character(.to_json_for_db(team_targets %||% list())), v = as.integer(version_id)))
  if (!isTRUE(n == 1)) stop('version not found')
  invisible(TRUE)
}

#' Replace a team-area version's per-team Field Target U5s
#' (team_field_pop_overrides) in place -- the team-level counterpart of
#' db_set_team_targets(): only that column is written, never the team
#' boundaries, and a published team version is never forked for it.
db_set_team_field_pop_overrides <- function(pool, team_version_id, overrides) {
  n <- .db_execute(pool,
    "UPDATE team_area_versions SET team_field_pop_overrides = CAST(?j AS jsonb), last_updated_at = NOW()
     WHERE team_version_id = ?v",
    list(j = as.character(.to_json_for_db(overrides %||% list())), v = as.integer(team_version_id)))
  if (!isTRUE(n == 1)) stop('team version not found')
  invisible(TRUE)
}

# SQL expression builders for db_rename_health_area(), one per storage
# shape. Each takes a column name and uses $2 (old name) / $3 (new name)
# placeholders. Element-wise rename for a JSONB array of names; a lone
# string is handled too, since .to_json_for_db()'s auto_unbox stores a
# length-1 vector as a bare string rather than a one-element array.
.jsonb_rename_in_array <- function(col) sprintf("
  CASE jsonb_typeof(%1$s)
    WHEN 'array' THEN (SELECT COALESCE(jsonb_agg(CASE WHEN e = to_jsonb($2::text) THEN to_jsonb($3::text) ELSE e END ORDER BY i), '[]'::jsonb)
                       FROM jsonb_array_elements(%1$s) WITH ORDINALITY t(e, i))
    WHEN 'string' THEN CASE WHEN %1$s = to_jsonb($2::text) THEN to_jsonb($3::text) ELSE %1$s END
    ELSE %1$s END", col)
# properties.dfa_name on each feature of a GeoJSON FeatureCollection --
# the geometry member of each feature is carried through untouched.
.jsonb_rename_in_features <- function(col) sprintf("
  CASE WHEN jsonb_typeof(%1$s->'features') = 'array' THEN
    jsonb_set(%1$s, '{features}', (SELECT COALESCE(jsonb_agg(
        CASE WHEN f->'properties'->>'dfa_name' = $2::text
             THEN jsonb_set(f, '{properties,dfa_name}', to_jsonb($3::text)) ELSE f END ORDER BY i), '[]'::jsonb)
      FROM jsonb_array_elements(%1$s->'features') WITH ORDINALITY t(f, i)))
  ELSE %1$s END", col)
# Object keyed by health area name (team_targets, dfa_worldpop_pop).
.jsonb_rename_key <- function(col) sprintf("
  CASE WHEN jsonb_typeof(%1$s) = 'object' AND (%1$s -> $2::text) IS NOT NULL
       THEN (%1$s - $2::text) || jsonb_build_object($3::text, %1$s -> $2::text)
       ELSE %1$s END", col)
# Hash of every feature's geometry across the given FeatureCollection
# columns -- the before/after guard in db_rename_health_area().
.geom_hash_sql <- function(...) paste(vapply(c(...), function(col) sprintf(
  "md5(COALESCE((SELECT jsonb_agg(f->'geometry' ORDER BY i)
                 FROM jsonb_array_elements(%1$s->'features') WITH ORDINALITY t(f, i))::text, ''))", col),
  character(1)), collapse = ' || ')

#' Renames ONE health area in the district's current SHARED health-area
#' version, IN PLACE -- same deliberate exception to the "editing a shared
#' version forks" rule as db_set_scope_population() above, and
#' allowed while the district is locked (team areas started). A fork would
#' leave every team-area version pinned to the old version (stale), and a
#' resubmit would re-run smoothing; a rename must do neither.
#'
#' Name-only by construction: every change is a JSONB edit done in SQL on
#' the name fields themselves, so polygon coordinates are never parsed or
#' re-serialised through sf/geojsonsf. Rewrites, for that one version row:
#'   dfa_names, current_assignments    -- array elements equal to old_name
#'   saved_dfa_sf, smoothed_dfa_sf     -- features[].properties.dfa_name
#'   team_targets, dfa_worldpop_pop    -- the old_name key
#' plus team_area_versions.health_area_name for every team-area version
#' pinned to that health-area version. Older, already-stale team-area
#' versions pinned to other health-area versions keep the old name, which
#' still matches the version they were drawn against.
#'
#' As a guard, a hash of every feature's geometry (raw + smoothed) is
#' taken before and after inside the same transaction; any difference
#' rolls the whole rename back. last_updated_at is deliberately NOT
#' bumped -- it records when the map's work last changed, and a rename
#' isn't map work.
#'
#' version_id: rename in that specific version instead (the Health Areas
#' tab renames whichever version it has open -- a draft or the published
#' one). With allow_missing = TRUE, a version that doesn't have old_name
#' stored yet (health areas never submitted, or regenerated since) is
#' left untouched rather than treated as an error -- the caller's own
#' in-session rename is then the only change, and gets saved on submit.
#'
#' Returns list(version_id, n_team_versions, stored) on success, stored =
#' whether anything in the DB changed; stop()s with a user-facing message
#' otherwise (caller shows it).
db_rename_health_area <- function(pool, campaign_id, district_name, old_name, new_name,
                                  version_id = NULL, allow_missing = FALSE) {
  new_name <- trimws(new_name %||% '')
  if (!nzchar(new_name)) stop('The new name is blank.')
  if (nchar(new_name) > 100) stop('The new name is too long (100 characters max).')
  if (identical(new_name, old_name)) stop('The new name is the same as the current one.')
  if (tolower(new_name) %in% tolower(extra_dfa_names) || old_name %in% extra_dfa_names)
    stop(sprintf('"%s" and "%s" are reserved and can\'t be renamed or used.', extra_dfa_names[1], extra_dfa_names[2]))

  conn <- pool::poolCheckout(pool)
  on.exit(pool::poolReturn(conn))

  tryCatch({
    DBI::dbBegin(conn)

    cur <- if (is.null(version_id)) DBI::dbGetQuery(conn,
      "SELECT version_id, dfa_names FROM mapping_versions
       WHERE campaign_id = $1 AND district_name = $2 AND is_shared = TRUE AND archived_at IS NULL
       LIMIT 1 FOR UPDATE",
      list(as.integer(campaign_id), district_name))
    else DBI::dbGetQuery(conn,
      "SELECT version_id, dfa_names FROM mapping_versions
       WHERE version_id = $3 AND campaign_id = $1 AND district_name = $2 AND archived_at IS NULL
       FOR UPDATE",
      list(as.integer(campaign_id), district_name, as.integer(version_id)))
    if (nrow(cur) == 0) stop('This district has no saved health-area map to rename in.')
    version_id <- as.integer(cur$version_id[1])
    names_now  <- as.character(unlist(.from_json_vec_db(cur$dfa_names[1])))
    if (!old_name %in% names_now) {
      if (isTRUE(allow_missing)) {
        DBI::dbRollback(conn)
        return(list(version_id = version_id, n_team_versions = 0L, stored = FALSE))
      }
      stop(sprintf('"%s" isn\'t a health area in the saved map.', old_name))
    }
    others <- setdiff(names_now, old_name)
    if (tolower(new_name) %in% tolower(others)) stop(sprintf('A health area named "%s" already exists in this district.', new_name))

    # team_area_versions is unique on (owner, campaign, district,
    # health_area_name, version_number) -- an old, stale team version
    # already carrying new_name for the same owner/number would collide.
    clash <- DBI::dbGetQuery(conn,
      "SELECT 1 FROM team_area_versions a JOIN team_area_versions b
         ON b.owner_username = a.owner_username AND b.campaign_id = a.campaign_id
        AND b.district_name = a.district_name AND b.version_number = a.version_number
       WHERE a.based_on_health_area_version_id = $1 AND a.health_area_name = $2
         AND b.health_area_name = $3 LIMIT 1",
      list(version_id, old_name, new_name))
    if (nrow(clash) > 0)
      stop(sprintf('Older team-area work under the name "%s" exists in this district, so that name can\'t be reused. Pick a different name.', new_name))

    hash_sql <- paste0("SELECT ", .geom_hash_sql('saved_dfa_sf', 'smoothed_dfa_sf'),
                       " AS h FROM mapping_versions WHERE version_id = $1")
    hash_before <- DBI::dbGetQuery(conn, hash_sql, list(version_id))$h[1]

    DBI::dbExecute(conn, paste0(
      "UPDATE mapping_versions SET",
      "  dfa_names           = ", .jsonb_rename_in_array('dfa_names'), ",",
      "  current_assignments = ", .jsonb_rename_in_array('current_assignments'), ",",
      "  saved_dfa_sf        = ", .jsonb_rename_in_features('saved_dfa_sf'), ",",
      "  smoothed_dfa_sf     = ", .jsonb_rename_in_features('smoothed_dfa_sf'), ",",
      "  team_targets        = ", .jsonb_rename_key('team_targets'), ",",
      "  dfa_worldpop_pop    = ", .jsonb_rename_key('dfa_worldpop_pop'), ",",
      # IDs move with the name; the IDs themselves never change.
      "  health_area_ids     = ", .jsonb_rename_key('health_area_ids'),
      " WHERE version_id = $1"),
      list(version_id, old_name, new_name))

    hash_after <- DBI::dbGetQuery(conn, hash_sql, list(version_id))$h[1]
    if (!identical(hash_before, hash_after)) stop('Safety check failed: geometry would have changed. Nothing was renamed.')

    n_team <- DBI::dbExecute(conn,
      "UPDATE team_area_versions SET health_area_name = $3
       WHERE based_on_health_area_version_id = $1 AND health_area_name = $2",
      list(version_id, old_name, new_name))

    DBI::dbCommit(conn)
    cat(sprintf('[db] rename_health_area: version %d, "%s" -> "%s", %d team-area version(s) re-pointed\n',
                version_id, old_name, new_name, n_team))
    list(version_id = version_id, n_team_versions = as.integer(n_team), stored = TRUE)
  }, error = function(e) {
    tryCatch(DBI::dbRollback(conn), error = function(e2) NULL)
    cat('[db] rename_health_area error:', conditionMessage(e), '\n')
    stop(e)
  })
}

#' Explicit "Refresh from source" — updates the locked facility/boundary
#' snapshot fields and re-stamps the lock timestamps. Never called
#' automatically; the UI must warn the user first since this can invalidate
#' already-drawn boundaries.
db_refresh_snapshot <- function(pool, version_id, odk_sf = NULL, app_sf = NULL,
                                district_boundary_sf = NULL) {
  .db_execute(pool, "
    UPDATE mapping_versions SET
      odk_sf                = COALESCE(?o, odk_sf),
      app_sf                 = COALESCE(?a, app_sf),
      district_boundary_sf     = COALESCE(?b, district_boundary_sf),
      facilities_locked_at       = CASE WHEN ?o IS NOT NULL OR ?a IS NOT NULL THEN NOW() ELSE facilities_locked_at END,
      boundary_locked_at           = CASE WHEN ?b IS NOT NULL THEN NOW() ELSE boundary_locked_at END,
      last_updated_at                = NOW()
    WHERE version_id = ?v
  ", list(
    o = .to_json_for_db(odk_sf), a = .to_json_for_db(app_sf),
    b = .to_json_for_db(district_boundary_sf), v = as.integer(version_id)
  ))
}


# =============================================================================
# SECTION 8: Publish  (transaction — unshare previous, share new)
# =============================================================================

#' Publish a version as the current shared version for its (district,
#' campaign). Atomically unshares whatever was previously shared for that
#' same pair. Never mutates the version being published beyond its share
#' flag/timestamp.
#'
#' Refuses UNCONDITIONALLY when the district is locked (see
#' db_district_has_locked_team_areas()) — no admin override. Publishing a
#' different health-area version while any team-area version is current
#' would leave that team-area work pinned to a boundary nobody can see or
#' reach anymore. To publish a different health-area version, the current
#' team-area version(s) must first be unshared (an explicit admin action,
#' not something this function does automatically). The lock check runs
#' on the SAME connection already checked out for this transaction (not
#' via db_district_has_locked_team_areas(), which checks out its own) —
#' avoids holding two pool connections for one publish call.
#'
#' actor_role is accepted but no longer changes this function's
#' behavior — kept only so existing callers that still pass it don't need
#' to change.
db_publish_version <- function(pool, version_id, actor_role = 'user') {
  conn <- pool::poolCheckout(pool)
  on.exit(pool::poolReturn(conn))

  tryCatch({
    DBI::dbBegin(conn)

    target <- DBI::dbGetQuery(conn,
      "SELECT version_id, campaign_id, district_name FROM mapping_versions WHERE version_id = $1",
      list(as.integer(version_id)))
    if (nrow(target) == 0) stop('version not found')

    # Campaigns with team areas off are never locked.
    locked <- DBI::dbGetQuery(conn, paste0("
      SELECT 1 FROM team_area_versions t JOIN campaigns c ON c.campaign_id = t.campaign_id
      WHERE t.campaign_id = $1 AND t.district_name = $2
        AND t.is_shared = TRUE AND t.archived_at IS NULL
        AND ", .TEAM_AREAS_ON_SQL, "
      LIMIT 1
    "), list(target$campaign_id[1], target$district_name[1]))
    if (nrow(locked) > 0) {
      stop(paste0(
        'This district is locked: at least one health area has a published team-area map. ',
        'Unshare the current team-area version(s) first (District review in the Admin panel) ',
        'before publishing a different health-area version.'
      ))
    }

    # Unshare whatever is currently shared for this district+campaign
    DBI::dbExecute(conn, "
      UPDATE mapping_versions
      SET is_shared = FALSE
      WHERE district_name = $1 AND campaign_id = $2
        AND is_shared = TRUE AND version_id != $3
    ", list(target$district_name[1], target$campaign_id[1], as.integer(version_id)))

    # Share the target
    DBI::dbExecute(conn, "
      UPDATE mapping_versions
      SET is_shared = TRUE, shared_at = NOW(), last_updated_at = NOW()
      WHERE version_id = $1
    ", list(as.integer(version_id)))

    DBI::dbCommit(conn)
    invisible(TRUE)
  }, error = function(e) {
    tryCatch(DBI::dbRollback(conn), error = function(e2) NULL)
    cat('[db] publish_version error:', e$message, '\n')
    stop(e)
  })
}

#' Whether ANY health area in this (district, campaign) has a current
#' (is_shared=TRUE, not archived) team-area version — the trigger for
#' locking the health-area track against regular-user publishing. Standalone,
#' pool-level version (its own connection checkout) for callers outside an
#' open transaction — e.g. the submit-flow UI checking whether to even show
#' a "make current" option, before the user has clicked anything.
#' db_publish_version() does its own equivalent check inline instead of
#' calling this, to avoid holding two pool connections for one publish call.
#'
#' Deliberately district-wide, not per-health-area: promoting a different
#' health-area version could invalidate team-area work downstream even for
#' health areas whose own shape didn't change, so every health area in the
#' district locks together, not just the one(s) with current team areas.
db_district_has_locked_team_areas <- function(pool, campaign_id, district_name) {
  row <- tryCatch(
    .db_query(pool, paste0("
      SELECT 1 AS x FROM team_area_versions t JOIN campaigns c ON c.campaign_id = t.campaign_id
      WHERE t.campaign_id = ?c AND t.district_name = ?d
        AND t.is_shared = TRUE AND t.archived_at IS NULL
        AND ", .TEAM_AREAS_ON_SQL, "
      LIMIT 1
    "), list(c = as.integer(campaign_id), d = district_name)),
    error = function(e) { cat('[db] district_has_locked_team_areas error:', e$message, '\n'); NULL }
  )
  !is.null(row) && nrow(row) > 0
}


# =============================================================================
# SECTION 9: Archive / delete / unshare  (admin)
# =============================================================================

# Archiving also unpublishes: an archived row is hidden from every lookup,
# so leaving is_shared = TRUE on it left the district with a "current"
# version nothing can see (and its team areas pinned to it).
db_archive_version <- function(pool, version_id) {
  .db_execute(pool, "UPDATE mapping_versions SET archived_at = NOW(), is_shared = FALSE WHERE version_id = ?v",
              list(v = as.integer(version_id)))
}

#' Unshare a version WITHOUT publishing a replacement — leaves the
#' district+campaign with no current shared version at all. Distinct from
#' db_publish_version, which always shares something new. This is the
#' admin action for "this shouldn't be the official version anymore" when
#' there isn't yet a better one to put in its place. The version itself
#' (and its owner's access to it) is untouched — only is_shared changes.
db_unshare_version <- function(pool, version_id) {
  .db_execute(pool, "
    UPDATE mapping_versions SET is_shared = FALSE, last_updated_at = NOW()
    WHERE version_id = ?v
  ", list(v = as.integer(version_id)))
}


# =============================================================================
# SECTION 10: Admin progress table  (all shared versions, one row per district)
# =============================================================================

#' One row per district with a current health-area version for this
#' campaign, plus how many of its health areas ALSO have a current
#' team-area version (team_areas_mapped_count out of length(dfa_names)).
#' The join's subquery columns are deliberately renamed (tav_district_name,
#' not district_name) to avoid ambiguity against mapping_versions' own
#' district_name/campaign_id in the unqualified .mv_meta_cols select list.
db_get_campaign_progress <- function(pool, campaign_id) {
  tryCatch(
    .db_query(pool, sprintf("
      SELECT %s, dfa_names, COALESCE(tav.team_area_count, 0) AS team_areas_mapped_count
      FROM mapping_versions
      LEFT JOIN (
        SELECT district_name AS tav_district_name, campaign_id AS tav_campaign_id,
               COUNT(DISTINCT health_area_name)::int AS team_area_count
        FROM team_area_versions
        WHERE is_shared = TRUE AND archived_at IS NULL
        GROUP BY district_name, campaign_id
      ) tav ON tav.tav_district_name = mapping_versions.district_name
           AND tav.tav_campaign_id   = mapping_versions.campaign_id
      WHERE mapping_versions.campaign_id = ?c
        AND mapping_versions.is_shared = TRUE AND mapping_versions.archived_at IS NULL
      ORDER BY mapping_versions.district_name
    ", .mv_meta_cols), list(c = as.integer(campaign_id))),
    error = function(e) { cat('[db] get_campaign_progress error:', e$message, '\n'); NULL }
  )
}


# =============================================================================
# SECTION 11: Generation settings  (global default + optional per-campaign override)
# =============================================================================

#' Effective value for a setting: per-campaign override if present, else
#' global default. Returns NA if neither exists.
db_get_generation_setting <- function(pool, setting_key, campaign_id = NULL) {
  if (!is.null(campaign_id)) {
    row <- .db_query(pool, "
      SELECT setting_value FROM generation_settings
      WHERE setting_key = ?k AND campaign_id = ?c
    ", list(k = setting_key, c = as.integer(campaign_id)))
    if (nrow(row) > 0) return(as.numeric(row$setting_value[1]))
  }
  row <- .db_query(pool, "
    SELECT setting_value FROM generation_settings
    WHERE setting_key = ?k AND campaign_id IS NULL
  ", list(k = setting_key))
  if (nrow(row) == 0) return(NA_real_)
  as.numeric(row$setting_value[1])
}

db_get_all_generation_settings <- function(pool, campaign_id = NULL) {
  .db_query(pool, "
    SELECT setting_key, campaign_id, setting_value, description, updated_by, updated_at
    FROM generation_settings
    ORDER BY setting_key, campaign_id NULLS FIRST
  ")
}

db_set_generation_setting <- function(pool, setting_key, setting_value, updated_by,
                                      campaign_id = NULL, description = NULL) {
  if (is.null(campaign_id)) {
    .db_execute(pool, "
      INSERT INTO generation_settings (setting_key, campaign_id, setting_value, description, updated_by, updated_at)
      VALUES (?k, NULL, ?v, ?d, ?u, NOW())
      ON CONFLICT (setting_key) WHERE campaign_id IS NULL DO UPDATE SET
        setting_value = EXCLUDED.setting_value,
        description   = COALESCE(EXCLUDED.description, generation_settings.description),
        updated_by    = EXCLUDED.updated_by,
        updated_at    = NOW()
    ", list(k = setting_key, v = as.numeric(setting_value),
            d = description %||% NA_character_, u = updated_by))
  } else {
    .db_execute(pool, "
      INSERT INTO generation_settings (setting_key, campaign_id, setting_value, description, updated_by, updated_at)
      VALUES (?k, ?c, ?v, ?d, ?u, NOW())
      ON CONFLICT (setting_key, campaign_id) WHERE campaign_id IS NOT NULL DO UPDATE SET
        setting_value = EXCLUDED.setting_value,
        description   = COALESCE(EXCLUDED.description, generation_settings.description),
        updated_by    = EXCLUDED.updated_by,
        updated_at    = NOW()
    ", list(k = setting_key, c = as.integer(campaign_id), v = as.numeric(setting_value),
            d = description %||% NA_character_, u = updated_by))
  }
}


# =============================================================================
# SECTION 12: Admin-configurable data source URLs (subdivisions, IDP only —
#             health-facility ODK/Kobo endpoints stay hardcoded per config)
# =============================================================================

db_get_data_source_url <- function(pool, setting_key, campaign_id = NULL) {
  if (!is.null(campaign_id)) {
    row <- .db_query(pool, "
      SELECT setting_value FROM data_source_settings
      WHERE setting_key = ?k AND campaign_id = ?c
    ", list(k = setting_key, c = as.integer(campaign_id)))
    if (nrow(row) > 0) return(row$setting_value[1])
  }
  row <- .db_query(pool, "
    SELECT setting_value FROM data_source_settings
    WHERE setting_key = ?k AND campaign_id IS NULL
  ", list(k = setting_key))
  if (nrow(row) == 0) return(NULL)
  row$setting_value[1]
}

db_set_data_source_url <- function(pool, setting_key, url, updated_by, campaign_id = NULL) {
  if (is.null(campaign_id)) {
    .db_execute(pool, "
      INSERT INTO data_source_settings (setting_key, campaign_id, setting_value, updated_by, updated_at)
      VALUES (?k, NULL, ?v, ?u, NOW())
      ON CONFLICT (setting_key) WHERE campaign_id IS NULL DO UPDATE SET
        setting_value = EXCLUDED.setting_value,
        updated_by    = EXCLUDED.updated_by,
        updated_at    = NOW()
    ", list(k = setting_key, v = url, u = updated_by))
  } else {
    .db_execute(pool, "
      INSERT INTO data_source_settings (setting_key, campaign_id, setting_value, updated_by, updated_at)
      VALUES (?k, ?c, ?v, ?u, NOW())
      ON CONFLICT (setting_key, campaign_id) WHERE campaign_id IS NOT NULL DO UPDATE SET
        setting_value = EXCLUDED.setting_value,
        updated_by    = EXCLUDED.updated_by,
        updated_at    = NOW()
    ", list(k = setting_key, c = as.integer(campaign_id), v = url, u = updated_by))
  }
}

db_get_data_source_url_campaign_specific <- function(pool, setting_key, campaign_id) {
  # Deliberately NO fallback to the global row -- used only by admin UI
  # that needs to distinguish "this campaign has its own override" from
  # "this campaign is inheriting the global default" (db_get_data_source_
  # url()'s own fallback-aware lookup would make those look identical).
  if (is.null(campaign_id)) return(NULL)
  row <- .db_query(pool, "
    SELECT setting_value FROM data_source_settings
    WHERE setting_key = ?k AND campaign_id = ?c
  ", list(k = setting_key, c = as.integer(campaign_id)))
  if (nrow(row) == 0) return(NULL)
  row$setting_value[1]
}

db_delete_data_source_url <- function(pool, setting_key, campaign_id) {
  # campaign_id must be non-NULL -- deleting the global (campaign_id IS
  # NULL) row is never exposed to the admin UI, only per-campaign
  # overrides are removable this way (reverting that campaign back to
  # inheriting the global default).
  if (is.null(campaign_id)) return(invisible(FALSE))
  .db_execute(pool, "
    DELETE FROM data_source_settings WHERE setting_key = ?k AND campaign_id = ?c
  ", list(k = setting_key, c = as.integer(campaign_id)))
  invisible(TRUE)
}


# =============================================================================
# SECTION 13: Team area versions
#
# Independently versioned/publishable per (owner, campaign, district,
# health_area_name), pinned to the specific health-area version they were
# drawn against via based_on_health_area_version_id. Mirrors mapping_versions'
# ownership/fork-on-edit/publish pattern closely, with three deliberate
# differences:
#   - Publish scope is (district, campaign, health_area_name), not
#     (district, campaign) -- multiple health areas in the same district can
#     each have their own independently-current team-area version.
#   - No branch/carry-forward choice at draft-creation time -- team areas
#     are only ever drawn against a district's CURRENT health-area version,
#     so "start a draft" always means db_create_team_area_draft(), pinned to
#     whatever's current right now. (Carry-forward DOES still apply at the
#     campaign-district-assignment level -- see db_carry_forward_district_
#     to_campaign() in SECTION 14 -- but that's an admin bulk action copying
#     an already-published pair forward, not a per-user choice at this level.)
#   - db_publish_team_area() does a final, authoritative staleness check
#     before sharing -- publishing a version pinned to a health-area
#     boundary that's no longer current is always refused, published or not.
# =============================================================================

.tav_meta_cols <- paste(
  "team_version_id, owner_username, campaign_id, district_name, health_area_name,",
  "based_on_health_area_version_id, version_number, branched_from_id,",
  "is_shared, shared_at, created_at, last_updated_at, archived_at, submitted_by,",
  "health_area_id, facility_id, dist_uid"
)

.tav_full_cols <- paste(
  .tav_meta_cols, ",",
  "saved_team_sf, team_names, current_team_assignments,",
  "smoothed_team_sf, smoothing_generated_at, team_field_pop_overrides, team_worldpop_pop, team_ids, paint_grid_spec"
)

.parse_tav_row <- function(r) {
  list(
    team_version_id                 = as.integer(r$team_version_id),
    owner_username                   = r$owner_username,
    campaign_id                       = as.integer(r$campaign_id),
    district_name                      = r$district_name,
    dist_uid                           = if (is.null(r$dist_uid) || is.na(r$dist_uid)) NULL else r$dist_uid,
    health_area_name                    = r$health_area_name,
    health_area_id                      = if (is.null(r$health_area_id) || is.na(r$health_area_id)) NULL else r$health_area_id,
    facility_id                         = if (is.null(r$facility_id) || is.na(r$facility_id)) NULL else r$facility_id,
    based_on_health_area_version_id       = as.integer(r$based_on_health_area_version_id),
    version_number                          = as.integer(r$version_number),
    branched_from_id                          = if (is.na(r$branched_from_id)) NULL else as.integer(r$branched_from_id),
    is_shared                                     = isTRUE(r$is_shared),
    shared_at                                       = r$shared_at,
    created_at                                        = r$created_at,
    last_updated_at                                     = r$last_updated_at,
    archived_at                                           = r$archived_at,
    submitted_by                                            = r$submitted_by,
    snap = list(
      saved_team_sf                = .from_json_sf_db(r$saved_team_sf %||% NA_character_),
      team_names                     = .from_json_vec_db(r$team_names %||% NA_character_),
      current_team_assignments         = .from_json_vec_db(r$current_team_assignments %||% NA_character_),
      smoothed_team_sf                    = .from_json_sf_db(r$smoothed_team_sf %||% NA_character_),
      team_field_pop_overrides               = .from_json_db(r$team_field_pop_overrides %||% NA_character_),
      team_worldpop_pop                         = .from_json_db(r$team_worldpop_pop %||% NA_character_),
      # {team name: team_id} -- see .resolve_team_ids()
      team_ids                                  = .from_json_db(r$team_ids %||% NA_character_),
      # Paint grid the team assignments belong to (helpers/variable_grid.R);
      # NULL = the standard grid, as for every layout saved before it existed.
      paint_grid_spec                           = normalize_grid_spec(.from_json_db(r$paint_grid_spec %||% NA_character_))
    )
  )
}

#' Give every team in a team-area version a stable team_id: the ID the
#' session sent for that name (which follows in-session renames), else the
#' one already stored under that name, else a new one.
.resolve_team_ids <- function(conn, team_version_id, session_ids = NULL) {
  r <- DBI::dbGetQuery(conn, "SELECT team_names::text n, team_ids::text ids FROM team_area_versions WHERE team_version_id = $1",
                       list(as.integer(team_version_id)))
  if (nrow(r) == 0) return(invisible(NULL))
  reserved <- if (exists('extra_dfa_names')) extra_dfa_names else c('Inaccessible', 'Unpopulated')
  nm <- setdiff(unique(as.character(unlist(.from_json_vec_db(r$n[1])))), reserved)
  old <- .from_json_db(r$ids[1]) %||% list(); session_ids <- session_ids %||% list()
  used <- character(0); out <- list()
  for (n in nm) {
    tid <- session_ids[[n]] %||% old[[n]]
    if (is.null(tid) || tid %in% used) tid <- DBI::dbGetQuery(conn,
      "SELECT 'TA-' || substr(md5(random()::text || clock_timestamp()::text), 1, 12) AS id")$id[1]
    used <- c(used, tid); out[[n]] <- tid
  }
  DBI::dbExecute(conn, "UPDATE team_area_versions SET team_ids = CAST($1 AS jsonb) WHERE team_version_id = $2",
                 list(as.character(jsonlite::toJSON(if (length(out)) out else structure(list(), names = character(0)), auto_unbox = TRUE)),
                      as.integer(team_version_id)))
  invisible(out)
}

.next_team_version_number <- function(conn, owner_username, campaign_id, district_name, health_area_name) {
  res <- DBI::dbGetQuery(conn, "
    SELECT COALESCE(MAX(version_number), 0) + 1 AS nv FROM team_area_versions
    WHERE owner_username = $1 AND campaign_id = $2 AND district_name = $3 AND health_area_name = $4
  ", list(owner_username, as.integer(campaign_id), district_name, health_area_name))
  as.integer(res$nv[1])
}

#' Whether a team-area version's pinned health-area version is still the
#' district's current shared one. TRUE = stale. Checked uniformly for
#' published AND unpublished/draft rows — an in-progress draft built on a
#' boundary that's no longer current is just as stale as a published one.
#' There is no reconciliation: a stale version simply can't be published
#' as current until its pinned health-area version is made current again.
#' Returns NA if the team-area version itself doesn't exist.
db_check_team_area_staleness <- function(pool, team_version_id) {
  row <- tryCatch(
    .db_query(pool, "
      SELECT tav.based_on_health_area_version_id,
             mv_current.version_id AS current_health_area_version_id
      FROM team_area_versions tav
      LEFT JOIN mapping_versions mv_current
        ON mv_current.district_name = tav.district_name
       AND mv_current.campaign_id   = tav.campaign_id
       AND mv_current.is_shared     = TRUE
       AND mv_current.archived_at  IS NULL
      WHERE tav.team_version_id = ?v
    ", list(v = as.integer(team_version_id))),
    error = function(e) { cat('[db] check_team_area_staleness error:', e$message, '\n'); NULL }
  )
  if (is.null(row) || nrow(row) == 0) return(NA)
  if (is.na(row$current_health_area_version_id[1])) return(TRUE)
  !identical(as.integer(row$based_on_health_area_version_id[1]),
            as.integer(row$current_health_area_version_id[1]))
}

#' Start a brand-new team-area draft for one health area, pinned to
#' based_on_version_id — the district's CURRENT health-area version at the
#' time work begins. Callers must have already confirmed this is current;
#' there is no branch/carry-forward choice at this level, unlike health
#' areas — a team-area draft always starts from whatever's current right now.
db_create_team_area_draft <- function(pool, owner_username, campaign_id, district_name,
                                      health_area_name, based_on_version_id) {
  conn <- pool::poolCheckout(pool)
  on.exit(pool::poolReturn(conn))
  tryCatch({
    # The health area's ID and its coordination site's facility_id, from
    # the pinned version -- required (NOT NULL), so a team layout is never
    # attached to a health area by name alone.
    ids <- DBI::dbGetQuery(conn, "
      SELECT health_area_ids -> $2::text ->> 'health_area_id' AS hid, health_area_ids -> $2::text ->> 'facility_id' AS fid
      FROM mapping_versions WHERE version_id = $1", list(as.integer(based_on_version_id), health_area_name))
    if (nrow(ids) == 0 || is.na(ids$hid[1]) || is.na(ids$fid[1]))
      stop(sprintf('"%s" has no health area ID / coordination site ID in this map -- re-submit the health areas first.', health_area_name))
    ver <- .next_team_version_number(conn, owner_username, campaign_id, district_name, health_area_name)
    row <- DBI::dbGetQuery(conn, "
      INSERT INTO team_area_versions
        (owner_username, campaign_id, district_name, health_area_name,
         based_on_health_area_version_id, version_number, submitted_by, health_area_id, facility_id)
      VALUES ($1, $2, $3, $4, $5, $6, $1, $7, $8)
      RETURNING team_version_id
    ", list(owner_username, as.integer(campaign_id), district_name, health_area_name,
             as.integer(based_on_version_id), ver, ids$hid[1], ids$fid[1]))
    as.integer(row$team_version_id[1])
  }, error = function(e) { cat('[db] create_team_area_draft error:', e$message, '\n'); NULL })
}

#' Plain branch/fork of a team-area version — used for the normal "editing
#' a shared version forks a new one" rule. Keeps the SAME
#' based_on_health_area_version_id as the source; a branch never changes
#' what boundary it's pinned to — there is no other way to change that
#' pin, since team-area versions stay permanently tied to the health-area
#' version they were drawn against.
db_branch_team_area_version <- function(pool, source_team_version_id, owner_username) {
  conn <- pool::poolCheckout(pool)
  on.exit(pool::poolReturn(conn))
  tryCatch({
    src <- DBI::dbGetQuery(conn, "
      SELECT campaign_id, district_name, health_area_name
      FROM team_area_versions WHERE team_version_id = $1
    ", list(as.integer(source_team_version_id)))
    if (nrow(src) == 0) stop('source team-area version not found')

    ver <- .next_team_version_number(conn, owner_username, src$campaign_id[1],
                                     src$district_name[1], src$health_area_name[1])
    row <- DBI::dbGetQuery(conn, "
      INSERT INTO team_area_versions (
        owner_username, campaign_id, district_name, health_area_name,
        based_on_health_area_version_id, version_number, branched_from_id, submitted_by,
        saved_team_sf, team_names, current_team_assignments,
        smoothed_team_sf, smoothing_generated_at, team_field_pop_overrides, team_worldpop_pop,
        health_area_id, facility_id, team_ids, paint_grid_spec
      )
      SELECT
        $2, campaign_id, district_name, health_area_name,
        based_on_health_area_version_id, $3, team_version_id, $2,
        saved_team_sf, team_names, current_team_assignments,
        smoothed_team_sf, smoothing_generated_at, team_field_pop_overrides, team_worldpop_pop,
        health_area_id, facility_id, team_ids, paint_grid_spec
      FROM team_area_versions
      WHERE team_version_id = $1
      RETURNING team_version_id
    ", list(as.integer(source_team_version_id), owner_username, ver))
    if (nrow(row) == 0) stop('branch failed')
    as.integer(row$team_version_id[1])
  }, error = function(e) { cat('[db] branch_team_area_version error:', e$message, '\n'); NULL })
}

#' Write team-area progress. If team_version_id points at a row the caller
#' owns and that is NOT shared, updates it in place. If the row IS shared,
#' forks a new version first (same "editing after publish creates a new
#' version" rule as db_submit_stage_v2) and writes to that instead — the
#' new team_version_id is returned so the caller can follow it. Unlike
#' db_submit_stage_v2 there's no multi-stage dispatch — team areas have
#' only ever the one kind of progress to write.
db_submit_team_area_stage <- function(pool, team_version_id, username, data) {
  conn <- pool::poolCheckout(pool)
  on.exit(pool::poolReturn(conn))

  cur <- DBI::dbGetQuery(conn,
    "SELECT team_version_id, owner_username, is_shared FROM team_area_versions WHERE team_version_id = $1",
    list(as.integer(team_version_id)))
  if (nrow(cur) == 0) stop('team-area version not found')

  target_id <- as.integer(cur$team_version_id[1])

  # Fork owned by the editor, same reasoning as db_submit_stage_v2().
  if (isTRUE(cur$is_shared[1])) {
    target_id <- db_branch_team_area_version(pool, target_id,
                                             if (nzchar(username %||% '')) username else cur$owner_username[1])
    if (is.null(target_id)) stop('failed to fork team-area version for edit')
  }

  tryCatch({
    DBI::dbExecute(conn, "
      UPDATE team_area_versions SET
        submitted_by              = $2,
        last_updated_at            = NOW(),
        saved_team_sf                = COALESCE($3, saved_team_sf),
        team_names                     = COALESCE($4, team_names),
        current_team_assignments         = COALESCE($5, current_team_assignments),
        smoothed_team_sf                   = COALESCE($6, smoothed_team_sf),
        smoothing_generated_at               = CASE WHEN $6 IS NOT NULL THEN NOW() ELSE smoothing_generated_at END,
        team_field_pop_overrides               = COALESCE($7, team_field_pop_overrides),
        team_worldpop_pop                        = COALESCE($8, team_worldpop_pop),
        -- written only when the caller passes paint_grid_spec (the Team
        -- Areas tab always does; NA = standard grid), see db_submit_stage_v2
        paint_grid_spec = CASE WHEN $9 THEN $10::jsonb ELSE paint_grid_spec END
      WHERE team_version_id = $1
    ", list(
      target_id, username,
      .to_json_for_db(data$saved_team_sf), .to_json_for_db(data$team_names),
      .to_json_for_db(data$current_team_assignments), .to_json_for_db(data$smoothed_team_sf),
      # This column was previously never written at all -- the UPDATE
      # statement simply didn't have it, so every team-level field
      # population a user entered was silently discarded on submit no
      # matter what the R side sent. Confirmed as the actual root cause
      # of a real reported bug (entered field values reverting to the
      # calculated proportional-share estimate every time the data was
      # read back), not a display or calculation bug.
      .to_json_for_db(data$team_field_pop_overrides),
      # Computed WorldPop snapshot -- same lifecycle as the boundary it
      # was computed from, stored so it's never re-extracted from the
      # raster on every read.
      .to_json_for_db(data$team_worldpop_pop),
      'paint_grid_spec' %in% names(data),
      if (is.list(data$paint_grid_spec)) grid_spec_json(data$paint_grid_spec) else NA_character_
    ))
  }, error = function(e) {
    cat('[db] submit_team_area_stage UPDATE error:', e$message, '\n')
    stop(e)
  })

  # Stable team IDs, plus the health area / coordination site IDs from the
  # pinned health-area version. Never fails the save itself.
  tryCatch({
    .resolve_team_ids(conn, target_id, data$team_ids)
    pinned <- DBI::dbGetQuery(conn, "SELECT based_on_health_area_version_id b FROM team_area_versions WHERE team_version_id = $1",
                              list(target_id))$b[1]
    if (!is.na(pinned)) .sync_team_area_ids(conn, pinned)
  }, error = function(e) cat('[db] team ids error:', conditionMessage(e), '\n'))

  invisible(target_id)
}

#' health_area_id of a health area, by its name in the district's current
#' published health-area version (NULL if none). Screens pick a health area
#' by name; every team-area lookup below then goes by this ID, so team
#' areas stay attached to their health area through renames.
db_health_area_id_for_name <- function(pool, campaign_id, district_name, health_area_name) {
  if (is.null(health_area_name) || !nzchar(health_area_name)) return(NULL)
  r <- tryCatch(.db_query(pool, "
      SELECT health_area_ids -> ?h ->> 'health_area_id' AS id FROM mapping_versions
      WHERE campaign_id = ?c AND district_name = ?d AND is_shared = TRUE AND archived_at IS NULL LIMIT 1",
    list(c = as.integer(campaign_id), d = district_name, h = health_area_name)), error = function(e) NULL)
  id <- if (!is.null(r) && nrow(r) > 0) r$id[1] else NA_character_
  if (is.na(id) || !nzchar(id)) NULL else id
}

# WHERE fragment matching one health area's team-area rows -- by
# health_area_id only (every row has one; NOT NULL in the schema). No
# health area ID -> matches nothing, never a fallback to the name.
.tav_ha_clause <- function(ha_id) if (is.null(ha_id)) "FALSE" else "health_area_id = ?hid"
.tav_ha_params <- function(ha_id) if (is.null(ha_id)) list() else list(hid = ha_id)

#' The current shared (published) team-area version for one health area, if
#' any. NULL when the campaign has team areas off, which is what keeps them
#' out of every map and export.
db_get_current_team_area_version <- function(pool, campaign_id, district_name, health_area_name) {
  hid <- db_health_area_id_for_name(pool, campaign_id, district_name, health_area_name)
  if (is.null(hid)) return(NULL)
  rows <- tryCatch(
    .db_query(pool, sprintf("
      SELECT %s FROM team_area_versions
      WHERE campaign_id = ?c AND %s
        AND is_shared = TRUE AND archived_at IS NULL
        AND EXISTS (SELECT 1 FROM campaigns c WHERE c.campaign_id = ?c AND %s)
      ORDER BY shared_at DESC NULLS LAST
      LIMIT 1
    ", .tav_full_cols, .tav_ha_clause(hid), .TEAM_AREAS_ON_SQL), c(list(c = as.integer(campaign_id)), .tav_ha_params(hid))),
    error = function(e) { cat('[db] get_current_team_area_version error:', e$message, '\n'); NULL }
  )
  if (is.null(rows) || nrow(rows) == 0) return(NULL)
  .parse_tav_row(rows[1, ])
}

#' A user's own version history for one health area (metadata only) — for
#' the "your other drafts" dropdown in the team-area picker modal.
db_get_owner_team_versions <- function(pool, owner_username, campaign_id, district_name, health_area_name) {
  hid <- db_health_area_id_for_name(pool, campaign_id, district_name, health_area_name)
  .db_query(pool, sprintf("
    SELECT %s FROM team_area_versions
    WHERE owner_username = ?u AND campaign_id = ?c AND %s
      AND archived_at IS NULL
    ORDER BY created_at DESC
  ", .tav_meta_cols, .tav_ha_clause(hid)), c(list(u = owner_username, c = as.integer(campaign_id)),
                                            .tav_ha_params(hid)))
}

#' Full team-area version history for a district, optionally scoped to one
#' campaign and/or one health area (either or both NULL = no filter on that
#' dimension — NULL campaign_id means "all campaigns", matching
#' db_get_version_history()'s identical pattern; NULL health_area_name
#' means "every health area" — for the admin district-review section's
#' "team areas grouped by health area" view).
db_get_team_area_version_history <- function(pool, district_name, campaign_id = NULL, health_area_name = NULL) {
  where_clauses <- c("district_name = ?d")
  params <- list(d = district_name)
  if (!is.null(campaign_id)) {
    where_clauses <- c(where_clauses, "campaign_id = ?c")
    params$c <- as.integer(campaign_id)
  }
  if (!is.null(health_area_name)) {
    hid <- if (!is.null(campaign_id)) db_health_area_id_for_name(pool, campaign_id, district_name, health_area_name) else NULL
    where_clauses <- c(where_clauses, .tav_ha_clause(hid))
    params <- c(params, .tav_ha_params(hid))
  }
  .db_query(pool, sprintf("
    SELECT %s FROM team_area_versions
    WHERE %s
    ORDER BY health_area_name, created_at DESC
  ", .tav_meta_cols, paste(where_clauses, collapse = " AND ")), params)
}

#' A single team-area version by id, full data.
db_get_team_area_version_by_id <- function(pool, team_version_id) {
  rows <- tryCatch(
    .db_query(pool, sprintf("
      SELECT %s FROM team_area_versions WHERE team_version_id = ?v
    ", .tav_full_cols), list(v = as.integer(team_version_id))),
    error = function(e) { cat('[db] get_team_area_version_by_id error:', e$message, '\n'); NULL }
  )
  if (is.null(rows) || nrow(rows) == 0) return(NULL)
  .parse_tav_row(rows[1, ])
}

#' Publish a team-area version as the current shared version for its
#' (district, campaign, health_area_name). Same unshare-then-share
#' transaction pattern as db_publish_version(). Also does a FINAL,
#' authoritative staleness check right before sharing — refuses if the
#' pinned health-area version is no longer current, even if the caller
#' already checked this at draft-open time (a long editing session could
#' see the health-area version change underneath it while the user was
#' working). This IS the admin "restore" mechanism too — restoring an old
#' version is just publishing it; if it's stale, it's refused exactly
#' like any other stale publish attempt. There is no reconciliation —
#' making the pinned health-area version current again is the only way
#' to un-stale it. No role-gating here — unlike health-area publish,
#' team-area publish never invalidates anything else downstream.
db_publish_team_area <- function(pool, team_version_id) {
  conn <- pool::poolCheckout(pool)
  on.exit(pool::poolReturn(conn))

  tryCatch({
    DBI::dbBegin(conn)

    target <- DBI::dbGetQuery(conn, "
      SELECT team_version_id, campaign_id, district_name, health_area_name,
             based_on_health_area_version_id, health_area_id
      FROM team_area_versions WHERE team_version_id = $1
    ", list(as.integer(team_version_id)))
    if (nrow(target) == 0) stop('team-area version not found')
    on <- DBI::dbGetQuery(conn, paste0("SELECT ", .TEAM_AREAS_ON_SQL, " AS on_ FROM campaigns c WHERE campaign_id = $1"),
                          list(target$campaign_id[1]))$on_
    if (!isTRUE(on)) stop('Team areas are turned off for this campaign.')

    current_ha <- DBI::dbGetQuery(conn, "
      SELECT version_id FROM mapping_versions
      WHERE district_name = $1 AND campaign_id = $2 AND is_shared = TRUE AND archived_at IS NULL
    ", list(target$district_name[1], target$campaign_id[1]))

    if (nrow(current_ha) == 0 ||
        !identical(as.integer(current_ha$version_id[1]), as.integer(target$based_on_health_area_version_id[1]))) {
      stop(paste0(
        'This team-area version is pinned to a health-area boundary that is no ',
        'longer current. Make that health-area version current again before publishing.'
      ))
    }

    # One published team layout per health area, by health_area_id (so a
    # layout published before a rename is replaced too).
    DBI::dbExecute(conn, "
      UPDATE team_area_versions
      SET is_shared = FALSE
      WHERE campaign_id = $1 AND health_area_id = $2
        AND is_shared = TRUE AND team_version_id != $3
    ", list(target$campaign_id[1], target$health_area_id[1], as.integer(team_version_id)))

    DBI::dbExecute(conn, "
      UPDATE team_area_versions
      SET is_shared = TRUE, shared_at = NOW(), last_updated_at = NOW()
      WHERE team_version_id = $1
    ", list(as.integer(team_version_id)))

    DBI::dbCommit(conn)
    invisible(TRUE)
  }, error = function(e) {
    tryCatch(DBI::dbRollback(conn), error = function(e2) NULL)
    cat('[db] publish_team_area error:', e$message, '\n')
    stop(e)
  })
}

db_unshare_team_area_version <- function(pool, team_version_id) {
  .db_execute(pool, "
    UPDATE team_area_versions SET is_shared = FALSE, last_updated_at = NOW()
    WHERE team_version_id = ?v
  ", list(v = as.integer(team_version_id)))
}

db_archive_team_area_version <- function(pool, team_version_id) {
  # Unpublished too, same reasoning as db_archive_version().
  .db_execute(pool, "UPDATE team_area_versions SET archived_at = NOW(), is_shared = FALSE WHERE team_version_id = ?v",
              list(v = as.integer(team_version_id)))
}

#' Per-health-area team-area status for one district+campaign — one row per
#' health area name (from the current health-area version's dfa_names,
#' excluding Inaccessible/Unpopulated), with whether it has a current
#' team-area version and who/when. Used by both the intro table's
#' team-area drill-down and the admin district-review section. Empty
#' data frame (not NULL) if there's no current health-area version yet, or
#' it has no real health areas — callers can treat both the same way
#' ("nothing to show") without an extra is.null() check.
db_get_district_team_area_summary <- function(pool, campaign_id, district_name) {
  empty <- data.frame(health_area_name = character(0), health_area_id = character(0), has_current = logical(0),
                      owner_username = character(0), shared_at = as.POSIXct(character(0)))

  current_ha <- db_get_shared_version(pool, campaign_id, district_name)
  if (is.null(current_ha) || is.null(current_ha$snap$dfa_names)) return(empty)

  ha_names <- setdiff(unlist(current_ha$snap$dfa_names), c('Inaccessible', 'Unpopulated'))
  if (length(ha_names) == 0) return(empty)

  current_teams <- tryCatch(
    .db_query(pool, "
      SELECT health_area_name, health_area_id, owner_username, shared_at
      FROM team_area_versions
      WHERE campaign_id = ?c AND district_name = ?d AND is_shared = TRUE AND archived_at IS NULL
    ", list(c = as.integer(campaign_id), d = district_name)),
    error = function(e) NULL
  )

  ids <- current_ha$snap$health_area_ids %||% list()
  out <- data.frame(health_area_name = ha_names,
                    health_area_id = vapply(ha_names, function(n) as.character(ids[[n]]$health_area_id %||% NA_character_), character(1), USE.NAMES = FALSE),
                    stringsAsFactors = FALSE)
  if (!is.null(current_teams) && nrow(current_teams) > 0) {
    # Team layouts belong to a health area by health_area_id.
    k <- match(out$health_area_id, current_teams$health_area_id)
    out$owner_username <- current_teams$owner_username[k]
    out$shared_at <- current_teams$shared_at[k]
  } else {
    out$owner_username <- NA_character_
    out$shared_at <- as.POSIXct(NA)
  }
  out$has_current <- !is.na(out$owner_username)
  out[order(out$health_area_name), ]
}


# =============================================================================
# SECTION 14: Campaign-district assignment
#
# Campaigns no longer implicitly apply to every district — a district must
# be explicitly assigned before it appears anywhere in the app for that
# campaign. An ongoing, revisitable admin action (not fixed at campaign
# creation) — see mod_admin_tab_v2.R's "Manage districts" per campaign.
# =============================================================================

#' Districts currently assigned to a campaign.
db_get_campaign_districts <- function(pool, campaign_id) {
  tryCatch(
    .db_query(pool, "
      SELECT district_name, added_at, added_by, mapping_scope FROM campaign_districts
      WHERE campaign_id = ?c ORDER BY district_name
    ", list(c = as.integer(campaign_id))),
    error = function(e) { cat('[db] get_campaign_districts error:', e$message, '\n'); NULL }
  )
}

#' Assign one district to a campaign. No-op (ON CONFLICT DO NOTHING) if
#' already assigned — the carry-forward prompt is only offered for
#' districts genuinely NEW to the campaign (see mod_admin_tab_v2.R), so
#' re-assigning an already-assigned district should never re-trigger it.
#' mapping_scope: 'full' (default) or 'partial' -- see server.R's
#' planning_area_sf reactive for what this actually changes. ON CONFLICT
#' DO NOTHING means re-assigning an already-assigned district does NOT
#' update its existing mapping_scope -- use db_set_district_mapping_scope()
#' to change scope on a district already in the campaign.
db_assign_district_to_campaign <- function(pool, campaign_id, district_name, added_by, mapping_scope = 'full') {
  .db_execute(pool, "
    INSERT INTO campaign_districts (campaign_id, district_name, added_by, mapping_scope)
    VALUES (?c, ?d, ?u, ?s)
    ON CONFLICT (campaign_id, district_name) DO NOTHING
  ", list(c = as.integer(campaign_id), d = district_name, u = added_by, s = mapping_scope))
}

#' Change an already-assigned district's mapping scope. Separate from
#' db_assign_district_to_campaign() since that one's ON CONFLICT DO
#' NOTHING deliberately never updates an existing row (re-checking an
#' already-assigned district in the Manage Districts modal shouldn't
#' silently reset its scope back to whatever was passed).
db_set_district_mapping_scope <- function(pool, campaign_id, district_name, mapping_scope) {
  .db_execute(pool, "
    UPDATE campaign_districts SET mapping_scope = ?s
    WHERE campaign_id = ?c AND district_name = ?d
  ", list(s = mapping_scope, c = as.integer(campaign_id), d = district_name))
}

db_remove_district_from_campaign <- function(pool, campaign_id, district_name) {
  .db_execute(pool, "
    DELETE FROM campaign_districts WHERE campaign_id = ?c AND district_name = ?d
  ", list(c = as.integer(campaign_id), d = district_name))
}

# Campaigns never used as a carry-forward source (compared case-insensitively,
# ignoring leading/trailing spaces).
CARRY_FORWARD_EXCLUDED_CAMPAIGNS <- c('practice campaign')

#' Where a district would be carried forward from when it's assigned to
#' target_campaign_id. Looks at the MOST RECENT earlier campaign (by
#' start_date, never one in CARRY_FORWARD_EXCLUDED_CAMPAIGNS, inactive ones
#' included) that has a published version of this district, then checks
#' that campaign's district boundary against the target campaign's:
#'
#'   boundary_matches = TRUE  when both campaigns use the same boundary set,
#'                            or the district's shape is unchanged between
#'                            the two sets (same shape_key in
#'                            boundary_set_districts)
#'   boundary_matches = FALSE otherwise -- the district can NOT be carried
#'                            forward and starts blank. It does not fall
#'                            back to an older campaign, which would bring
#'                            in outdated work.
#'
#' Returns a one-row data.frame (version_id, campaign_id, campaign_name,
#' start_date, source_set, target_set, boundary_matches), or NULL when no
#' earlier campaign has a published version of the district. The admin UI
#' calls this too, so what it shows is exactly what carry-forward does.
db_get_carry_forward_source <- function(pool, target_campaign_id, district_name) {
  rows <- tryCatch(
    .db_query(pool, "
      SELECT mv.version_id, mv.campaign_id, c.campaign_name, c.start_date,
             c.boundary_set AS source_set, t.boundary_set AS target_set,
             (c.boundary_set = t.boundary_set
              OR (sd.shape_key IS NOT NULL AND sd.shape_key = td.shape_key)) AS boundary_matches
      FROM mapping_versions mv
      JOIN campaigns c ON c.campaign_id = mv.campaign_id
      JOIN campaigns t ON t.campaign_id = ?t
      -- The district by its ID (dist_uid), so a district spelled
      -- differently in an earlier boundary set still carries forward.
      JOIN boundary_set_districts td
             ON td.set_label = t.boundary_set AND td.district_name = ?d
      LEFT JOIN boundary_set_districts sd
             ON sd.set_label = c.boundary_set AND sd.dist_uid = td.dist_uid
      WHERE mv.dist_uid = td.dist_uid
        AND mv.is_shared = TRUE AND mv.archived_at IS NULL
        AND mv.campaign_id <> ?t
        AND NOT (lower(trim(c.campaign_name)) = ANY (?x::text[]))
        AND c.start_date < t.start_date
      ORDER BY c.start_date DESC, c.campaign_id DESC
      LIMIT 1
    ", list(t = as.integer(target_campaign_id), d = district_name,
            x = paste0('{', paste0('"', tolower(trimws(CARRY_FORWARD_EXCLUDED_CAMPAIGNS)), '"',
                                   collapse = ','), '}'))),
    error = function(e) { cat('[db] get_carry_forward_source error:', e$message, '\n'); NULL }
  )
  if (is.null(rows) || nrow(rows) == 0) return(NULL)
  rows$boundary_matches <- isTRUE(rows$boundary_matches[1])
  rows[1, ]
}

#' Campaigns whose published health areas a new draft can start from, newest
#' first. Same rules as db_get_carry_forward_source(), but every campaign with
#' the same district boundary rather than only the latest. list() if none.
db_boundary_starts <- function(pool, campaign_id, district_name) {
  r <- tryCatch(.db_query(pool, "
      SELECT mv.version_id, c.campaign_name, to_char(c.start_date, 'FMMonth YYYY') AS month
      FROM mapping_versions mv
      JOIN campaigns c ON c.campaign_id = mv.campaign_id
      JOIN campaigns t ON t.campaign_id = ?t
      JOIN boundary_set_districts td ON td.set_label = t.boundary_set AND td.district_name = ?d
      LEFT JOIN boundary_set_districts sd ON sd.set_label = c.boundary_set AND sd.dist_uid = td.dist_uid
      WHERE mv.dist_uid = td.dist_uid AND mv.is_shared AND mv.archived_at IS NULL AND mv.has_health_areas
        AND mv.campaign_id <> ?t AND NOT (lower(trim(c.campaign_name)) = ANY (?x::text[]))
        AND (c.boundary_set = t.boundary_set OR (sd.shape_key IS NOT NULL AND sd.shape_key = td.shape_key))
      ORDER BY c.start_date DESC, c.campaign_id DESC",
      list(t = as.integer(campaign_id), d = district_name,
           x = paste0('{', paste0('"', tolower(trimws(CARRY_FORWARD_EXCLUDED_CAMPAIGNS)), '"', collapse = ','), '}'))),
    error = function(e) { cat('[db] boundary_starts error:', e$message, '\n'); NULL })
  if (is.null(r)) return(list())
  lapply(seq_len(nrow(r)), function(i) list(version_id = as.integer(r$version_id[i]),
    label = if (is.na(r$month[i])) r$campaign_name[i] else sprintf('%s (%s)', r$campaign_name[i], r$month[i])))
}

#' Bundled carry-forward for one district newly assigned to
#' target_campaign_id: takes the source from db_get_carry_forward_source()
#' (the district's published version in the most recent earlier campaign by
#' start_date, never the practice campaign), branches it into
#' target_campaign_id, and publishes the branch immediately (this IS an
#' explicit admin action -- it deliberately bypasses the normal submit-time
#' "make current" prompt, since bulk-assigning districts to a campaign is
#' inherently a bulk publish decision, not an individual user's
#' incremental submission). Then does the same for every health area that
#' had a current team-area version under that source health-area version --
#' each copied via a plain SQL INSERT...SELECT (mirroring db_branch_version's
#' own pattern) rather than a fetch-then-reinsert round-trip through R,
#' and each published too. Staleness never arises here -- the health-area
#' boundary is copied unchanged from its source, not generated fresh, so
#' nothing about it could have diverged from what any pinned team-area
#' version already assumes.
#'
#' Returns NULL if there is no earlier campaign with a published version of
#' this district, or if that campaign's boundary for the district differs
#' from the target campaign's -- nothing to carry forward; the caller should simply not
#' call this (district starts blank in the new campaign) rather than treat
#' NULL as an error.
db_carry_forward_district_to_campaign <- function(pool, target_campaign_id, district_name, admin_username) {
  source_ha <- db_get_carry_forward_source(pool, target_campaign_id, district_name)
  if (is.null(source_ha)) return(NULL)
  if (!isTRUE(source_ha$boundary_matches)) {
    cat(sprintf('[db] carry_forward: %s NOT carried forward -- boundary differs between "%s" (%s) and the target campaign (%s)\n',
                district_name, source_ha$campaign_name, source_ha$source_set, source_ha$target_set))
    return(NULL)
  }
  cat(sprintf('[db] carry_forward: %s <- version %d from campaign "%s" (start %s)\n',
              district_name, as.integer(source_ha$version_id), source_ha$campaign_name,
              format(source_ha$start_date)))

  new_ha_id <- db_branch_version(
    pool, source_version_id = source_ha$version_id, owner_username = admin_username,
    target_campaign_id = target_campaign_id, district_name = district_name
  )
  if (is.null(new_ha_id)) stop('failed to carry forward health-area version')
  db_publish_version(pool, new_ha_id, actor_role = 'admin')

  if (!db_campaign_has_team_areas(pool, target_campaign_id))
    return(list(health_area_version_id = new_ha_id, team_area_version_ids = integer(0)))

  conn <- pool::poolCheckout(pool)
  on.exit(pool::poolReturn(conn))

  source_team_ids <- tryCatch(
    DBI::dbGetQuery(conn, "
      SELECT team_version_id FROM team_area_versions
      WHERE based_on_health_area_version_id = $1 AND is_shared = TRUE AND archived_at IS NULL
    ", list(as.integer(source_ha$version_id)))$team_version_id,
    error = function(e) integer(0)
  )

  carried_team_ids <- integer(0)
  for (src_id in source_team_ids) {
    ha_name <- tryCatch(
      DBI::dbGetQuery(conn, "SELECT health_area_name FROM team_area_versions WHERE team_version_id = $1",
                      list(as.integer(src_id)))$health_area_name[1],
      error = function(e) NULL
    )
    if (is.null(ha_name)) next
    ver <- .next_team_version_number(conn, admin_username, target_campaign_id, district_name, ha_name)
    new_row <- tryCatch(
      DBI::dbGetQuery(conn, "
        INSERT INTO team_area_versions (
          owner_username, campaign_id, district_name, health_area_name,
          based_on_health_area_version_id, version_number, branched_from_id, submitted_by,
          saved_team_sf, team_names, current_team_assignments,
          smoothed_team_sf, smoothing_generated_at,
          team_field_pop_overrides, team_worldpop_pop,
          health_area_id, facility_id, team_ids, paint_grid_spec
        )
        SELECT
          $2, $3, $4, health_area_name,
          $5, $6, team_version_id, $2,
          -- Older maps say 'Team 1'; in the new campaign it is 'Team area 1'.
          regexp_replace(saved_team_sf::text, '\"Team ([0-9]+)\"', '\"Team area \\1\"', 'g')::jsonb,
          regexp_replace(team_names::text, '\"Team ([0-9]+)\"', '\"Team area \\1\"', 'g')::jsonb,
          regexp_replace(current_team_assignments::text, '\"Team ([0-9]+)\"', '\"Team area \\1\"', 'g')::jsonb,
          regexp_replace(smoothed_team_sf::text, '\"Team ([0-9]+)\"', '\"Team area \\1\"', 'g')::jsonb, smoothing_generated_at,
          -- Field-verified team populations and the stored WorldPop
          -- figures carry forward with the boundaries they belong to.
          regexp_replace(team_field_pop_overrides::text, '\"Team ([0-9]+)\"', '\"Team area \\1\"', 'g')::jsonb,
          regexp_replace(team_worldpop_pop::text, '\"Team ([0-9]+)\"', '\"Team area \\1\"', 'g')::jsonb,
          health_area_id, facility_id, regexp_replace(team_ids::text, '\"Team ([0-9]+)\"', '\"Team area \\1\"', 'g')::jsonb, paint_grid_spec
        FROM team_area_versions
        WHERE team_version_id = $1
        RETURNING team_version_id
      ", list(as.integer(src_id), admin_username, as.integer(target_campaign_id), district_name,
               as.integer(new_ha_id), ver)),
      error = function(e) { cat('[db] carry_forward team-area copy error:', e$message, '\n'); NULL }
    )
    if (!is.null(new_row) && nrow(new_row) > 0) {
      new_team_id <- as.integer(new_row$team_version_id[1])
      db_publish_team_area(pool, new_team_id)
      carried_team_ids <- c(carried_team_ids, new_team_id)
    }
  }

  list(health_area_version_id = new_ha_id, team_area_version_ids = carried_team_ids)
}
