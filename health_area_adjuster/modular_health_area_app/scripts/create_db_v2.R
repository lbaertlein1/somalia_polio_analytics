library(DBI)
library(RPostgres)
library(bcrypt)
library(dotenv)

# =============================================================================
# create_db_v2.R
#
# Fresh schema for the versioning/ownership rewrite. This is NOT a migration
# of create_db.R — it stands up a new database from scratch. Legacy data
# (final/actual health areas from the old district_submissions table) gets
# carried over later via a separate, one-time migration script once this
# schema is live and confirmed working.
#
# Key differences from the old schema:
#   - No more user_districts / district-based access scoping. Any
#     authenticated user can create a version for any district.
#   - No more is_practice. Practice/Actual mode is gone entirely.
#   - Primary unit of work is a "version" owned by a user, scoped to a
#     (district, campaign) pair. Versions are never overwritten by anyone
#     but their owner, and only while unpublished.
#   - Publishing sets is_shared = TRUE and unshares whatever was previously
#     shared for that same (district_name, campaign_id) — enforced by
#     db_publish_version() in mod_db_v2.R, not by a DB constraint, since a
#     partial-index UNIQUE would fight the "publish is a transaction" model.
#   - branched_from_id is used identically for "branch from a shared version"
#     and "carry forward from a prior campaign" — same mechanism.
#   - Facilities/boundary snapshots are locked at version creation (or first
#     facilities-stage submit) and never silently refreshed.
#   - microplanning and its planning_data column are gone.
#
#   - TEAM AREAS ARE NOW A SEPARATE, INDEPENDENTLY-VERSIONED TABLE
#     (team_area_versions), NOT columns on mapping_versions. This is a
#     deliberate rework, not an oversight — health areas are meaningless
#     without a whole-district submission, but team areas need to be
#     publishable one health area at a time, independent of every other
#     health area in the district and independent of the health-area
#     track's own version history. Each team_area_versions row is
#     PERMANENTLY pinned to the SPECIFIC mapping_versions row (health-area
#     version) it was drawn against via based_on_health_area_version_id —
#     there is no reconciliation onto a different boundary. A team-area
#     version can only ever be published as current while its pinned
#     health-area version IS the district's current one; if it isn't, the
#     health-area version has to be made current again (a normal publish,
#     nothing automatic) before that team-area work can resume.
#   - Once ANY health area in a district has a current (is_shared=TRUE)
#     team-area version, the WHOLE district's health-area track locks
#     UNCONDITIONALLY against publishing a different version — no admin
#     override. Regular users can still paint/submit/save health-area
#     drafts freely; only db_publish_version() is gated. To publish a
#     different health-area version, the current team-area version(s)
#     must first be unshared (an existing admin action in District
#     review) — a deliberate, explicit step, not an automatic swap. See
#     db_district_has_locked_team_areas() in mod_db_v2.R.
#   - campaign_districts is new: campaigns no longer implicitly apply to
#     every district. A district must be explicitly assigned to a
#     campaign (an ongoing admin action, not fixed at campaign creation)
#     before it appears anywhere in the app for that campaign.
# =============================================================================


# =============================================================================
# CONFIGURATION
#
# Reads from the app's .env (run from the app folder). Fill in the values,
# do not commit it.
#
#   DB_HOST            — Postgres host (same server as the current app)
#   DB_PORT             — defaults to 5432 if unset
#   DB_NAME              — name for the new database (must not already exist)
#   POSTGRES_PASSWORD     — superuser password, required
#   SHINY_APP_PASSWORD     — only read if role shiny_app doesn't exist yet
#   ADMIN_PASSWORD           — optional; skip to add an admin login later
# =============================================================================

dotenv::load_dot_env('.env')

DB_HOST            <- Sys.getenv('DB_HOST', '23.239.19.115')
DB_PORT             <- as.integer(Sys.getenv('DB_PORT', '5432'))
DB_NAME              <- Sys.getenv('DB_NAME', 'somalia_health_areas_v2')
POSTGRES_PASSWORD     <- Sys.getenv('POSTGRES_PASSWORD', '')
SHINY_APP_PASSWORD     <- Sys.getenv('SHINY_APP_PASSWORD', '')
ADMIN_PASSWORD           <- Sys.getenv('ADMIN_PASSWORD', '')

if (!nzchar(POSTGRES_PASSWORD)) {
  stop('POSTGRES_PASSWORD is not set. Add it to .env before running this script.')
}


# =============================================================================
# Step 1: Connect as postgres superuser, create the database + app role
# =============================================================================

con_admin <- dbConnect(
  RPostgres::Postgres(),
  host     = DB_HOST,
  port     = DB_PORT,
  dbname   = 'postgres',
  user     = 'postgres',
  password = POSTGRES_PASSWORD,
  sslmode  = 'require'
)

db_exists <- dbGetQuery(con_admin,
  "SELECT 1 FROM pg_database WHERE datname = $1", list(DB_NAME))
if (nrow(db_exists) == 0) {
  dbExecute(con_admin, sprintf("CREATE DATABASE %s", DB_NAME))
  cat("Database", DB_NAME, "created.\n")
} else {
  cat("Database", DB_NAME, "already exists — skipping.\n")
}

role_exists <- dbGetQuery(con_admin,
  "SELECT 1 FROM pg_roles WHERE rolname = 'shiny_app'")
if (nrow(role_exists) == 0) {
  if (!nzchar(SHINY_APP_PASSWORD)) {
    dbDisconnect(con_admin)
    stop('Role shiny_app does not exist. Set SHINY_APP_PASSWORD and rerun to create it.')
  }
  dbExecute(con_admin, sprintf("CREATE USER shiny_app WITH PASSWORD '%s'", SHINY_APP_PASSWORD))
  cat("Role shiny_app created.\n")
} else {
  cat("Role shiny_app already exists — skipping.\n")
}

dbExecute(con_admin, sprintf("GRANT CONNECT ON DATABASE %s TO shiny_app", DB_NAME))
dbDisconnect(con_admin)
cat("Step 1 complete.\n\n")


# =============================================================================
# Step 2: Connect to new database and set up schema
# =============================================================================

con <- dbConnect(
  RPostgres::Postgres(),
  host     = DB_HOST,
  port     = DB_PORT,
  dbname   = DB_NAME,
  user     = 'postgres',
  password = POSTGRES_PASSWORD,
  sslmode  = 'require'
)

dbExecute(con, "GRANT USAGE ON SCHEMA public TO shiny_app")
dbExecute(con, "GRANT SELECT, INSERT, UPDATE, DELETE ON ALL TABLES IN SCHEMA public TO shiny_app")
dbExecute(con, "GRANT USAGE, SELECT ON ALL SEQUENCES IN SCHEMA public TO shiny_app")
dbExecute(con, "ALTER DEFAULT PRIVILEGES IN SCHEMA public GRANT SELECT, INSERT, UPDATE, DELETE ON TABLES TO shiny_app")
dbExecute(con, "ALTER DEFAULT PRIVILEGES IN SCHEMA public GRANT USAGE, SELECT ON SEQUENCES TO shiny_app")
cat("Schema privileges granted.\n")


# =============================================================================
# Step 3: Create tables
# =============================================================================

statements <- list(

  # ── Users (simplified — no more district scoping) ──────────────────────────
  "CREATE TABLE IF NOT EXISTS users (
    username      TEXT PRIMARY KEY,
    password      TEXT        NOT NULL,
    display_name  TEXT        NOT NULL,
    role          TEXT        NOT NULL DEFAULT 'user'
                              CHECK (role IN ('admin', 'user')),
    created_at    TIMESTAMPTZ NOT NULL DEFAULT NOW(),
    updated_at    TIMESTAMPTZ NOT NULL DEFAULT NOW()
  )",

  # ── Campaigns — admin-created and shared across all users ──────────────────
  "CREATE TABLE IF NOT EXISTS campaigns (
    campaign_id   SERIAL PRIMARY KEY,
    campaign_name TEXT        NOT NULL,
    description   TEXT,
    created_by    TEXT        NOT NULL REFERENCES users(username),
    created_at    TIMESTAMPTZ NOT NULL DEFAULT NOW(),
    is_active     BOOLEAN     NOT NULL DEFAULT TRUE
  )",

  # District boundary sets -- one row per set, label matches the folder
  # data/boundary_sets/<label>/ (districts_shp.Rds) and data/friction/<label>/.
  # Exactly one is current; new campaigns take the current set at creation
  # (db_create_campaign()). Must exist before campaigns.boundary_set below.
  "CREATE TABLE IF NOT EXISTS boundary_sets (
    set_label   TEXT PRIMARY KEY,
    description TEXT,
    loaded_at   TIMESTAMPTZ NOT NULL DEFAULT NOW(),
    is_current  BOOLEAN     NOT NULL DEFAULT FALSE
  )",
  "CREATE UNIQUE INDEX IF NOT EXISTS idx_bs_one_current ON boundary_sets(is_current) WHERE is_current",
  "ALTER TABLE campaigns ADD COLUMN IF NOT EXISTS boundary_set TEXT REFERENCES boundary_sets(set_label)",
  # Per-set district list. shape_key is shared across sets only where the
  # district's boundary is unchanged -- carry-forward requires matching keys
  # (db_get_carry_forward_source()). Filled by load_boundary_set_districts.R.
  "CREATE TABLE IF NOT EXISTS boundary_set_districts (
    set_label     TEXT NOT NULL REFERENCES boundary_sets(set_label),
    district_name TEXT NOT NULL,
    dist_uid      TEXT NOT NULL,
    shape_key     TEXT NOT NULL,
    PRIMARY KEY (set_label, district_name)
  )",

  # Campaign start date -- decides which earlier campaign a district is
  # carried forward from (db_get_carry_forward_source() in mod_db_v2.R).
  # Separate ALTER so existing databases pick it up too. Existing campaigns
  # get their real dates from migrate_campaign_start_dates.R; new ones are
  # required to have one by db_create_campaign(). Nullable only so a
  # practice campaign can be left without one.
  "ALTER TABLE campaigns ADD COLUMN IF NOT EXISTS start_date DATE",
  # Whether the campaign maps team areas. Existing campaigns stay on; new
  # ones are off unless ticked in the New campaign dialog (db_create_campaign()).
  "ALTER TABLE campaigns ADD COLUMN IF NOT EXISTS team_areas_enabled BOOLEAN NOT NULL DEFAULT TRUE",

  # ── Mapping versions — the core rework ──────────────────────────────────────
  "CREATE TABLE IF NOT EXISTS mapping_versions (
    version_id          SERIAL PRIMARY KEY,

    -- identity / ownership
    owner_username       TEXT    NOT NULL REFERENCES users(username),
    campaign_id           INTEGER NOT NULL REFERENCES campaigns(campaign_id),
    district_name         TEXT    NOT NULL,

    -- lineage
    version_number        INTEGER NOT NULL,   -- human-readable, per (owner, campaign, district)
    branched_from_id       INTEGER REFERENCES mapping_versions(version_id),
      -- set when created via 'branch from a shared version' or
      -- 'carry forward from a prior campaign' (same mechanism — the row
      -- pointed to may belong to a different campaign_id)

    -- publish state
    is_shared             BOOLEAN     NOT NULL DEFAULT FALSE,
    shared_at              TIMESTAMPTZ,
      -- editing a shared version always forks a new row rather than
      -- mutating this one in place — enforced in mod_db_v2.R, not here

    -- lifecycle
    created_at             TIMESTAMPTZ NOT NULL DEFAULT NOW(),
    last_updated_at         TIMESTAMPTZ NOT NULL DEFAULT NOW(),
    archived_at             TIMESTAMPTZ,   -- soft-delete only; owners' own
                                          -- versions are never hard-deleted

    -- snapshot fields, locked at version creation (or first facilities submit)
    facilities_locked_at   TIMESTAMPTZ,
    odk_sf                 JSONB,       -- locked MHFL registry snapshot
    app_sf                  JSONB,       -- locked user-added facility sites
    boundary_locked_at      TIMESTAMPTZ,
    district_boundary_sf    JSONB,       -- locked district/subdivision geometry

    -- working (gridded) geometry — health areas ONLY. Team areas live in
    -- team_area_versions now (see below), not here.
    saved_dfa_sf             JSONB,       -- health area polygons (raw grid)
    dfa_names                 JSONB,
    current_assignments       JSONB,
    -- COMPUTED WorldPop population per health area, keyed by name --
    -- list(health_area_name = numeric). Computed once at submit time
    -- from the just-submitted boundary + the WorldPop raster, stored
    -- here so exports/the intro popup/etc. read this instead of
    -- re-running raster extraction every single time the number is
    -- needed. NULL for any version submitted before this column
    -- existed -- consumers fall back to live extraction in that case.
    dfa_worldpop_pop           JSONB,
    team_targets                JSONB,       -- per-health-area field target
      -- population / requested team count from the post-submit modal
      -- (mod_health_area_tab.R's .show_team_targets_modal()). Purely
      -- informational + the requested-teams override Team Areas reads —
      -- never used to compute anything about health-area boundaries
      -- themselves.

    -- presentation (smoothed/snapped) geometry, generated at submit
    smoothed_dfa_sf                JSONB,
    smoothing_generated_at          TIMESTAMPTZ,

    -- point layers
    landmarks                        JSONB,
    idp_settlements                   JSONB,

    -- progress flags (mirrors old has_* columns) — has_team_areas is gone;
    -- team-area progress is now read from team_area_versions directly
    -- (e.g. count of distinct health_area_name with is_shared=TRUE for
    -- this district+campaign) rather than a flag mirrored onto this row.
    has_landmarks       BOOLEAN NOT NULL DEFAULT FALSE,
    has_facilities       BOOLEAN NOT NULL DEFAULT FALSE,
    has_idp                BOOLEAN NOT NULL DEFAULT FALSE,
    has_health_areas        BOOLEAN NOT NULL DEFAULT FALSE,

    submitted_by                TEXT,   -- display convenience, mirrors owner_username

    UNIQUE (owner_username, campaign_id, district_name, version_number)
  )",

  "CREATE INDEX IF NOT EXISTS idx_mv_owner    ON mapping_versions(owner_username)",
  "CREATE INDEX IF NOT EXISTS idx_mv_district ON mapping_versions(district_name)",

  # Campaign scope stage -- same lifecycle as landmarks/facilities/
  # boundary snapshots above (locked once the Facilities stage begins),
  # not an independently-versioned track the way team areas are, so
  # this lives here as columns rather than a separate table. ADD COLUMN
  # IF NOT EXISTS as its own statement, not baked into the CREATE TABLE
  # above, since that's a no-op against a database where this table
  # already exists -- same reasoning as mapping_scope's own migration
  # below.
  "ALTER TABLE mapping_versions
    ADD COLUMN IF NOT EXISTS scope_saved_dfa_sf         JSONB,
    ADD COLUMN IF NOT EXISTS scope_dfa_names            JSONB,
    ADD COLUMN IF NOT EXISTS scope_current_assignments  JSONB,
    ADD COLUMN IF NOT EXISTS scope_locked_at            TIMESTAMPTZ,
    ADD COLUMN IF NOT EXISTS has_scope                  BOOLEAN NOT NULL DEFAULT FALSE",

  # In-Scope Field U5 (scope_target_pop: the optional field under-5
  # figure for the whole In Scope area, entered at Campaign Scope or later
  # from Health Area Mapping) and the WorldPop U5 sum over that same area
  # (scope_worldpop_pop). Their ratio scales every WorldPop figure
  # downstream into Scaled WorldPop U5 (scope_pop_scale(), printable_
  # export.R) -- WorldPop then only decides how the In-Scope Field U5 is
  # split between health areas and teams. NULL target = no field figure,
  # everything stays plain WorldPop U5.
  "ALTER TABLE mapping_versions
    ADD COLUMN IF NOT EXISTS scope_target_pop    NUMERIC,
    ADD COLUMN IF NOT EXISTS scope_worldpop_pop  NUMERIC",

  # Stable identity per health area, keyed by its current name:
  # {"<dfa_name>": {"health_area_id": "HA-...", "facility_id": "<id>"}}.
  # facility_id is the coordination site selected on the Facilities tab
  # that the area was drawn from; health_area_id never changes once
  # assigned. Kept through branches, renames (key renamed) and
  # carry-forward -- see .resolve_health_area_ids() in mod_db_v2.R.
  "ALTER TABLE mapping_versions
    ADD COLUMN IF NOT EXISTS health_area_ids JSONB",

  # Paint grid a version's current_assignments belong to -- see
  # helpers/variable_grid.R ("finer grid in towns"). NULL = the standard
  # square grid (every version saved before this column existed).
  "ALTER TABLE mapping_versions
    ADD COLUMN IF NOT EXISTS paint_grid_spec JSONB",

  "CREATE INDEX IF NOT EXISTS idx_mv_shared
     ON mapping_versions(district_name, campaign_id)
     WHERE is_shared = TRUE AND archived_at IS NULL",

  # ── Team area versions — independently versioned/publishable per health
  # area, never bundled with the health-area track. PERMANENTLY pinned to
  # the specific health-area version it was drawn against
  # (based_on_health_area_version_id) -- this is the fact
  # db_check_team_area_staleness() checks: "is what I'm pinned to still
  # the district's current health-area version?" There is no
  # reconciliation onto a different boundary -- a version whose pinned
  # health-area version isn't current simply can't be published as
  # current until that health-area version is made current again.
  "CREATE TABLE IF NOT EXISTS team_area_versions (
    team_version_id      SERIAL PRIMARY KEY,

    -- identity / ownership / scope
    owner_username         TEXT    NOT NULL REFERENCES users(username),
    campaign_id              INTEGER NOT NULL REFERENCES campaigns(campaign_id),
    district_name             TEXT    NOT NULL,
    health_area_name           TEXT    NOT NULL,
      -- matches a name in the pinned health-area version's dfa_names

    -- the health-area boundary this team layout was drawn against. Team
    -- areas can ONLY ever be drawn against a district's CURRENT
    -- health-area version at the time work begins -- there is no
    -- branch/carry-forward choice at this level, unlike mapping_versions.
    based_on_health_area_version_id INTEGER NOT NULL
      REFERENCES mapping_versions(version_id),

    -- lineage
    version_number             INTEGER NOT NULL,  -- per (owner, campaign, district, health_area_name)
    branched_from_id             INTEGER REFERENCES team_area_versions(team_version_id),

    -- publish state — at most one is_shared=TRUE row per (district_name,
    -- campaign_id, health_area_name), enforced by db_publish_team_area()
    -- in mod_db_v2.R (same transaction pattern as db_publish_version()),
    -- not by a DB constraint.
    is_shared                       BOOLEAN     NOT NULL DEFAULT FALSE,
    shared_at                         TIMESTAMPTZ,

    -- lifecycle
    created_at                          TIMESTAMPTZ NOT NULL DEFAULT NOW(),
    last_updated_at                       TIMESTAMPTZ NOT NULL DEFAULT NOW(),
    archived_at                             TIMESTAMPTZ,

    -- working (gridded) geometry
    saved_team_sf                             JSONB,
    team_names                                  JSONB,
    current_team_assignments                      JSONB,
    -- per-team field-verified population, keyed by team name --
    -- list(team_name = numeric). Read by .build_team_summary_table()
    -- (printable_export.R) in place of the calculated proportional-
    -- share estimate for any team that has one.
    team_field_pop_overrides                        JSONB,
    -- COMPUTED WorldPop population per team, keyed by team name --
    -- same reasoning as mapping_versions.dfa_worldpop_pop above:
    -- computed once at submit time, stored here so it's never
    -- re-extracted from the raster on every read. NULL for any
    -- version submitted before this column existed.
    team_worldpop_pop                                  JSONB,

    -- presentation (smoothed/snapped) geometry
    smoothed_team_sf                                JSONB,
    smoothing_generated_at                            TIMESTAMPTZ,

    submitted_by                                        TEXT,

    UNIQUE (owner_username, campaign_id, district_name, health_area_name, version_number)
  )",

  "CREATE INDEX IF NOT EXISTS idx_tav_owner ON team_area_versions(owner_username)",
  "CREATE INDEX IF NOT EXISTS idx_tav_district_ha
     ON team_area_versions(district_name, campaign_id, health_area_name)",
  "CREATE INDEX IF NOT EXISTS idx_tav_shared
     ON team_area_versions(district_name, campaign_id, health_area_name)
     WHERE is_shared = TRUE AND archived_at IS NULL",
  # Drives db_check_team_area_staleness() / the auto-unpublish-on-override
  # sweep: "which team-area versions are pinned to health-area version X".
  "CREATE INDEX IF NOT EXISTS idx_tav_based_on
     ON team_area_versions(based_on_health_area_version_id)",

  # The health area (and its coordination site) a team layout belongs to,
  # by ID -- copied from the pinned version's health_area_ids, so they
  # survive a rename of the health area.
  "ALTER TABLE team_area_versions
    ADD COLUMN IF NOT EXISTS health_area_id TEXT,
    ADD COLUMN IF NOT EXISTS facility_id    TEXT,
    -- {\"<team name>\": \"TA-...\"}: a stable ID per team, kept through
    -- renames, branches and carry-forward (.resolve_team_ids()).
    ADD COLUMN IF NOT EXISTS team_ids       JSONB",

  # Paint grid a team layout's current_team_assignments belong to (same as
  # mapping_versions.paint_grid_spec; NULL = standard square grid).
  "ALTER TABLE team_area_versions
    ADD COLUMN IF NOT EXISTS paint_grid_spec JSONB",

  # ── Campaign-district assignment — campaigns no longer implicitly apply
  # to every district. An ongoing, revisitable admin action (not fixed at
  # campaign creation) — see mod_admin_tab_v2.R's "Manage districts" per
  # campaign. Newly-assigned districts are offered bundled carry-forward
  # (health + team areas together, from the most recent prior campaign
  # that district was published in) at assignment time.
  "CREATE TABLE IF NOT EXISTS campaign_districts (
    campaign_id    INTEGER NOT NULL REFERENCES campaigns(campaign_id),
    district_name  TEXT    NOT NULL,
    added_at       TIMESTAMPTZ NOT NULL DEFAULT NOW(),
    added_by       TEXT REFERENCES users(username),
    PRIMARY KEY (campaign_id, district_name)
  )",

  # mapping_scope: 'full' (the whole district is in scope for landmarks,
  # facilities, health areas, and team areas -- the only behavior that
  # ever existed before this) or 'partial' (this district gets a new
  # Campaign Scope stage, between Landmarks and Facilities, where the
  # actual in-scope/out-of-scope boundary is painted -- not computed
  # automatically. "partial" replaces the old "urban_only" value, which
  # both named a specific source (urban areas) and auto-computed a
  # buffered boundary from it; that computation is now just the PREFILL
  # for the Scope stage's painting canvas, not the live definition of
  # the planning area -- see mod_campaign_scope_tab.R). ADD COLUMN IF
  # NOT EXISTS as a separate statement, not baked into the CREATE TABLE
  # above, since CREATE TABLE IF NOT EXISTS is a no-op on a database
  # where this table already exists from before this column existed --
  # this is the actual migration for those.
  "ALTER TABLE campaign_districts
    ADD COLUMN IF NOT EXISTS mapping_scope TEXT NOT NULL DEFAULT 'full'",

  "CREATE INDEX IF NOT EXISTS idx_cd_district ON campaign_districts(district_name)",

  # ── Admin-configurable generation settings ──────────────────────────────────
  # campaign_id is nullable (NULL = global default), so it can't be part of a
  # PRIMARY KEY (PK columns are implicitly NOT NULL). Uniqueness is enforced
  # with two partial indexes instead — one for global rows, one per-campaign.
  # Team tracks of earlier campaigns, for "Where teams went" drawing. Filled by
  # scripts/store_campaign_tracks.R, which also creates it on an existing database.
  "CREATE TABLE IF NOT EXISTS campaign_tracks (
    campaign_id integer NOT NULL, district_name text NOT NULL, health_area_name text NOT NULL,
    team_no integer, track_day date NOT NULL, lon double precision NOT NULL, lat double precision NOT NULL)",
  "CREATE INDEX IF NOT EXISTS campaign_tracks_place ON campaign_tracks (district_name, health_area_name)",
  # Unsubmitted work on a map (helpers/boundary_editor.R)
  "CREATE TABLE IF NOT EXISTS map_autosaves (
    kind text NOT NULL, version_id integer NOT NULL, username text NOT NULL,
    saved_at timestamptz NOT NULL DEFAULT NOW(), state text NOT NULL,
    PRIMARY KEY (kind, version_id, username))",
  "CREATE TABLE IF NOT EXISTS generation_settings (
    id             SERIAL PRIMARY KEY,
    setting_key    TEXT        NOT NULL,
    campaign_id    INTEGER REFERENCES campaigns(campaign_id),
      -- NULL = global default; non-null = per-campaign override
    setting_value  NUMERIC     NOT NULL,
    description    TEXT,
    updated_by     TEXT REFERENCES users(username),
    updated_at     TIMESTAMPTZ NOT NULL DEFAULT NOW()
  )",

  "CREATE UNIQUE INDEX IF NOT EXISTS idx_gs_global_unique
     ON generation_settings(setting_key) WHERE campaign_id IS NULL",
  "CREATE UNIQUE INDEX IF NOT EXISTS idx_gs_campaign_unique
     ON generation_settings(setting_key, campaign_id) WHERE campaign_id IS NOT NULL",

  # ── Admin-configurable external data source URLs ────────────────────────────
  # Health-facility (ODK/Kobo) endpoints stay hardcoded in facility_helpers.R /
  # .env — deliberately NOT included here. campaign_id NULL = global default;
  # non-null = per-campaign override, same (setting_key, campaign_id) pattern
  # generation_settings already uses -- only campaign_extent_url actually
  # needs a per-campaign override (different campaigns may use different
  # extent layers); subdivisions_url/idp_settlements_url/settlement_extents_
  # url just never get one set, which is fine, the lookup falls back to the
  # global row either way.
  "CREATE TABLE IF NOT EXISTS data_source_settings (
    id             SERIAL PRIMARY KEY,
    setting_key    TEXT        NOT NULL
                    CHECK (setting_key IN ('subdivisions_url', 'idp_settlements_url',
                                           'campaign_extent_url', 'settlement_extents_url')),
    campaign_id    INTEGER REFERENCES campaigns(campaign_id),
    setting_value   TEXT        NOT NULL,
    updated_by       TEXT REFERENCES users(username),
    updated_at        TIMESTAMPTZ NOT NULL DEFAULT NOW()
  )",

  "CREATE UNIQUE INDEX IF NOT EXISTS idx_dss_global_unique
     ON data_source_settings(setting_key) WHERE campaign_id IS NULL",
  "CREATE UNIQUE INDEX IF NOT EXISTS idx_dss_campaign_unique
     ON data_source_settings(setting_key, campaign_id) WHERE campaign_id IS NOT NULL",

  # ── District ID (dist_uid, e.g. 'BRA-WAB') next to district_name on every
  # table that names a district. Set by trigger from the campaign's
  # boundary set, so it can't be skipped or drift from the name; a
  # district name that isn't in that boundary set is rejected.
  "ALTER TABLE campaign_districts ADD COLUMN IF NOT EXISTS dist_uid TEXT",
  "ALTER TABLE mapping_versions   ADD COLUMN IF NOT EXISTS dist_uid TEXT",
  "ALTER TABLE team_area_versions ADD COLUMN IF NOT EXISTS dist_uid TEXT",
  "CREATE OR REPLACE FUNCTION set_dist_uid() RETURNS trigger LANGUAGE plpgsql AS $$
   DECLARE bset TEXT; uid TEXT;
   BEGIN
     SELECT boundary_set INTO bset FROM campaigns WHERE campaign_id = NEW.campaign_id;
     IF bset IS NULL THEN RAISE EXCEPTION 'Campaign % has no boundary set', NEW.campaign_id; END IF;
     SELECT dist_uid INTO uid FROM boundary_set_districts WHERE set_label = bset AND district_name = NEW.district_name;
     IF uid IS NULL THEN
       RAISE EXCEPTION 'District \"%\" is not in boundary set % (campaign %)', NEW.district_name, bset, NEW.campaign_id;
     END IF;
     NEW.dist_uid := uid;
     RETURN NEW;
   END $$",
  "DROP TRIGGER IF EXISTS trg_cd_dist_uid ON campaign_districts",
  "CREATE TRIGGER trg_cd_dist_uid BEFORE INSERT OR UPDATE OF district_name, campaign_id ON campaign_districts FOR EACH ROW EXECUTE FUNCTION set_dist_uid()",
  "DROP TRIGGER IF EXISTS trg_mv_dist_uid ON mapping_versions",
  "CREATE TRIGGER trg_mv_dist_uid BEFORE INSERT OR UPDATE OF district_name, campaign_id ON mapping_versions FOR EACH ROW EXECUTE FUNCTION set_dist_uid()",
  "DROP TRIGGER IF EXISTS trg_tav_dist_uid ON team_area_versions",
  "CREATE TRIGGER trg_tav_dist_uid BEFORE INSERT OR UPDATE OF district_name, campaign_id ON team_area_versions FOR EACH ROW EXECUTE FUNCTION set_dist_uid()",
  # Backfill (fires the triggers above).
  "UPDATE campaign_districts SET district_name = district_name WHERE dist_uid IS NULL",
  "UPDATE mapping_versions   SET district_name = district_name WHERE dist_uid IS NULL",
  "UPDATE team_area_versions SET district_name = district_name WHERE dist_uid IS NULL",
  "CREATE INDEX IF NOT EXISTS idx_mv_dist_uid  ON mapping_versions(dist_uid, campaign_id)",
  "CREATE INDEX IF NOT EXISTS idx_tav_dist_uid ON team_area_versions(dist_uid, campaign_id)",
  # Every campaign has a boundary set; every district row has its ID.
  "ALTER TABLE campaigns          ALTER COLUMN boundary_set SET NOT NULL",
  "ALTER TABLE campaign_districts ALTER COLUMN dist_uid     SET NOT NULL",
  "ALTER TABLE mapping_versions   ALTER COLUMN dist_uid     SET NOT NULL",
  "ALTER TABLE team_area_versions ALTER COLUMN dist_uid     SET NOT NULL",
  # A team layout always belongs to a health area and its coordination
  # site by ID (db_create_team_area_draft() sets both on insert).
  "ALTER TABLE team_area_versions ALTER COLUMN health_area_id SET NOT NULL",
  "ALTER TABLE team_area_versions ALTER COLUMN facility_id    SET NOT NULL",
  "CREATE INDEX IF NOT EXISTS idx_tav_ha_id ON team_area_versions(health_area_id, campaign_id)"
)

cat("Creating tables...\n")
for (stmt in statements) {
  label <- substr(trimws(gsub('\n', ' ', stmt)), 1, 70)
  tryCatch({
    dbExecute(con, stmt)
    cat(" OK :", label, "\n")
  }, error = function(e) {
    cat("ERR :", label, "\n    ->", e$message, "\n")
  })
}

# Grant permissions to shiny_app on newly created tables
dbExecute(con, "GRANT SELECT, INSERT, UPDATE, DELETE ON ALL TABLES IN SCHEMA public TO shiny_app")
dbExecute(con, "GRANT USAGE, SELECT ON ALL SEQUENCES IN SCHEMA public TO shiny_app")


# =============================================================================
# Step 4: Default generation settings, and an admin user if ADMIN_PASSWORD
# was set
# =============================================================================

if (nzchar(ADMIN_PASSWORD)) {
  tryCatch({
    hashed_admin <- bcrypt::hashpw(ADMIN_PASSWORD)
    DBI::dbExecute(con,
                   "INSERT INTO users (username, password, display_name, role)
       VALUES ($1, $2, 'Admin', 'admin')
       ON CONFLICT (username) DO NOTHING",
                   list('admin', hashed_admin)
    )
    cat("\nAdmin user seeded.\n")
  }, error = function(e) cat("Admin user error:", e$message, "\n"))
} else {
  cat("\nADMIN_PASSWORD not set — no admin user created. Add one later with:\n")
  cat("  DBI::dbExecute(con, \"INSERT INTO users (username, password, display_name, role)\n")
  cat("    VALUES ('admin', $1, 'Admin', 'admin')\", list(bcrypt::hashpw('<password>')))\n")
}

# Global default generation settings — values mirror the constants that were
# previously hardcoded in global.R / mod_initial_health_area_generation.R
# defaults. campaign_id left NULL = applies to every campaign unless a
# campaign-specific row overrides it.
default_settings <- list(
  list(key = 'target_pop_per_health_area', val = 2000,  desc = 'Target under-5 population per health area'),
  list(key = 'target_pop_per_team',        val = 400,   desc = 'Target under-5 population per team area'),
  # Urban/rural stratified variants were tried here and reverted -- see
  # mod_facility_tab.R's outreach_counts_card and mod_team_area_tab.R's
  # confirmation modal for the reasoning (no principled fallback for a
  # district with no urban-areas data, and the blended/stratified
  # settings drifting silently out of sync once only one was edited).
  # Removed from seeding entirely so re-running this script against an
  # existing database doesn't resurrect rows that were deliberately
  # deleted (see remove_stratified_settings.R).
  list(key = 'n_start_dfas',               val = 5,     desc = 'Default number of starter health areas shown before facility-based seeding'),
  list(key = 'pop_sat_pct',                val = 1.0,   desc = 'Population saturation threshold (fraction of target before penalty kicks in)'),
  list(key = 'pop_sat_weight',             val = 0.5,   desc = 'Weight applied to population saturation penalty'),
  list(key = 'pop_sat_max',                val = 0.3,   desc = 'Cap on population saturation penalty'),
  list(key = 'subdivision_boundary_penalty', val = 0.99, desc = 'Soft friction penalty for crossing a subdivision boundary during generation')
)

for (s in default_settings) {
  tryCatch(
    DBI::dbExecute(con, "
      INSERT INTO generation_settings (setting_key, campaign_id, setting_value, description)
      VALUES ($1, NULL, $2, $3)
      ON CONFLICT (setting_key) WHERE campaign_id IS NULL DO NOTHING
    ", list(s$key, s$val, s$desc)),
    error = function(e) cat("ERR seeding setting", s$key, ":", e$message, "\n")
  )
}
cat("Default generation settings seeded.\n")


# =============================================================================
# Step 5: Verify
# =============================================================================

cat("\nTables:\n")
print(dbGetQuery(con, "
  SELECT table_name FROM information_schema.tables
  WHERE table_schema = 'public' ORDER BY table_name
"))

cat("\nUsers:\n")
users_check <- dbGetQuery(con, "SELECT username, display_name, role FROM users")
if (nrow(users_check) == 0) cat("(none)\n") else print(users_check)

cat("\nGeneration settings:\n")
print(dbGetQuery(con, "SELECT setting_key, campaign_id, setting_value FROM generation_settings ORDER BY setting_key"))

dbDisconnect(con)
cat("\nDone. Database ready.\n")
