app_server <- function(input, output, session) {

  # ===========================================================================
  # Auth
  # ===========================================================================
  auth <- authServer('auth')

  # Everything except the login form starts only after a successful sign-in.
  # The login screen is just an overlay over the UI: server logic set up
  # before login would still answer inputs sent straight over the
  # websocket (e.g. Shiny.setInputValue from the browser console) by
  # someone who never signed in -- opening districts, exporting, saving.
  observeEvent(auth$logged_in, {
    req(isTRUE(auth$logged_in))
    shinyjs::hide('login_screen')
    shinyjs::show('main_app')

    if (auth$role == 'admin') {
      insertTab(
        session = session, inputId = 'main_tabs',
        tabPanel(title = 'Admin', value = 'tab_admin', adminTabUI('admin')),
        position = 'after'
      )
      session$sendCustomMessage('insert_nav_tab', list(value = 'tab_admin', label = 'Admin'))
      adminTabServer('admin', districts_shp = districts_shp, username_r = reactive(auth$username))
    }
    main_app_server(input, output, session, auth)
  }, ignoreInit = TRUE, once = TRUE)
}

# The signed-in app: every tab module and the state shared between them.
# Called once per session, from app_server() above, after login.
main_app_server <- function(input, output, session, auth) {

  actor_role_r <- reactive(auth$role %||% 'user')

  # ===========================================================================
  # Intro tab — the ONLY entry point. Owns the campaign selector and the
  # district-status table; its two drill-down pickers are the sole way a
  # health-area or team-area version ever gets chosen. No more single
  # "selected district" reactive owned by this module, no more auto-resume,
  # no more region-then-district cascading selector -- see
  # mod_intro_tab_v2.R's own header comment for the full reasoning.
  # ===========================================================================
  intro <- introTabServer('intro', districts_shp = districts_shp, username_r = reactive(auth$username),
                          active_tab = reactive(input$main_tabs))

  # ===========================================================================
  # Active district/campaign context — derived from whichever drill-down
  # request most recently fired, not owned by the intro tab itself (it has
  # no single "current district" concept anymore; the table can show many).
  # ===========================================================================
  active_district         <- reactiveVal(NULL)
  active_campaign_id      <- reactiveVal(NULL)
  active_team_health_area <- reactiveVal(NULL)

  # Subdivisions + full district geometry, previously computed once inside
  # introTabServer for its single selected district. Rebuilt here, keyed off
  # active_district(), since the intro tab no longer owns that concept.
  full_district_sf <- reactive({
    req(!is.null(active_district()))
    districts_shp_for_campaign(active_campaign_id()) |>
      dplyr::filter(district_name == active_district()) |>
      dplyr::summarise(
        district_name = dplyr::first(district_name),
        geometry      = sf::st_union(geometry),
        .groups       = 'drop'
      ) |>
      sf::st_as_sf() |> safe_make_valid() |> sf::st_transform(4326)
  })

  # The four context fetches below are network round trips (ArcGIS, WHO,
  # site registry). They start once the update that opened the district
  # has reached the browser, so the maps zoom to it straight away instead
  # of waiting for every fetch; the overlays follow when they arrive.
  # The old overlays are cleared at once.
  district_fetch <- reactiveVal(0L)
  observeEvent(active_district(), {
    subdivisions_rv(NULL); campaign_extent_rv(NULL); settlement_extents_rv(NULL); idp_context_rv(NULL)
    session$onFlushed(function() district_fetch(isolate(district_fetch()) + 1L), once = TRUE)
  }, ignoreInit = TRUE)

  subdivisions_rv <- reactiveVal(NULL)
  observeEvent(district_fetch(), {
    req(!is.null(active_district()))
    dsf <- tryCatch(full_district_sf(), error = function(e) NULL)
    req(!is.null(dsf))
    # Resolves the admin-configurable subdivisions_url (falling back to
    # the hardcoded ARCGIS_SUBDIVISIONS_URL when no override is saved)
    # the same way fetch_campaign_extent_for_district() already resolves
    # its own URL -- this was the actual gap: fetch_subdivisions_for_district()
    # itself takes a url parameter now, but this, its only real caller,
    # was never passing one, so the admin field genuinely did nothing.
    subdiv_url <- tryCatch(db_get_data_source_url(pool, 'subdivisions_url'), error = function(e) NULL)
    if (is.null(subdiv_url) || !nzchar(subdiv_url)) subdiv_url <- ARCGIS_SUBDIVISIONS_URL
    subdivisions_rv(tryCatch(fetch_subdivisions_for_district(dsf, url = subdiv_url), error = function(e) NULL))
  }, ignoreInit = TRUE)

  # Separate from subdivisions_rv above -- that one feeds the intro
  # tab's subdivision-picker UI specifically. This is the OUTER EXTENT
  # for the Campaign Scope stage (mod_campaign_scope_tab.R) when a
  # district is set to 'partial' -- fetched from its own admin-
  # configurable URL (campaign_extent_url, which can be set globally or
  # overridden per campaign from that campaign's Manage Districts
  # dialog) -- decoupled so replacing one URL in the admin page can
  # never silently change what the other feature uses. Feeds
  # planning_area_sf's Campaign Scope canvas as the outer extent scope
  # painting can never spread past (see mod_campaign_scope_tab.R) --
  # not just a prefill hint the way it briefly was. No computed fallback
  # when no extent data exists (the WorldPop density approximation this
  # briefly had was removed) -- the canvas is just the whole blank
  # district instead in that case.
  #
  # Triggers on active_campaign_id() too, not just the district --
  # campaign_extent_url can differ per campaign (db_get_data_source_url's
  # own per-campaign override, set from a campaign's own Manage Districts
  # dialog), so the same district can genuinely need a different fetch
  # under a different campaign.
  campaign_extent_rv <- reactiveVal(NULL)
  observeEvent(list(district_fetch(), active_campaign_id()), {
    campaign_extent_rv(NULL)
    req(!is.null(active_district()))
    dsf <- tryCatch(full_district_sf(), error = function(e) NULL)
    req(!is.null(dsf))
    fetched <- tryCatch(fetch_campaign_extent_for_district(dsf, active_campaign_id()), error = function(e) NULL)
    # Tagged with the district it was actually fetched for -- this fetch
    # is a real network round trip, so by the time it resolves the user
    # may already have switched to a DIFFERENT district (e.g. two
    # adjacent ones like "Galkayu North"/"Galkayu South", switched
    # between quickly). Without this tag, a consumer reading
    # campaign_extent_r() has no way to tell "this is a stale extent
    # from the district I was just on" apart from "no extent yet" --
    # both look like an ordinary non-null sf object. Confirmed as the
    # actual cause of a real reported bug (Campaign Scope silently using
    # the wrong district's extent), not hypothetical.
    if (!is.null(fetched)) attr(fetched, "fetched_for_district") <- active_district()
    campaign_extent_rv(fetched)
  }, ignoreInit = TRUE)

  # WHO Settlement Extents (Capitals) -- context-only reference overlay,
  # shown on every map the same way subdivisions are, never involved in
  # scope, propagation, or any population figure. Global URL only (no
  # per-campaign override need), so this only needs to refetch when the
  # district itself changes.
  settlement_extents_rv <- reactiveVal(NULL)
  observeEvent(district_fetch(), {
    req(!is.null(active_district()))
    dsf <- tryCatch(full_district_sf(), error = function(e) NULL)
    req(!is.null(dsf))
    settlement_extents_rv(tryCatch(fetch_settlement_extents_for_district(dsf), error = function(e) NULL))
  }, ignoreInit = TRUE)

  # IDP settlement points -- context-only, shown on every map the same
  # way (points + legend entry, see paint-app.js's drawIdpPoints and
  # mod_facility_map.R's own IDP layer). Deliberately SEPARATE from
  # mod_facility_tab.R's own rv$idp_sf: that one is tied to the
  # Facilities stage's submit/restore lifecycle (submit_stage_fn('idp',
  # ...)), which the other four tabs have no business touching -- this
  # one is purely a shared display source, refetched on district change
  # like settlement_extents_rv above. fetch_idp_settlements_for_district()
  # has its own cache (.idp_cache in idp_helpers.R), so this and the
  # Facilities tab's own fetch for the same district are a cache hit
  # against each other, not a duplicate network round trip.
  idp_context_rv <- reactiveVal(NULL)
  observeEvent(district_fetch(), {
    req(!is.null(active_district()))
    dsf <- tryCatch(full_district_sf(), error = function(e) NULL)
    req(!is.null(dsf))
    # Microplan site registry (all site types) -- replaces the old ArcGIS
    # IDP fetch; same columns, so every map's context layer keeps working.
    idp_context_rv(tryCatch(registry_context_sf(dsf), error = function(e) NULL))
  }, ignoreInit = TRUE)

  # Whether the CURRENT (active_campaign_id, active_district) pair is
  # scoped to 'partial' -- read live from campaign_districts, per
  # admin-configured setting (see mod_admin_tab_v2.R's Manage Districts
  # modal). 'full' (the only behavior that ever existed before this
  # feature) whenever anything here is missing or fails. 'partial'
  # (renamed from the old 'urban_only') means this district gets the
  # Campaign Scope stage between Landmarks and Facilities -- it no
  # longer implies a specific source (urban areas) or an automatically-
  # computed boundary; see planning_area_sf below.
  active_mapping_scope <- reactive({
    cid <- active_campaign_id(); dn <- active_district()
    if (is.null(cid) || is.null(dn)) return('full')
    assigned <- tryCatch(db_get_campaign_districts(pool, cid), error = function(e) NULL)
    if (is.null(assigned) || nrow(assigned) == 0) return('full')
    row <- assigned[assigned$district_name == dn, , drop = FALSE]
    if (nrow(row) == 0) return('full')
    row$mapping_scope[1] %||% 'full'
  })

  # THE planning area actually used everywhere -- landmarks, facilities,
  # health areas, and (transitively, since team-area's own planning area
  # is derived from the health area's saved boundary, not the district
  # directly) team areas too. full_district_sf() unless this district's
  # Campaign Scope stage has actually been painted and saved -- in which
  # case it's the "In Scope" polygon from that saved scope grid instead.
  #
  # Reads the CURRENT health-area session's own saved snapshot
  # (scope_saved_dfa_sf, added alongside saved_dfa_sf/landmarks/etc. on
  # mapping_versions -- same lifecycle, same table, see create_db_v2.R)
  # rather than fetching anything live -- this is deliberately the same
  # shape as saved_dfa_sf itself (a dissolved polygon per value, filtered
  # by its dfa_name column, e.g. ha_sf[ha_sf$dfa_name == nm, ] elsewhere
  # in this codebase), just with two possible values ('In Scope' / 'Out
  # of Scope') instead of many health-area names.
  #
  # Falls back to full_district_sf() whenever scope hasn't been painted
  # yet for the currently active draft (a 'partial' district's Campaign
  # Scope stage genuinely hasn't been reached/saved yet -- e.g.
  # Orientation, which runs before Landmarks and therefore before Scope
  # too) or on any failure -- this is a graceful default for an
  # in-progress draft, not the enforcement of anything; the Scope stage
  # itself (mod_campaign_scope_tab.R) is what actually prevents Facilities
  # from being reached without scope having been saved first, per the
  # same has_scope-based lock pattern health_area_locked_to_current
  # already uses for Landmarks/Facilities.
  planning_area_sf <- reactive({
    full_sf <- full_district_sf()
    req(!is.null(full_sf))

    # Prefer the live, just-submitted scope from THIS session
    # (campaign_scope$submitted_scope_sf(), set the moment a submit
    # actually completes) over health_area_session$restore_snapshot(),
    # which is a snapshot taken once at session ACTIVATION time and
    # never refreshes automatically after a later submit_stage_fn(
    # 'scope', ...) call -- confirmed directly as a real bug (facility
    # selection kept showing the full district after submitting a
    # smaller scope, since restore_snapshot() still held the pre-
    # submission, NULL-scope snapshot for the rest of the session).
    # restore_snapshot() is still needed as the fallback for the case
    # this doesn't cover: resuming a draft where scope was already
    # submitted in a PREVIOUS session, before this one's activation
    # snapshot was even taken.
    live_scope <- tryCatch(campaign_scope$submitted_scope_sf(), error = function(e) NULL)
    scope_polys <- if (!is.null(live_scope) && nrow(live_scope) > 0) {
      live_scope
    } else {
      snap <- tryCatch(health_area_session$restore_snapshot(), error = function(e) NULL)
      snap$scope_saved_dfa_sf
    }
    if (is.null(scope_polys) || nrow(scope_polys) == 0 || !('dfa_name' %in% names(scope_polys))) return(full_sf)

    in_scope <- scope_polys[scope_polys$dfa_name == 'In Scope', , drop = FALSE]
    if (nrow(in_scope) == 0 || all(sf::st_is_empty(in_scope))) return(full_sf)

    tryCatch(sf::st_transform(safe_make_valid(in_scope), 4326), error = function(e) full_sf)
  })


  zone_r <- reactive({
    req(!is.null(active_district()))
    d <- districts_shp_for_campaign(active_campaign_id()) |> dplyr::filter(district_name == active_district())
    if (nrow(d) == 0) '' else as.character(d$zone_name[1]) %||% ''
  })
  region_r <- reactive({
    req(!is.null(active_district()))
    d <- districts_shp_for_campaign(active_campaign_id()) |> dplyr::filter(district_name == active_district())
    if (nrow(d) == 0) '' else as.character(d$region_name[1]) %||% ''
  })

  # ===========================================================================
  # Session managers — independently versioned health-area and team-area
  # tracks (mod_session_manager_v2.R). No more auto-detect/branch modal, no
  # standalone Publish button — each is activated by an EXPLICIT version_id
  # from the intro tab's drill-down, and "make current" is offered at
  # submit time inside the tab itself.
  # ===========================================================================
  health_area_session <- healthAreaSessionServer(
    'ha_session', username_r = reactive(auth$username),
    district_r = active_district, campaign_id_r = active_campaign_id
  )

  team_area_session <- teamAreaSessionServer(
    'ta_session', username_r = reactive(auth$username),
    district_r = active_district, campaign_id_r = active_campaign_id,
    health_area_name_r = active_team_health_area
  )

  district_ready <- reactive(isTRUE(health_area_session$active()))

  # ── Health Areas drill-down request -> activate + route to Orientation,
  # the first stage in the sequence. A blank draft has no landmarks/
  # facilities yet; a resumed draft's already-completed stages just show
  # as already done via restore_r(), same as this always worked.
  #
  # health_area_locked_to_current tracks whether the CURRENTLY active
  # health-area session already has saved boundaries -- when TRUE,
  # Landmarks and Facilities get locked out entirely (see set_tab_enabled
  # observer and the input$main_tabs safety net below) and navigation
  # skips straight to Health Areas, since those earlier stages are
  # already locked-in inputs the existing boundaries were generated
  # from; letting a user revise them afterward would silently
  # invalidate boundaries that look unchanged. Reset to FALSE whenever a
  # genuinely blank/new-draft request comes through, so this lock never
  # incorrectly carries over from a previously continued district.
  health_area_locked_to_current <- reactiveVal(FALSE)

  # Campaign Scope's own lock, same shape as health_area_locked_to_current
  # above but one stage further along: TRUE once the CURRENTLY active
  # draft's Facilities stage has ever been entered/has data (has_scope
  # alone isn't the right signal -- painting scope doesn't itself lock
  # it; only moving on to Facilities does, per "scope is locked once
  # facilities begins"). Read from the same restore event's has_facilities
  # flag as health_area_locked_to_current already reads has_boundaries
  # from, so both locks are derived from the exact same activation
  # payload rather than two separate DB reads that could disagree.
  campaign_scope_locked_to_current <- reactiveVal(FALSE)

  observeEvent(intro$activate_health_area_request(), {
    req_ev <- intro$activate_health_area_request()
    req(!is.null(req_ev))
    active_district(req_ev$district_name)
    active_campaign_id(intro$campaign_id())
    # Entering health-area work always leaves behind whatever team-area
    # session was active before -- it belonged to a specific health area
    # (possibly in a different district entirely) that's no longer this
    # session's context. Without this, the Team Areas tab would stay
    # unlocked and pointing at stale state until the user happened to
    # revisit it via its own drill-down.
    team_area_session$deactivate()
    active_team_health_area(NULL)
    ok <- health_area_session$activate_version_id(req_ev$version_id)
    req(isTRUE(ok))
    already_mapped <- isTRUE(req_ev$has_boundaries)
    health_area_locked_to_current(already_mapped)
    campaign_scope_locked_to_current(isTRUE(req_ev$has_facilities))
    updateTabsetPanel(session, 'main_tabs',
                      # started from an earlier campaign's scope and sites: straight to the map
                      selected = if (already_mapped || isTRUE(req_ev$from_tracks)) 'tab_health_area_mapping' else 'tab_orientation')
  }, ignoreInit = TRUE)

  # ── Team Areas drill-down request -> silently activate the health-area
  # session to the district's CURRENT version (never a picker for team
  # areas' own purposes -- team areas can only ever be drawn against the
  # current health-area map), activate the team-area session to whatever
  # the user actually chose, route directly to Team Areas.
  observeEvent(intro$activate_team_area_request(), {
    req_ev <- intro$activate_team_area_request()
    req(!is.null(req_ev), db_campaign_has_team_areas(pool, intro$campaign_id()))
    active_district(req_ev$district_name)
    active_campaign_id(intro$campaign_id())
    active_team_health_area(req_ev$health_area_name)
    ha_ok <- health_area_session$activate_version_id(req_ev$health_area_version_id)
    req(isTRUE(ha_ok))
    # The health-area version activated here is, by definition, always
    # the district's current/published one (per this observer's own
    # comment above) -- so if the user later navigates to Health Areas
    # from here via the header tab, it should show the same locked,
    # skip-Landmarks-and-Facilities state as arriving there directly.
    # Same reasoning for Campaign Scope's own lock -- a published
    # version has necessarily already passed Facilities.
    health_area_locked_to_current(TRUE)
    campaign_scope_locked_to_current(TRUE)
    ta_ok <- team_area_session$activate_team_version_id(req_ev$team_version_id)
    req(isTRUE(ta_ok))
    updateTabsetPanel(session, 'main_tabs', selected = 'tab_team_area_mapping')
  }, ignoreInit = TRUE)

  # ── Health area rename (db_rename_health_area()) -- from either the
  # Health Areas tab's population table or Overview's Team Areas list.
  #
  # Team-area work open for the renamed health area is closed: the Team
  # Areas tab treats a change of health-area name as switching to a
  # different area (resets, regenerates), so it's reopened from Overview
  # under the new name instead. Its saved team areas were already moved
  # to the new name by the rename itself.
  .close_team_work_for_renamed <- function(old_name, new_name) {
    if (!identical(active_team_health_area(), old_name)) return(invisible(NULL))
    team_area_session$deactivate()
    active_team_health_area(NULL)
    showNotification(sprintf('Team areas for "%s" were closed for the rename. Reopen them from Overview → Team Areas.', new_name),
                     type = 'message', duration = 8)
  }

  # From the Health Areas tab: rename in the version that tab has open
  # (draft or published). allow_missing -- a version that hasn't stored
  # the name yet is fine; the tab's own in-session rename is then saved
  # on its next submit.
  rename_open_health_area <- function(old_name, new_name) {
    db_rename_health_area(pool, active_campaign_id(), active_district(), old_name, new_name,
                          version_id = health_area_session$version_id(), allow_missing = TRUE)
    .close_team_work_for_renamed(old_name, new_name)
  }

  # From Overview (always the published version): if this session has
  # that same version open in the Health Areas tab, rename it there too,
  # in place -- not a reload from the DB, which would drop unsaved paint.
  # Other users' open sessions pick the name up when they next open the
  # district.
  observeEvent(intro$health_area_renamed(), {
    ev <- intro$health_area_renamed()
    req(!is.null(ev))
    if (!identical(active_district(), ev$district_name) || !identical(active_campaign_id(), ev$campaign_id)) return()
    if (identical(health_area_session$version_id(), ev$version_id))
      health_area$apply_rename(ev$old_name, ev$new_name)
    .close_team_work_for_renamed(ev$old_name, ev$new_name)
  }, ignoreInit = TRUE)

  # ===========================================================================
  # Orientation
  # ===========================================================================
  orientation <- orientationTabServer(
    'orientation',
    zone               = zone_r,
    region             = region_r,
    district           = active_district,
    district_ready     = district_ready,
    active_tab         = reactive(input$main_tabs),
    submit_stage_fn    = function(stage, data) health_area_session$submit_stage(stage, data),
    restore_r          = health_area_session$restore_snapshot,
    subdivisions_r     = subdivisions_rv,
    settlement_extents_r = settlement_extents_rv,
    idp_sf_r           = idp_context_rv,
    planning_area_sf_r = planning_area_sf,
    campaign_id        = active_campaign_id
  )

  # Drafts of unsubmitted map work are kept per person, map and version
  draft_key <- function(kind, version_r) reactive({
    id <- version_r(); u <- auth$username
    if (length(id) != 1 || is.na(id) || length(u) != 1 || !nzchar(u)) NULL else list(kind = kind, version_id = id, username = u)
  })

  # ===========================================================================
  # Campaign Scope tab -- district_sf_r is full_district_sf, NOT
  # planning_area_sf (see mod_campaign_scope_tab.R's own comment on this):
  # scope decides what subset of the FULL district counts, so painting
  # needs the whole extent available to paint over.
  # ===========================================================================
  campaign_scope <- campaignScopeTabServer(
    'campaign_scope',
    district_sf_r         = full_district_sf,
    campaign_extent_r     = campaign_extent_rv,
    active_tab            = reactive(input$main_tabs),
    landmarks_r           = orientation$landmarks_r,
    subdivisions_r        = subdivisions_rv,
    settlement_extents_r  = settlement_extents_rv,
    idp_sf_r              = idp_context_rv,
    submit_stage_fn       = function(stage, data) health_area_session$submit_stage(stage, data),
    restore_r             = health_area_session$restore_snapshot,
    mapping_scope_r       = active_mapping_scope,
    draft_key_r           = draft_key('scope', health_area_session$version_id)
  )

  # In-scope population pair -- list(scope_target_pop, scope_worldpop_pop)
  # -- for the open version: the field U5 total for the In Scope area and
  # the WorldPop sum it's compared against. Written by a Campaign Scope
  # submit, or later from Health Area Mapping (set_scope_population(),
  # for districts whose scope is already locked). scope_pop_live holds
  # whichever of those happened last THIS session; otherwise the version's
  # saved snapshot -- same live-first, snapshot-second order as
  # planning_area_sf. Reset whenever a different version is opened.
  scope_pop_live <- reactiveVal(NULL)
  observeEvent(campaign_scope$submitted_scope_pop(), {
    scope_pop_live(campaign_scope$submitted_scope_pop())
  }, ignoreInit = TRUE, ignoreNULL = TRUE)
  observeEvent(health_area_session$restore_snapshot(), scope_pop_live(NULL), ignoreInit = TRUE)

  scope_pop_r <- reactive({
    live <- scope_pop_live()
    if (!is.null(live)) return(live)
    snap <- tryCatch(health_area_session$restore_snapshot(), error = function(e) NULL)
    if (is.null(snap)) NULL else snap[c('scope_target_pop', 'scope_worldpop_pop')]
  })

  # Factor every WorldPop figure for this district is scaled by
  # (scope_pop_scale(), printable_export.R); NA = plain WorldPop.
  pop_scale_r <- reactive(scope_pop_scale(scope_pop_r() %||% list()))

  set_scope_population <- function(target_pop, worldpop_pop) {
    ok <- isTRUE(health_area_session$set_scope_population(target_pop, worldpop_pop))
    if (ok) scope_pop_live(list(scope_target_pop = target_pop, scope_worldpop_pop = worldpop_pop))
    ok
  }

  observeEvent(campaign_scope$submitted(), {
    updateTabsetPanel(session, 'main_tabs', selected = 'tab_health_facility_mapping')
  }, ignoreInit = TRUE)

  # ===========================================================================
  # Facility tab
  # ===========================================================================
  submitted_facilities <- reactiveVal(NULL)

  facility <- facilityTabServer(
    'facility',
    zone                 = zone_r,
    region               = region_r,
    district             = active_district,
    district_ready       = district_ready,
    active_tab           = reactive(input$main_tabs),
    submitted_facilities = submitted_facilities,
    submit_stage_fn      = function(stage, data) health_area_session$submit_stage(stage, data),
    landmarks_r          = orientation$landmarks_r,
    subdivisions_r       = subdivisions_rv,
    settlement_extents_r = settlement_extents_rv,
    planning_area_sf_r   = planning_area_sf,
    restore_r            = health_area_session$restore_snapshot,
    campaign_id          = reactive(active_campaign_id()),
    pop_scale_r          = pop_scale_r
  )

  # ===========================================================================
  # Health area tab
  # ===========================================================================
  health_area <- healthAreaTabServer(
    'health_area',
    zone                     = zone_r,
    region                   = region_r,
    district                 = active_district,
    district_ready           = district_ready,
    active_tab               = reactive(input$main_tabs),
    facility_data            = submitted_facilities,
    all_facilities_r         = facility$facility_data,
    landmarks_r              = orientation$landmarks_r,
    subdivisions_r           = subdivisions_rv,
    settlement_extents_r     = settlement_extents_rv,
    idp_sf_r                 = idp_context_rv,
    rename_health_area_fn    = rename_open_health_area,
    planning_area_sf_r       = planning_area_sf,
    submit_stage_fn          = function(stage, data) health_area_session$submit_stage(stage, data),
    restore_r                = health_area_session$restore_snapshot,
    version_id_r             = health_area_session$version_id,
    campaign_id              = active_campaign_id,
    pop_scale_r              = pop_scale_r,
    scope_pop_r              = scope_pop_r,
    set_scope_population_fn  = set_scope_population,
    set_team_targets_fn      = function(team_targets) health_area_session$set_team_targets(team_targets),
    make_current_fn          = function(actor_role, team_plan = NULL) health_area_session$make_current(actor_role = actor_role, team_plan = team_plan),
    plan_publish_fn          = health_area_session$plan_publish,
    health_area_ids_fn       = function() {
      vid <- health_area_session$version_id()
      if (is.null(vid)) list() else tryCatch(db_get_health_area_ids(pool, vid), error = function(e) list())
    },
    actor_role_r             = actor_role_r,
    draft_key_r              = draft_key('areas', health_area_session$version_id)
  )

  # ===========================================================================
  # Team area tab — draws team boundaries within ONE health area, chosen by
  # the intro tab's drill-down (active_team_health_area). Note this takes
  # district()/campaign_id() directly rather than a planning_area_sf_r,
  # since its "district_sf" per generation call is actually a single health
  # area's polygon, computed inside the module from saved_dfa_sf_r().
  #
  # saved_dfa_sf_r's source has to cover TWO different paths:
  #   - health_area$saved_dfa_sf_r() -- the health-area tab's own live
  #     rv$saved_dfa_sf, which reflects the most recent in-session edit or
  #     submit. Populated by that tab's selected_scene(), which only runs
  #     while the health-area tab is actually active -- correct there
  #     (deferring expensive grid/BFS work until the tab is visible), but
  #     it means this stays NULL forever on the "straight to team area
  #     mapping" path, since that path deliberately never makes the
  #     health-area tab active at all (see mod_intro_tab_v2.R's header
  #     comment on the Team Areas drill-down).
  #   - health_area_session$restore_snapshot()$saved_dfa_sf -- the DB
  #     snapshot from session activation itself, set the moment
  #     activate_version_id() runs regardless of tab visibility. This is
  #     the fallback for exactly that path.
  # Prefer the live tab value when it exists (most up to date); fall back
  # to the session snapshot only when the tab never loaded one.
  # ===========================================================================
  team_area_saved_dfa_sf_r <- reactive({
    from_tab <- health_area$saved_dfa_sf_r()
    if (!is.null(from_tab)) return(from_tab)
    snap <- health_area_session$restore_snapshot()
    if (is.null(snap)) return(NULL)
    snap$saved_dfa_sf
  })

  team_area <- teamAreaTabServer(
    'team_area',
    district          = active_district,
    campaign_id       = active_campaign_id,
    district_ready    = district_ready,
    active_tab        = reactive(input$main_tabs),
    saved_dfa_sf_r    = team_area_saved_dfa_sf_r,
    health_area_name  = active_team_health_area,
    all_facilities_r  = facility$facility_data,
    landmarks_r       = orientation$landmarks_r,
    settlement_extents_r = settlement_extents_rv,
    idp_sf_r          = idp_context_rv,
    submit_stage_fn   = function(data) team_area_session$submit_stage(data),
    set_team_field_pop_overrides_fn = function(overrides) team_area_session$set_team_field_pop_overrides(overrides),
    restore_r         = team_area_session$restore_snapshot,
    make_current_fn   = function() team_area_session$make_current(),
    is_stale_r        = team_area_session$is_stale,
    draft_key_r       = draft_key('teams', team_area_session$team_version_id)
  )

  # microplan tab removed entirely — no server call for it.

  # ===========================================================================
  # Export tab — standalone, available to every user regardless of role or
  # whatever district/session is currently active. Scoped entirely to
  # current/published data (see mod_export_tab.R's own header comment).
  # ===========================================================================
  exportTabServer('export', districts_shp = districts_shp)

  # Sites tab: unlocked once a district is chosen. Its district follows the session's district,
  # and the Introduction table's "Sites" button sets it directly (without
  # starting a health-area/team-area session). In a team-area session on
  # the same district the health area is fixed too. Health/team areas come
  # from the campaign's current versions.
  sites_district <- reactiveVal(NULL)
  sites_campaign <- reactiveVal(NULL)
  observeEvent(list(active_district(), active_campaign_id()), {
    sites_district(active_district()); sites_campaign(active_campaign_id())
  }, ignoreInit = TRUE)
  observeEvent(intro$open_sites_request(), {
    r <- intro$open_sites_request(); req(!is.null(r$district_name))
    sites_district(r$district_name); sites_campaign(r$campaign_id)
    updateTabsetPanel(session, 'main_tabs', selected = 'tab_sites')
  }, ignoreInit = TRUE)
  sitesTabServer('sites',
                 campaign_id_r    = reactive(sites_campaign() %||% active_campaign_id() %||% intro$campaign_id()),
                 district_r       = sites_district,
                 health_area_r    = reactive(if (isTRUE(team_area_session$active()) &&
                                                 identical(sites_district(), active_district())) active_team_health_area() else NULL),
                 username_r       = reactive(auth$username),
                 active_r         = reactive(identical(input$main_tabs, 'tab_sites')))

  # ===========================================================================
  # Facility restore side-effect — extracting submitted_facilities from a
  # restored health-area snapshot is server.R-specific glue, not something
  # any single tab's own restore handles (facility tab reads
  # submitted_facilities as a reactiveVal it doesn't own). Each tab's own
  # restore_r() observer (wired above) handles its own restoration; this is
  # purely the cross-tab side-effect the old server.R also had.
  # ===========================================================================
  observeEvent(health_area_session$restore_snapshot(), {
    snap <- health_area_session$restore_snapshot()
    req(!is.null(snap))

    fac_sf <- tryCatch({
      parts <- Filter(Negate(is.null), list(snap$odk_sf, snap$app_sf))
      parts <- Filter(function(x) inherits(x, 'sf') && nrow(x) > 0, parts)
      if (length(parts) == 0) NULL else do.call(rbind, parts)
    }, error = function(e) NULL)

    # Always replaced, never left as-is: a version with no submitted
    # coordination sites must clear them, or the PREVIOUS district's sites
    # would carry over and seed this district's health-area generation.
    sia <- NULL
    if (!is.null(fac_sf)) {
      fac_df <- facility_sf_to_df(fac_sf)
      sia    <- fac_df[
        !is.na(fac_df$polio_sia_coordination_site) &
          fac_df$polio_sia_coordination_site == 'Yes', ,
        drop = FALSE
      ]
    }
    submitted_facilities(if (!is.null(sia) && nrow(sia) > 0) sia else NULL)
  }, ignoreNULL = TRUE, ignoreInit = TRUE)

  # ===========================================================================
  # Tab locking — Orientation/Facilities/Health Areas need an active
  # health-area session; Team Areas needs its own active team-area session
  # (independent gate, since a user can be mid-Team-Areas without the
  # health-area session having ever been visibly opened -- it was
  # activated silently by the Team Areas drill-down).
  # ===========================================================================
  set_tab_enabled <- function(value, enabled, title = 'Choose a district from the Introduction tab first') {
    session$sendCustomMessage(
      'set_tab_enabled',
      list(value = value, enabled = isTRUE(enabled), title = title)
    )
  }

  # Team Areas tab: hidden when the campaign has team areas off (re-read on
  # every tab change, so an admin's switch is picked up).
  observe({
    input$main_tabs
    on <- db_campaign_has_team_areas(pool, intro$campaign_id())
    shinyjs::toggle(selector = "#header-tabs [data-tab='tab_team_area_mapping']", condition = on)
    if (!on && isTRUE(isolate(team_area_session$active()))) {
      team_area_session$deactivate()
      if (identical(isolate(input$main_tabs), 'tab_team_area_mapping'))
        updateTabsetPanel(session, 'main_tabs', selected = 'tab_intro')
    }
  })

  observe({
    ready  <- isTRUE(district_ready())
    locked <- isTRUE(health_area_locked_to_current())
    scope_locked    <- isTRUE(campaign_scope_locked_to_current())
    set_tab_enabled('tab_orientation',             ready && !locked,
                    title = if (locked) 'This district\'s health areas are already mapped -- Landmarks is locked for this session' else 'Choose a district from the Introduction tab first')
    # Enabled for every district -- 'full' and 'partial' (see mod_admin_
    # tab_v2.R) only differ in the starting canvas (see mod_campaign_
    # scope_tab.R), and every district gets the in-scope population prompt
    # on submit. Locks independently of health_area_locked_to_current --
    # scope locks one stage later, once Facilities begins, not at the
    # same point Landmarks/Facilities do.
    set_tab_enabled('tab_campaign_scope',          ready && !scope_locked,
                    title = if (scope_locked) 'Campaign scope is locked for this session -- facilities work has already begun'
                            else 'Choose a district from the Introduction tab first')
    # Facilities stays clickable on a mapped district, but asks first
    # (warning dialog below) -- changing sites redraws the health areas.
    set_tab_enabled('tab_health_facility_mapping', ready)
    session$sendCustomMessage('set_tab_confirm', list(value = 'tab_health_facility_mapping', confirm = ready && locked))
    set_tab_enabled('tab_health_area_mapping',     ready)
    set_tab_enabled('tab_sites',                   !is.null(sites_district()))
    set_tab_enabled('tab_team_area_mapping',       isTRUE(team_area_session$active()),
                    title = 'Choose a health area from the Introduction tab first')
  })

  # ── Going back to Facilities on an already-mapped district. Changing
  # sites under existing boundaries would leave them silently wrong, so
  # the user is warned first that submitting new sites regenerates every
  # health area from them. A published version is never changed: the
  # Facilities submit forks a draft (db_submit_stage_v2).
  .show_change_sites_dialog <- function() {
    showModal(modalDialog(
      title = 'Change coordination sites?',
      p('This district\'s health areas are already drawn from its current coordination sites.'),
      p(strong('If you move, add or remove a coordination site and Submit on Facilities, every health area in this district is redrawn from the new sites.'),
        ' Boundary edits made so far are replaced.'),
      p('Renaming a site does not need this -- rename the health area on the Health Areas tab instead.'),
      p('After submitting Facilities, check the redrawn health areas and Submit them, so the saved boundaries match the new sites.',
        ' If this version is published, your changes go into a new draft; the published version stays as it is.'),
      footer = tagList(modalButton('Cancel'),
                       actionButton('unlock_facilities_confirm', 'Go to Facilities', class = 'btn btn-warning')),
      easyClose = TRUE
    ))
  }

  observeEvent(input$confirm_tab_click, {
    req(identical(input$confirm_tab_click$tab, 'tab_health_facility_mapping'), isTRUE(district_ready()))
    if (isTRUE(health_area_locked_to_current())) .show_change_sites_dialog()
    else updateTabsetPanel(session, 'main_tabs', selected = 'tab_health_facility_mapping')
  }, ignoreInit = TRUE)

  observeEvent(input$unlock_facilities_confirm, {
    removeModal()
    req(isTRUE(district_ready()))
    health_area_locked_to_current(FALSE)
    updateTabsetPanel(session, 'main_tabs', selected = 'tab_health_facility_mapping')
  }, ignoreInit = TRUE)

  observeEvent(input$main_tabs, {
    # Dismisses the intro tab's loading modal (mod_intro_tab_v2.R's
    # .show_loading_modal()) -- this fires once the CLIENT confirms the
    # tab has actually switched, which can only happen after every
    # heavy computation in this reactive cascade (grid builds, raster
    # extraction, urban-area fetches, etc. -- all of it, across every
    # downstream module) has already finished server-side, since none
    # of that outgoing state reaches the browser until this same flush
    # completes. Harmless no-op if no modal is currently open.
    removeModal()
    cat("[navdebug] input$main_tabs fired:", input$main_tabs,
       "| district_ready:", isTRUE(district_ready()),
       "| health_area_locked_to_current:", isTRUE(health_area_locked_to_current()),
       "| team_area_session$active:", isTRUE(team_area_session$active()), "\n")
    locked_on_health_area <- c('tab_orientation', 'tab_campaign_scope', 'tab_health_facility_mapping', 'tab_health_area_mapping')
    if (identical(input$main_tabs, 'tab_sites') && is.null(sites_district())) {
      updateTabsetPanel(session, 'main_tabs', selected = 'tab_intro')
      showNotification('Choose a district from the Introduction tab first.', type = 'message', duration = 3)
      return()
    }
    if (input$main_tabs %in% locked_on_health_area && !isTRUE(district_ready())) {
      cat("[navdebug] REDIRECT to tab_intro -- reason: locked_on_health_area tab with district_ready FALSE\n")
      updateTabsetPanel(session, 'main_tabs', selected = 'tab_intro')
      showNotification('Choose a district from the Introduction tab first.', type = 'message', duration = 3)
      return()
    }
    # Same visual lock as set_tab_enabled() above, enforced server-side --
    # e.g. against the browser back button landing directly on a locked
    # tab's URL fragment, which set_tab_enabled()'s own client-side click
    # guard alone wouldn't catch.
    if (input$main_tabs %in% c('tab_orientation', 'tab_health_facility_mapping') &&
        isTRUE(health_area_locked_to_current())) {
      cat("[navdebug] REDIRECT to tab_health_area_mapping -- reason: locked-out tab with health_area_locked_to_current TRUE\n")
      updateTabsetPanel(session, 'main_tabs', selected = 'tab_health_area_mapping')
      showNotification('This district\'s health areas are already mapped. To change coordination sites, click the Facilities tab.',
                       type = 'message', duration = 4)
      return()
    }
    # Same server-side enforcement for Campaign Scope specifically -- a
    # 'full'-scope district landing here (e.g. a stale URL fragment from
    # when the district was still 'partial') or a 'partial' district
    # whose scope is already locked both redirect the same way
    # set_tab_enabled()'s title text above explains why the tab wasn't
    # clickable in the first place.
    if (identical(input$main_tabs, 'tab_campaign_scope') &&
        isTRUE(campaign_scope_locked_to_current())) {
      cat("[navdebug] REDIRECT away from tab_campaign_scope -- reason: already locked\n")
      updateTabsetPanel(session, 'main_tabs', selected = 'tab_health_facility_mapping')
      showNotification('Campaign scope is locked -- facilities work has already begun.', type = 'message', duration = 3)
      return()
    }
    if (identical(input$main_tabs, 'tab_team_area_mapping') && !isTRUE(team_area_session$active())) {
      cat("[navdebug] REDIRECT to tab_intro -- reason: tab_team_area_mapping with team_area_session inactive\n")
      updateTabsetPanel(session, 'main_tabs', selected = 'tab_intro')
      showNotification('Choose a health area from the Introduction tab first.', type = 'message', duration = 3)
    }
  }, ignoreInit = TRUE)
}

# Shiny uses the value of server.R as the server function when it runs
# ui.R/server.R directly, so app_server (not main_app_server) must come last.
app_server
