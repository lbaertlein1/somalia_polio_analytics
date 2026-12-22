healthAreaTabUI <- function(id) {
  ns <- NS(id)
  fluidRow(
    column(width = 3, healthAreaControlsUI(ns('controls'))),
    column(width = 6, div(style = 'height: calc(100vh - 120px);', healthAreaMapUI(ns('map')))),
    column(width = 3,
           div(style = 'overflow-y: auto; height: calc(100vh - 120px);',
               uiOutput(ns('scope_pop_summary')),
               healthAreaPopulationUI(ns('population'), name_col_label = "Health Area", allow_rename = TRUE)))
  )
}

healthAreaTabServer <- function(
    id,
    zone, region, district, district_ready,
    active_tab,
    facility_data,
    coordination_sites  = NULL,
    all_facilities_r    = reactive(NULL),
    landmarks_r         = reactive(NULL),
    subdivisions_r      = reactive(NULL),
    planning_area_sf_r  = reactive(NULL),
    submit_stage_fn     = NULL,
    restore_r           = reactive(NULL),
    # The open version, to find the earlier campaign it was started from
    version_id_r        = reactive(NULL),
    # Optional -- feeds compute_n_teams()'s per-campaign target_pop_per_team
    # lookup in the post-submit team-targets modal below. Defaults to
    # reactive(NULL), which compute_n_teams() already handles gracefully
    # (falls back to the global default of 400/team), so existing callers
    # that don't pass this are unaffected.
    campaign_id         = reactive(NULL),
    # scope_pop_scale() for this district (server.R's pop_scale_r): every
    # population figure shown on this tab is WorldPop x this factor
    # (Scaled WorldPop U5). NA = plain WorldPop U5 (no In-Scope Field U5).
    pop_scale_r         = reactive(NA_real_),
    # list(scope_target_pop, scope_worldpop_pop) behind pop_scale_r, and
    # set_scope_population_fn(target_pop, worldpop_pop) -> TRUE/FALSE to
    # add/edit it from here -- the way back for a district whose Campaign
    # Scope is already locked (health or team areas mapped). NULL hides
    # the edit link.
    scope_pop_r             = reactive(NULL),
    set_scope_population_fn = NULL,
    # set_team_targets_fn(team_targets) -> TRUE/FALSE: saves the Team
    # Planning Targets (Field Target U5 / Field Requested Teams per health
    # area) in place on the open version, without re-submitting boundaries
    # -- so they can be added or changed at any time, including for a
    # district whose team areas are already published. NULL falls back to
    # re-submitting the "areas" stage (the old behaviour).
    set_team_targets_fn     = NULL,
    # "Make current" support -- wired from server.R to
    # healthAreaSession$make_current / healthAreaSession$plan_publish
    # (mod_session_manager_v2.R). Without make_current_fn the prompt is
    # never offered; without plan_publish_fn no team-map summary is shown
    # (db_publish_version() then works the plan out itself).
    make_current_fn          = NULL,
    plan_publish_fn          = NULL,
    # health_area_ids_fn() -> {dfa_name: {health_area_id, ...}} of the open
    # version as saved now; rows of an uploaded population template are
    # matched on these IDs (helpers/population_template.R).
    health_area_ids_fn       = NULL,
    actor_role_r             = reactive('user'),
    # Context-only overlays, shown the same way subdivisions_r already
    # is -- see server.R's settlement_extents_rv / idp_context_rv.
    settlement_extents_r     = reactive(NULL),
    idp_sf_r                 = reactive(NULL),
    # function(old_name, new_name) -> renames in the DB (server.R wires it
    # to db_rename_health_area() on the open version); stop()s with a
    # user-facing message if the rename isn't allowed. NULL = rename off.
    rename_health_area_fn    = NULL,
    # list(kind, version_id, username) the drafts are stored under; NULL = none
    draft_key_r              = reactive(NULL)
) {
  moduleServer(id, function(input, output, session) {
    
    controls      <- healthAreaControlsServer("controls", campaign_id = campaign_id)
    map_mod       <- healthAreaMapServer("map")
    active_dfa_rv <- reactiveVal('Inaccessible')
    restore_just_applied     <- reactiveVal(FALSE)
    pending_restore          <- reactiveVal(NULL)
    areas_regenerated_counter <- reactiveVal(0L)
    changed_areas_rv          <- reactiveVal(character(0))
    last_scene_key            <- reactiveVal(NULL)
    areas_submitted_to_db     <- reactiveVal(FALSE)   # TRUE after submit, FALSE after any assignment change
    # ── Animated propagation reveal ──────────────────────────────────────────
    # Cosmetic only: propagate_assignments() itself still runs as one
    # single, blocking call with its full friction/population-weighted
    # cost function completely unchanged -- nothing about the algorithm
    # is made incremental. This animates the REVEAL of its
    # already-computed, correct result, using cumulative_cost (how
    # costly it was to reach each cell from its seed) to replay cells in
    # the order the real BFS would have reached them. A genuinely
    # different, lower-risk approach than making propagate_assignments()
    # itself wave-by-wave, which would mean rewriting a core, tested
    # algorithm shared with team-area generation.
    WAVE_COUNT       <- 24
    WAVE_INTERVAL_MS <- 150   # was 60 -- too fast to actually see; 24 waves
    # at 150ms is ~3.6s total, matching the pace
    # confirmed visible in the scale-test demo.
    wave_queue <- reactiveVal(NULL)   # list of {cellId: dfaName} maps, one per remaining wave, or NULL when idle
    wave_final <- reactiveVal(NULL)   # the real, full assignments to restore into rv$current_assignments once done
    
    # Set right when a freshly-generated scene sends itself (with the
    # animation's distinct colors) as part of the SAME tab-switch event
    # that also fires observeEvent(active_tab()) below -- navigating to
    # this tab for the first time both makes tab_active() true (letting
    # selected_scene() finally compute) AND changes active_tab() itself,
    # so both observers fire together. Without this flag, active_tab()'s
    # own send_current_scene() call (no color override, since it has no
    # idea an animation is in progress) immediately re-sends the scene
    # with the plain palette right after the correctly-colored one --
    # confirmed directly: two loadScene calls back to back, first with
    # real colors, second all gray. This flag lets the fresh scene claim
    # that one tab-switch event so the resend observer skips it exactly
    # once, rather than every genuine "tab became visible again" case
    # after that.
    scene_claimed_this_tab_switch <- reactiveVal(FALSE)
    
    start_wave_reveal <- function(cell_ids, costs, area_by_cell) {
      # Defensive fallback: if costs is ever missing/malformed for any
      # reason (e.g. a future refactor of selected_scene()'s reconstructed
      # list drops cumulative_cost again the way it silently did once
      # already), reveal everything in one wave rather than erroring the
      # whole scene-load observer -- no animation in that case, but no
      # crash either.
      if (is.null(costs) || !is.numeric(costs) || length(costs) != length(cell_ids)) {
        wave_queue(list(setNames(as.list(area_by_cell), as.character(cell_ids))))
        return(invisible(NULL))
      }
      ord    <- order(costs, na.last = TRUE)
      nn     <- length(ord)
      bucket <- pmin(WAVE_COUNT, ceiling(seq_len(nn) / nn * WAVE_COUNT))
      waves  <- lapply(seq_len(WAVE_COUNT), function(w) {
        idx <- ord[bucket == w]
        if (length(idx) == 0) return(NULL)
        setNames(as.list(area_by_cell[idx]), as.character(cell_ids[idx]))
      })
      wave_queue(Filter(Negate(is.null), waves))
    }
    
    # A distinct color per health area, for the animation's duration only.
    # make_fill_colors()/current_fill_colors() -- the normal palette --
    # is deliberately built for paint mode's own UX: every area gets the
    # SAME neutral color except whichever one is currently active/
    # selected, which is highlighted. Correct for painting, but exactly
    # wrong for this animation, where seeing every area's own wavefront
    # simultaneously is the whole point. Inaccessible/Unpopulated still
    # keep their normal special colors; every real area gets its own
    # distinct hue instead of the shared neutral one.
    animation_fill_colors <- function(dfa_names) {
      names_u <- unique(as.character(dfa_names))
      real    <- setdiff(names_u, extra_dfa_names)
      special <- intersect(names(special_fill_colors), names_u)
      pal     <- if (length(real) > 0) {
        # substr(..., 1, 7): grDevices::rainbow() returns 8-digit hex
        # (#RRGGBBAA, alpha included) by default -- stripped to 7-digit
        # #RRGGBB here since that's the format every other color constant
        # in this app already uses (nonselected_fill_color, special_fill_
        # colors), and an 8-digit value reaching Leaflet/Canvas fillColor
        # parsing was a real risk worth eliminating outright rather than
        # leaving as a live inconsistency.
        setNames(substr(grDevices::rainbow(length(real), s = 0.6, v = 0.9), 1, 7), real)
      } else character(0)
      out <- c(pal, special_fill_colors[special])
      out[names_u[!(names_u %in% names(out))]] <- nonselected_fill_color
      out
    }
    
    HIGHLIGHT_TICKS <- 5   # ~5 * WAVE_INTERVAL_MS (750ms) of all-boundaries
    # highlight after the last wave, before settling
    # into normal paint mode's usual appearance.
    highlight_ticks_remaining <- reactiveVal(0L)
    
    wave_timer <- reactiveTimer(WAVE_INTERVAL_MS)
    observeEvent(wave_timer(), {
      q <- wave_queue()
      
      if (!is.null(q) && length(q) > 0) {
        send_paint_message('paint_reveal_wave', list(assignments = q[[1]]))
        if (length(q) <= 1) {
          wave_queue(NULL)
          # All cells revealed -- briefly highlight every area's boundary
          # (not just whichever is active/selected) for a clear "here's
          # how it divided up" moment, before transitioning to normal
          # paint mode's actual appearance.
          send_paint_message('paint_highlight_all_boundaries', list(highlight = TRUE))
          highlight_ticks_remaining(HIGHLIGHT_TICKS)
        } else {
          wave_queue(q[-1])
        }
        return()
      }
      
      if (highlight_ticks_remaining() > 0) {
        remaining <- highlight_ticks_remaining() - 1L
        highlight_ticks_remaining(remaining)
        if (remaining == 0) {
          final <- wave_final()
          if (!is.null(final)) { rv$current_assignments <- final; wave_final(NULL) }
          # If the currently-active area has zero cells assigned (true by
          # definition for the default active_dfa_rv() start value,
          # 'Inaccessible', right after a fresh generation -- nothing is
          # ever auto-assigned there, only manually painted later) then
          # boundary visibility, which is gated on a cell's area matching
          # the active one, would have nothing to ever match: no boundary
          # would show at all once the all-boundaries highlight below
          # turns off. Switching to the first real area here fixes that
          # specific transition without touching the app's own default
          # of starting active on Inaccessible/Unpopulated generally --
          # a user can still select Inaccessible themselves afterward,
          # this only prevents landing on an empty, boundary-less view
          # the moment the animation ends.
          if (sum(rv$current_assignments == active_dfa_rv(), na.rm = TRUE) == 0) {
            real_names <- setdiff(rv$dfa_names, extra_dfa_names)
            if (length(real_names) > 0) active_dfa_rv(real_names[[1]])
          }
          # Boundary highlight turns back OFF here -- team areas (which
          # never went through this animation at all, and so never had
          # this flag touched) only ever show a border for whichever
          # area is currently active, and that's the paint-display style
          # to match: brief, all-boundaries-visible moment right as the
          # animation finishes, then back to normal paint mode's actual
          # resting appearance (only the active area's border shown).
          send_paint_message('paint_highlight_all_boundaries', list(highlight = FALSE))
          send_paint_message('paint_set_colors', list(
            colors    = as.list(current_fill_colors()),
            activeDfa = active_dfa_rv()
          ))
          if (tab_active()) editor$auto_tidy()
        }
      }
    })
    
    normalize_dfa_names <- function(x) {
      x <- unique(as.character(x)); x <- x[!is.na(x) & nzchar(x)]
      c(setdiff(x, extra_dfa_names), extra_dfa_names)
    }
    
    # Returns names of health areas whose geometry changed between two saved sf objects.
    .find_changed_areas <- function(old_sf, new_sf) {
      if (is.null(old_sf) || nrow(old_sf) == 0 ||
          is.null(new_sf) || nrow(new_sf) == 0) return(character(0))
      changed <- character(0)
      for (area_name in setdiff(unique(new_sf$dfa_name), extra_dfa_names)) {
        old_geom <- old_sf[old_sf$dfa_name == area_name, ]
        new_geom <- new_sf[new_sf$dfa_name == area_name, ]
        if (nrow(old_geom) == 0) next   # new area — no existing planning data
        equal <- tryCatch(
          isTRUE(sf::st_equals(sf::st_geometry(old_geom),
                               sf::st_geometry(new_geom))[[1]]),
          error = function(e) FALSE
        )
        if (!equal) changed <- c(changed, area_name)
      }
      changed
    }
    
    rv <- reactiveValues(
      district_sf = NULL, district_base_sf = NULL,
      grid_sf = NULL, initial_assignments = NULL, current_assignments = NULL,
      saved_dfa_sf = NULL, neighbors_list = NULL, edge_list = NULL,
      pop_overlay_sf = NULL, friction_overlay_sf = NULL, pop_table = NULL,
      max_dim_m = NULL, brush_limits = NULL,
      seed_points = NULL, dfa_names = all_dfa_names, friction_path = NULL,
      smoothed_dfa_sf = NULL,   # vertex-refined boundary; NULL until first refined+saved
      # Per-health-area team-planning targets, keyed by health area name:
      # list(target_pop = <numeric or NA>, requested_teams = <integer or NA>).
      # Populated via the post-submit modal below; read by Team Areas to
      # override its own compute_n_teams() recommendation when the field
      # requested-teams value is present.
      team_targets = list(),
      # Spec of the grid rv$grid_sf was built on (helpers/variable_grid.R);
      # NULL = standard grid. Set together with rv$grid_sf from the scene,
      # so it always describes the grid current_assignments belong to.
      grid_spec = NULL
    )
    # Grid the NEXT scene is built on (NULL = standard grid):
    #   - a version with saved health areas: the grid it was saved on
    #     (paint_grid_spec; NULL for every version saved before the variable
    #     grid existed, so those keep their square grid and stay editable);
    #   - otherwise (new health areas): the finer-grid-in-towns grid chosen
    #     automatically from WorldPop and the coordination sites
    #     (auto_grid_spec, below) -- the standard grid when nothing qualifies.
    grid_fixed_rv <- reactiveVal(list(fixed = FALSE, spec = NULL))
    grid_spec_rv  <- reactive({
      m <- grid_fixed_rv()
      if (isTRUE(m$fixed)) m$spec else auto_grid_spec()
    })
    
    in_vertex_mode <- reactiveVal(FALSE)
    
    observeEvent(controls$help_click(), { show_help_modal(session, campaign_id = campaign_id()) })
    
    tab_active <- reactive({ identical(active_tab(), "tab_health_area_mapping") })
    
    # Reset every user-adjustable control (brush size, overlay toggles,
    # paint/refine step, smoothness/stiffness) back to default the moment
    # the user navigates AWAY from this tab -- resetting on exit rather
    # than on entry means the next visit never briefly shows stale
    # values before the reset takes effect.
    observeEvent(tab_active(), {
      if (!isTRUE(tab_active())) controls$reset_controls()
    }, ignoreInit = TRUE)
    
    current_fill_colors <- reactive({
      make_fill_colors(active_dfa = active_dfa_rv(), dfa_names = rv$dfa_names)
    })
    
    # ── Health area rename ──────────────────────────────────────────────────
    # Typed into the name column of the population table. Renames in two
    # places at once: the open version's DB row in place (rename_health_
    # area_fn -> db_rename_health_area(), names only, never geometry -- a
    # no-op if this version hasn't stored the name yet), and this
    # session's own state, including the map in the browser. The session
    # side is renamed rather than reloaded from the DB so unsaved paint
    # strokes aren't lost.
    .apply_health_area_rename <- function(old_name, new_name) {
      rn <- function(x) { if (is.null(x)) return(x); x <- as.character(x); x[!is.na(x) & x == old_name] <- new_name; x }
      rv$dfa_names           <- rn(rv$dfa_names)
      rv$current_assignments <- rn(rv$current_assignments)
      # Fallback for any cell the browser doesn't report (see the
      # assignments observer) -- the old name must not sneak back in here.
      rv$initial_assignments <- rn(rv$initial_assignments)
      if (!is.null(rv$saved_dfa_sf))    rv$saved_dfa_sf$dfa_name    <- rn(rv$saved_dfa_sf$dfa_name)
      if (!is.null(rv$smoothed_dfa_sf)) rv$smoothed_dfa_sf$dfa_name <- rn(rv$smoothed_dfa_sf$dfa_name)
      if (old_name %in% names(rv$team_targets)) names(rv$team_targets)[names(rv$team_targets) == old_name] <- new_name
      changed_areas_rv(rn(changed_areas_rv()))
      editor$renamed(stats::setNames(new_name, old_name))
      if (!is.null(wave_final())) wave_final(rn(wave_final()))
      if (!is.null(wave_queue())) wave_queue(lapply(wave_queue(), function(w) lapply(w, function(v) if (identical(v, old_name)) new_name else v)))
      if (identical(active_dfa_rv(), old_name)) active_dfa_rv(new_name)
      if (!is.null(rv$grid_sf) && isTRUE(scene_ever_sent()))
        send_paint_message("paint_rename_area", list(oldName = old_name, newName = new_name))
      if (!is.null(rv$grid_sf) && length(rv$current_assignments) == nrow(rv$grid_sf))
        recompute_population_table(rv$current_assignments)
      invisible(TRUE)
    }

    .on_health_area_rename <- function(old_name, new_name) {
      fail <- function(msg) { showNotification(msg, type = "warning", duration = 5); FALSE }
      if (is.null(rename_health_area_fn)) return(FALSE)
      if (old_name %in% extra_dfa_names) return(fail(sprintf('"%s" can\'t be renamed.', old_name)))
      if (tolower(new_name) %in% tolower(extra_dfa_names)) return(fail(sprintf('"%s" is a reserved name.', new_name)))
      if (nchar(new_name) > 100) return(fail('The new name is too long (100 characters max).'))
      if (tolower(new_name) %in% tolower(setdiff(rv$dfa_names, old_name)))
        return(fail(sprintf('A health area named "%s" already exists.', new_name)))
      ok <- tryCatch({ rename_health_area_fn(old_name, new_name); TRUE },
                     error = function(e) fail(conditionMessage(e)))
      if (!isTRUE(ok)) return(FALSE)
      .apply_health_area_rename(old_name, new_name)
      showNotification(sprintf('Renamed "%s" to "%s".', old_name, new_name), type = "message", duration = 3)
      TRUE
    }

    healthAreaPopulationServer(
      "population",
      active_dfa_rv        = active_dfa_rv,
      show_pop_raster      = controls$show_pop_raster,
      show_friction_raster = controls$show_friction_raster,
      pop_table            = reactive(rv$pop_table),
      in_vertex_mode       = in_vertex_mode,
      allow_rename         = !is.null(rename_health_area_fn),
      on_rename            = .on_health_area_rename,
      pop_col_label        = function() if (is.na(pop_scale_r())) .WP_POP_COL else .SCALED_POP_COL,
      # WorldPop U5 alongside, only when the main column is the scaled one.
      raw_col_label        = function() if (is.na(pop_scale_r())) NULL else .WP_POP_COL
    )
    
    # ── In-Scope Field U5 (the field figure WorldPop is scaled to) ───────
    # WorldPop over the planning area, i.e. the In Scope area (the whole
    # district if scope was never painted) -- recomputed rather than read
    # from the stored scope_worldpop_pop, so an edit here always compares
    # against the boundary actually in use.
    in_scope_worldpop <- reactive({
      pa <- tryCatch(planning_area_sf_r(), error = function(e) NULL)
      req(!is.null(pa), nrow(pa) > 0)
      sum(.polygon_u5_population(pa, u5_rast), na.rm = TRUE)
    })

    output$scope_pop_summary <- renderUI({
      req(isTRUE(district_ready()))
      field <- .unwrap_num((scope_pop_r() %||% list())$scope_target_pop)
      wp    <- tryCatch(in_scope_worldpop(), error = function(e) NA_real_)
      div(
        style = 'font-size:11px;color:#475569;margin-bottom:8px;padding:6px 8px;border:1px solid #e2e8f0;border-radius:4px;background:#f8fafc;',
        div(style = 'font-weight:600;margin-bottom:2px;', 'Population figures'),
        div(sprintf('In Scope area -- %s: %s  |  In-Scope Field U5: %s', .WP_POP_COL, .fmt_pop(wp), .fmt_field(field))),
        if (!is.na(field)) div(style = 'color:#64748b;',
                               'Health area figures below are Scaled WorldPop U5 -- WorldPop scaled to the In-Scope Field U5.'),
        div(style = 'margin-top:3px;',
          if (!is.null(set_scope_population_fn))
            actionLink(session$ns('edit_scope_pop'), if (is.na(field)) 'Add In-Scope Field U5' else 'Edit In-Scope Field U5'),
          # Only once this version has health areas to attach targets to.
          if (!is.null(set_team_targets_fn) && !is.null(rv$saved_dfa_sf))
            tagList(' | ', actionLink(session$ns('edit_team_targets'), 'Edit health area Field Target U5s'))
        ),
        if (!is.null(set_team_targets_fn) && !is.null(set_scope_population_fn) && !is.null(rv$saved_dfa_sf))
          div(style = 'margin-top:2px;', 'Or fill them in Excel: ',
              downloadLink(session$ns('pop_template_download'), 'download template'), ' | ',
              actionLink(session$ns('pop_template_upload'), 'upload filled template')),
        div(style = 'color:#94a3b8;', 'Changing these never changes any boundary.')
      )
    })

    # ---- Population figures template (download, fill, upload) -------------
    # Pre-filled with the figures saved now; on upload the changes are shown
    # and saved in place with the same functions as the two edit dialogs.
    .template_rows <- function() {
      req(!is.null(rv$pop_table))
      a <- rv$pop_table[!(rv$pop_table$area_name %in% c('District Total', extra_dfa_names)), , drop = FALSE]
      ids <- if (is.null(health_area_ids_fn)) list() else health_area_ids_fn()
      tg <- function(n, f) { v <- (rv$team_targets[[n]] %||% list())[[f]]; if (is.null(v) || length(v) == 0) NA_real_ else as.numeric(v[[1]]) }
      data.frame(id = vapply(a$area_name, function(n) as.character((ids[[n]] %||% list())$health_area_id %||% '')[1], character(1)),
                 name = a$area_name, wp = a$raw_worldpop %||% NA_real_, scaled = a$est_u5_pop,
                 target = vapply(a$area_name, tg, numeric(1), f = 'target_pop'),
                 teams  = vapply(a$area_name, tg, numeric(1), f = 'requested_teams'), stringsAsFactors = FALSE)
    }

    output$pop_template_download <- downloadHandler(
      filename = function() paste0('population_figures_', gsub('[^A-Za-z0-9]+', '_', district() %||% 'district'), '.xlsx'),
      content = function(file) {
        field <- .unwrap_num((scope_pop_r() %||% list())$scope_target_pop)
        wp    <- tryCatch(in_scope_worldpop(), error = function(e) NA_real_)
        write_population_template(file, district(), .template_rows(), list(wp = wp, field = if (is.na(field)) NA else field))
      })

    pop_upload_pending <- reactiveVal(NULL)
    observeEvent(input$pop_template_upload, {
      req(!isTRUE(in_vertex_mode()))
      pop_upload_pending(NULL)
      showModal(modalDialog(
        title = 'Upload population figures', size = 'm', easyClose = FALSE,
        footer = tagList(modalButton('Cancel'), actionButton(session$ns('pop_template_save'), 'Save', class = 'btn btn-primary')),
        fileInput(session$ns('pop_template_file'), 'Filled template (.xlsx)', accept = '.xlsx', width = '100%'),
        uiOutput(session$ns('pop_template_preview'))
      ))
    }, ignoreInit = TRUE)

    observeEvent(input$pop_template_file, {
      f <- input$pop_template_file
      req(!is.null(f))
      up <- read_population_template(f$datapath)
      if (is.null(up$rows)) { pop_upload_pending(list(problems = up$problems, changes = NULL)); return() }
      cur <- .template_rows()
      ids <- if (is.null(health_area_ids_fn)) list() else health_area_ids_fn()
      m <- match_population_template(up, ids, cur$name)
      j <- match(m$map$name, cur$name)
      m$map$target[m$map$keep_target] <- cur$target[j][m$map$keep_target]
      m$map$teams[m$map$keep_teams]   <- cur$teams[j][m$map$keep_teams]
      same <- function(a, b) (is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & a == b)
      changed <- !(same(m$map$target, cur$target[j]) & same(m$map$teams, cur$teams[j]))
      field_now <- .unwrap_num((scope_pop_r() %||% list())$scope_target_pop)
      pop_upload_pending(list(problems = m$problems, map = m$map[changed, , drop = FALSE], old = cur[j[changed], , drop = FALSE],
                              scope_field = up$scope_field, scope_changed = !same(up$scope_field, field_now), field_now = field_now))
    }, ignoreInit = TRUE)

    output$pop_template_preview <- renderUI({
      p <- pop_upload_pending()
      req(!is.null(p))
      fmt <- function(v) ifelse(is.na(v), 'empty', format(round(v), big.mark = ','))
      tagList(
        if (length(p$problems)) div(style = 'color:#b45309;font-size:12px;margin-bottom:6px;', lapply(p$problems, tags$div)),
        if (!is.null(p$map)) {
          n <- nrow(p$map)
          if (n == 0 && !isTRUE(p$scope_changed)) tags$p(style = 'font-size:13px;', 'No figures differ from what is saved now.')
          else div(style = 'font-size:12px;max-height:300px;overflow-y:auto;',
            if (isTRUE(p$scope_changed)) tags$p(sprintf('In-Scope Field U5: %s to %s', fmt(p$field_now), fmt(p$scope_field))),
            if (n) tags$table(class = 'table table-condensed', style = 'font-size:12px;',
              tags$thead(tags$tr(tags$th('Health area'), tags$th('Field Target U5'), tags$th('Field requested teams'))),
              tags$tbody(lapply(seq_len(n), function(i) tags$tr(tags$td(p$map$name[i]),
                tags$td(sprintf('%s to %s', fmt(p$old$target[i]), fmt(p$map$target[i]))),
                tags$td(sprintf('%s to %s', fmt(p$old$teams[i]), fmt(p$map$teams[i])))))))
          )
        }
      )
    })

    observeEvent(input$pop_template_save, {
      p <- pop_upload_pending()
      if (is.null(p) || is.null(p$map)) { showNotification('Choose a filled template first.', type = 'warning', duration = 4); return() }
      ok <- TRUE
      if (nrow(p$map)) {
        tt <- rv$team_targets %||% list()
        for (i in seq_len(nrow(p$map)))
          tt[[p$map$name[i]]] <- list(target_pop = p$map$target[i], requested_teams = as.integer(p$map$teams[i]))
        ok <- isTRUE(set_team_targets_fn(tt))
        if (ok) { rv$team_targets <- tt; recompute_population_table(rv$current_assignments) }
      }
      if (ok && isTRUE(p$scope_changed))
        ok <- isTRUE(set_scope_population_fn(p$scope_field, tryCatch(in_scope_worldpop(), error = function(e) NA_real_)))
      if (ok) { pop_upload_pending(NULL); removeModal() }
    }, ignoreInit = TRUE)

    observeEvent(input$edit_team_targets, {
      req(!isTRUE(in_vertex_mode()))
      .show_team_targets_modal(after_submit = FALSE)
    }, ignoreInit = TRUE)

    observeEvent(input$edit_scope_pop, {
      field <- .unwrap_num((scope_pop_r() %||% list())$scope_target_pop)
      wp    <- tryCatch(in_scope_worldpop(), error = function(e) NA_real_)
      showModal(modalDialog(
        title = 'In-Scope Field U5', size = 'm', easyClose = FALSE,
        footer = tagList(
          modalButton('Cancel'),
          actionButton(session$ns('scope_pop_save'), 'Save', class = 'btn btn-primary')
        ),
        div(
          style = 'font-size:13px;color:#475569;line-height:1.6;',
          tags$p('WorldPop U5 for this district\'s In Scope area: ', tags$strong(.fmt_pop(wp)), '.'),
          tags$p('Enter the field figure for children under 5 in this area if you have one -- for example ',
                 'from microplan enumeration. WorldPop is then scaled to match it, and health areas and ',
                 'teams show Scaled WorldPop U5. A Field Target U5 already entered for an individual health ',
                 'area or team still takes priority. Clear the box to go back to WorldPop U5.')
        ),
        numericInput(session$ns('scope_pop_edit_input'), 'In-Scope Field U5',
                     value = if (is.na(field)) NA else field, min = 0, step = 1, width = '100%')
      ))
    }, ignoreInit = TRUE)

    observeEvent(input$scope_pop_save, {
      req(!is.null(set_scope_population_fn))
      v <- suppressWarnings(as.numeric(input$scope_pop_edit_input))
      if (length(v) == 0) v <- NA_real_
      if (!is.na(v) && v <= 0) {
        showNotification('Enter a population above 0, or clear the box to use WorldPop.', type = 'warning', duration = 5)
        return()
      }
      wp <- tryCatch(in_scope_worldpop(), error = function(e) NA_real_)
      if (isTRUE(set_scope_population_fn(v, wp))) removeModal()
    }, ignoreInit = TRUE)

    # The scale can arrive after the grid was built (e.g. the saved
    # snapshot loads after the scene), so the table follows it.
    observeEvent(pop_scale_r(), {
      req(!is.null(rv$grid_sf), !is.null(rv$current_assignments))
      recompute_population_table(rv$current_assignments)
    }, ignoreInit = TRUE, ignoreNULL = FALSE)

    # Use globally loaded raster from global.R (avoids redundant loading)
    get_u5_worldpop <- function() u5_rast
    
    send_paint_message <- function(type, payload = list()) {
      session$sendCustomMessage(type, c(list(
        mapId              = map_mod$map_id,
        loadingOverlayId   = map_mod$loading_overlay_id,
        readyInputId       = map_mod$ready_input_id,
        assignmentsInputId = map_mod$assignments_input_id,
        undoCountInputId   = map_mod$undo_count_input_id
      ), payload))
    }
    
    recompute_population_table <- function(assignments) {
      req(!is.null(rv$grid_sf), length(assignments) == nrow(rv$grid_sf))
      req("u5_pop" %in% names(rv$grid_sf))
      
      current_names <- rv$dfa_names %||% all_dfa_names
      
      # Guard: reject assignments that contain names not in current_names.
      # This happens when a stale JS paint_request_assignments response arrives
      # from the previous scene after the new scene has already been loaded.
      # Bailing out silently keeps the pop table at its last valid state until
      # the next well-formed response arrives.
      known_assigned <- assignments[!is.na(assignments) & nzchar(assignments)]
      unknown        <- setdiff(unique(known_assigned), current_names)
      if (length(unknown) > 0) {
        cat(sprintf('[recompute_pop] skipped — %d unrecognised DFA name(s) in assignments: %s\n',
                    length(unknown), paste(unknown, collapse = ', ')))
        return(invisible(NULL))
      }
      
      # Scaled WorldPop U5 when the district has an In-Scope Field U5;
      # only the displayed/team-count figures change -- rv$grid_sf$u5_pop
      # itself stays raw WorldPop, which generation and the stored
      # dfa_worldpop_pop both use. The scale is taken from THIS painting,
      # the same rule as scope_pop_scale(): the In-Scope Field U5 is shared
      # over every cell except Unpopulated ones (Inaccessible keeps its
      # share), and Unpopulated cells get 0 -- so the rows add up to the
      # In-Scope Field U5 as the boundaries are edited.
      field_u5  <- .unwrap_num((scope_pop_r() %||% list())$scope_target_pop)
      populated <- !is.na(assignments) & nzchar(assignments) & assignments != 'Unpopulated'
      populated_wp <- sum(rv$grid_sf$u5_pop[populated], na.rm = TRUE)
      # Campaigns before POP_SHARE_FROM_CAMPAIGN keep the original
      # district-wide ratio (pop_scale_r()), Unpopulated included.
      share_populated <- pop_share_populated(tryCatch(campaign_id(), error = function(e) NULL))
      live_scale <- if (share_populated && !is.na(field_u5) && field_u5 >= 0 && populated_wp > 0)
        field_u5 / populated_wp else pop_scale_r()
      cell_pop <- .scaled_pop(rv$grid_sf$u5_pop, live_scale)
      if (share_populated && !is.na(live_scale)) cell_pop[!populated] <- 0
      # raw_worldpop is kept alongside, so the table and the targets modal
      # can show WorldPop U5 next to Scaled WorldPop U5.
      df <- data.frame(area_name = assignments, est_u5_pop = cell_pop,
                       raw_worldpop = rv$grid_sf$u5_pop, stringsAsFactors = FALSE) |>
        dplyr::filter(!is.na(area_name), nzchar(area_name)) |>
        dplyr::group_by(area_name) |>
        dplyr::summarise(est_u5_pop   = round(sum(est_u5_pop, na.rm = TRUE), 0),
                         raw_worldpop = round(sum(raw_worldpop, na.rm = TRUE), 0), .groups = "drop")
      missing_classes <- setdiff(current_names, df$area_name)
      if (length(missing_classes) > 0)
        df <- dplyr::bind_rows(df, data.frame(area_name = missing_classes, est_u5_pop = 0,
                                              raw_worldpop = 0, stringsAsFactors = FALSE))
      df <- df |>
        dplyr::mutate(area_name = factor(area_name, levels = current_names)) |>
        dplyr::arrange(area_name) |>
        dplyr::mutate(area_name = as.character(area_name))
      rv$pop_table <- dplyr::bind_rows(
        df,
        data.frame(area_name = "District Total",
                   est_u5_pop = round(sum(cell_pop, na.rm = TRUE), 0),
                   raw_worldpop = round(sum(rv$grid_sf$u5_pop, na.rm = TRUE), 0),
                   stringsAsFactors = FALSE)
      )
      invisible(NULL)
    }
    
    district_base <- reactive({
      req(isTRUE(district_ready()))
      # Use planning area (urban/rural/full) when provided
      pa <- tryCatch(planning_area_sf_r(), error = function(e) NULL)
      if (!is.null(pa) && nrow(pa) > 0) {
        # max_dim needs 3857 (metres); district_sf must be 4326 for JS canvas
        dsf_3857  <- sf::st_transform(pa, 3857)
        dsf_3857  <- safe_make_valid(dsf_3857)
        dsf_3857  <- tryCatch(sf::st_collection_extract(dsf_3857, 'POLYGON'), error = function(e) dsf_3857)
        max_dim_m <- calc_district_max_dim(dsf_3857)
        dsf_4326  <- sf::st_transform(dsf_3857, 4326)
        return(list(district_sf = dsf_4326, max_dim_m = max_dim_m,
                    brush_limits = calc_brush_limits(max_dim_m)))
      }
      req(zone(), region(), district())
      dsf <- districts_shp_for_campaign(campaign_id()) |>
        dplyr::filter(zone_name == zone(), region_name == region(), district_name == district()) |>
        dplyr::select(admin_id, district_name, region_id, region_name, zone_id, zone_name, geometry)
      req(nrow(dsf) >= 1)
      dsf <- dsf |>
        dplyr::summarise(
          admin_id = dplyr::first(admin_id), district_name = dplyr::first(district_name),
          region_id = dplyr::first(region_id), region_name = dplyr::first(region_name),
          zone_id = dplyr::first(zone_id), zone_name = dplyr::first(zone_name),
          geometry = sf::st_union(geometry), .groups = "drop"
        ) |> sf::st_as_sf()
      dsf <- safe_make_valid(dsf)
      dsf <- tryCatch(sf::st_collection_extract(dsf, 'POLYGON'), error = function(e) dsf)
      max_dim_m <- calc_district_max_dim(dsf)
      list(district_sf = dsf, max_dim_m = max_dim_m,
           brush_limits = calc_brush_limits(max_dim_m))
    })
    
    observeEvent(district_base(), {
      db <- district_base()
      rv$district_base_sf <- db$district_sf
      rv$brush_limits      <- db$brush_limits
      controls$set_brush_limits(db$brush_limits)
    }, ignoreInit = TRUE)
    
    # Clear saved areas immediately on district change so downstream tabs
    # (microplan) never render stale polygons from the previous district.
    # This fires regardless of which tab is currently visible.
    observeEvent(district(), {
      rv$saved_dfa_sf        <- NULL
      rv$current_assignments <- NULL
      rv$pop_table           <- NULL
      rv$smoothed_dfa_sf     <- NULL
      # The grid too: it belongs to the previous district. Left in place,
      # the restore observer below saw "a grid exists" and applied the new
      # district's saved boundaries onto the OLD district's grid -- and the
      # new district's own scene build then found nothing pending and
      # generated a fresh proposal in place of its saved boundaries.
      rv$grid_sf             <- NULL
      rv$grid_spec           <- NULL
      # A new district starts on the automatic grid; opening a version with
      # saved health areas (restore observer below, runs after this) fixes
      # it to that version's own grid.
      grid_fixed_rv(list(fixed = FALSE, spec = NULL))
      in_vertex_mode(FALSE)
      last_scene_key(NULL)   # force full reset next time health areas tab opens
    }, ignoreInit = TRUE)
    
    observeEvent(controls$brush_m(), {
      req(tab_active(), isTRUE(district_ready()))
      # Slider is in diameter; JS expects radius
      send_paint_message("paint_set_brush", list(value = controls$brush_m() / 2))
    }, ignoreInit = TRUE)
    observeEvent(controls$boundary_only(), {
      req(tab_active(), isTRUE(district_ready()))
      send_paint_message("paint_set_boundary_only", list(value = controls$boundary_only()))
    }, ignoreInit = TRUE)
    observeEvent(controls$show_pop_raster(), {
      req(tab_active(), isTRUE(district_ready()))
      if (isTRUE(controls$show_pop_raster()) && is.null(rv$pop_overlay_sf) && !is.null(rv$district_sf)) {
        rv$pop_overlay_sf <- tryCatch(
          make_population_overlay_sf(district_sf = rv$district_sf, u5_rast = get_u5_worldpop()),
          error = function(e) NULL)
      }
      geojson <- if (!is.null(rv$pop_overlay_sf)) as_geojson_text(rv$pop_overlay_sf) else NULL
      send_paint_message("paint_toggle_population",
                         list(show = controls$show_pop_raster(), geojson = geojson))
    }, ignoreInit = TRUE)
    observeEvent(controls$show_friction_raster(), {
      req(tab_active(), isTRUE(district_ready()))
      if (isTRUE(controls$show_friction_raster()) && is.null(rv$friction_overlay_sf) &&
          !is.null(rv$friction_path) && file.exists(rv$friction_path)) {
        rv$friction_overlay_sf <- tryCatch(
          make_friction_overlay_sf(district_sf = rv$district_sf,
                                   friction_rast = terra::rast(rv$friction_path)),
          error = function(e) NULL)
      }
      geojson <- if (!is.null(rv$friction_overlay_sf)) as_geojson_text(rv$friction_overlay_sf) else NULL
      send_paint_message("paint_toggle_friction",
                         list(show = controls$show_friction_raster(), geojson = geojson))
    }, ignoreInit = TRUE)
    
    facility_seed_sf <- reactive({
      if (is.null(facility_data)) return(NULL)
      df <- facility_data(); if (is.null(df) || nrow(df) == 0) return(NULL)
      keep <- rep(TRUE, nrow(df))
      if ("polio_sia_coordination_site" %in% names(df))
        keep <- keep & as.character(df$polio_sia_coordination_site) == "Yes"
      if ("operational" %in% names(df))
        keep <- keep & as.character(df$operational) == "Operational"
      df <- df[keep, , drop = FALSE]; if (nrow(df) == 0) return(NULL)
      req(all(c("lon", "lat") %in% names(df)))
      sf::st_as_sf(df, coords = c("lon", "lat"), crs = 4326, remove = FALSE)
    })
    
    # Full district sf — always the complete district polygon from districts_shp,
    # used for friction path lookup regardless of planning unit.
    full_district_sf_r <- reactive({
      req(district_ready(), zone(), region(), district())
      dsf <- districts_shp_for_campaign(campaign_id()) |>
        dplyr::filter(zone_name == zone(), region_name == region(),
                      district_name == district()) |>
        dplyr::summarise(
          admin_id = dplyr::first(admin_id), district_name = dplyr::first(district_name),
          region_id = dplyr::first(region_id), region_name = dplyr::first(region_name),
          zone_id = dplyr::first(zone_id), zone_name = dplyr::first(zone_name),
          geometry = sf::st_union(geometry), .groups = "drop"
        ) |> sf::st_as_sf() |> safe_make_valid()
      dsf
    })
    
    # Subdivision boundary lines -- drawn on the map (subdivisionGeojson).
    subdivision_boundary_lines_r <- reactive({
      subs <- tryCatch(subdivisions_r(), error = function(e) NULL)
      subdivisions_to_boundary_lines(subs)
    })
    
    # Soft barrier lines for health area GENERATION only (penalty = 0.99 raw
    # friction on any step that CROSSES a line): subdivision boundaries plus
    # the district's primary roads and primary rivers, so health-area
    # boundaries tend to follow them rather than cut across them. Kept
    # separate from the displayed layer above, so roads/rivers aren't drawn
    # as if they were subdivision boundaries.
    generation_barrier_lines_r <- reactive({
      roads_rivers <- tryCatch(primary_lines_for_area(full_district_sf_r()), error = function(e) NULL)
      combine_line_layers(subdivision_boundary_lines_r(), roads_rivers)
    })
    
    # The Jubba or Shabelle inside the district, or NULL (helpers/rivers.R)
    river_r <- reactive(tryCatch(river_for(district_base()$district_sf), error = function(e) NULL))
    observe({ req(tab_active()); controls$has_river(!is.null(river_r())) })

    # (Named so the grid button below can build a variable-grid spec on the
    # same coarse cells the standard grid uses.)
    ha_grid_n <- reactive({
        req(district_base())
        max_dim  <- district_base()$max_dim_m
        # Target grid_n of 160 (~25k cells for a square-ish district) as
        # the reference, but the resulting cellsize is clamped to
        # [100m, 500m] regardless of what that reference would otherwise
        # produce -- a small district naturally lands near the 100m
        # floor (plenty of headroom to go fine without an excessive cell
        # count), a large one caps at the 500m ceiling (demo-confirmed
        # workable even for Hobyo, 21,265 km2; below 100m never
        # completed at real district scale). This replaces both the old
        # unbounded-above formula (which produced overly coarse grids
        # for large districts like Kismayo/Hobyo even in dense urban
        # cores) and a flat 500m constant (which wasted the 100-500m
        # headroom available for smaller districts).
        target_cellsize <- max_dim / 160
        cellsize        <- max(100, min(500, target_cellsize))
        max(10L, as.integer(round(max_dim / cellsize)))
    })

    # Finer grid in towns for NEW health areas (helpers/variable_grid.R):
    # WorldPop U5 density + close-together coordination sites decide which
    # standard cells are split. NULL (standard grid) if nothing qualifies or
    # it fails -- generation then goes ahead exactly as before.
    auto_grid_spec <- reactive({
      req(district_base())
      tryCatch(make_grid_spec(district_sf = district_base()$district_sf, grid_n = ha_grid_n(),
                              u5_rast = u5_rast, sites_sf = facility_seed_sf()),
               error = function(e) { cat('[variable_grid] spec failed, standard grid:', conditionMessage(e), '\n'); NULL })
    })

    # ── How the starting map is drawn (helpers/track_drawing.R) ──────────────
    # 'travel' (travel and population) or 'c<campaign_id>' (where that campaign's
    # teams went): offered when this version took its scope and coordination
    # sites from that campaign, and the way a draft started from its tracks is
    # first drawn. After that it changes only with Draw Again.
    draw_rv <- reactiveVal(list(method = 'travel', id = 0L))
    track_source <- reactive({ req(district()); db_version_track_source(pool, version_id_r()) })
    tracks_r <- reactive({
      if (identical(draw_rv()$method, 'travel')) return(NULL)
      src <- track_source(); if (is.null(src)) return(NULL)
      t <- db_get_tracks(pool, src$campaign_id, src$district_name); if (!is.null(t)) t$area <- t$health_area
      t
    })
    observeEvent(district(), { draw_rv(list(method = 'travel', id = 0L)); rv$from_tracks <- NULL }, ignoreInit = TRUE, priority = 10)
    observe({
      req(tab_active())
      src <- track_source()   # no earlier campaign: Reset already draws it again
      if (is.null(src)) controls$set_starting_map(NULL) else controls$set_starting_map(src, draw_rv()$method, !is.null(rv$from_tracks))
    })
    observeEvent(controls$draw_again_click(), {
      req(tab_active(), isTRUE(district_ready()), !is.null(rv$grid_sf))
      if (isTRUE(in_vertex_mode())) { showNotification('Click Back to Painting first.', type = 'message', duration = 4); return() }
      showModal(modalDialog(title = 'Draw the health areas again?',
        sprintf('This replaces the map on screen with a new one, drawn from %s. Your changes since the last Submit are lost. Nothing in the database changes until you submit.',
                if (identical(controls$draw_method(), 'travel')) 'travel and population' else sprintf('where teams went in %s', track_source()$label)),
        footer = tagList(modalButton('Cancel'), actionButton(session$ns('draw_again_ok'), 'Draw Again', class = 'btn-primary'))))
    }, ignoreInit = TRUE)
    observeEvent(input$draw_again_ok, {
      removeModal(); pending_restore(NULL)
      draw_rv(list(method = controls$draw_method(), id = draw_rv()$id + 1L))
    })
    # Comparison layers
    previous_areas <- reactive({
      src <- track_source(); if (is.null(src)) return(NULL)
      v <- db_get_version_by_id(pool, src$version_id)$snap; v$smoothed_dfa_sf %||% v$saved_dfa_sf
    })
    observe({
      req(tab_active(), isTRUE(scene_load_confirmed()))
      prev <- if (controls$show_prev()) previous_areas()
      fill <- if (controls$show_filled() && !is.null(rv$from_tracks)) filled_places(isolate(rv$grid_sf), rv$from_tracks)
      send_paint_message('paint_set_reference', list(previous = if (!is.null(prev)) as_geojson_text(prev), filled = if (!is.null(fill)) as_geojson_text(fill)))
    })

    initial_scene <- initialHealthAreaGenerationServer(
      "initial_scene",
      district_sf                  = reactive({ req(district_base()); district_base()$district_sf }),
      friction_district_sf         = full_district_sf_r,
      friction_dir                 = reactive(friction_dir_for_campaign(campaign_id())),
      grid_n                       = ha_grid_n,
      grid_spec                    = grid_spec_rv,
      n_dfa                        = n_start_dfas,
      seed                         = reactive({ req(district()); sum(utf8ToInt(district())) }),
      facility_seed_sf             = facility_seed_sf,
      facility_name_col            = "facility_name",
      subdivision_lines_sf         = generation_barrier_lines_r,
      river                        = reactive(if (isTRUE(isolate(controls$one_bank()))) river_r()),
      subdivision_boundary_penalty = 0.99,
      u5_rast                      = u5_rast,
      tracks                       = tracks_r
    )
    
    # Deferred: only computes when health area tab is active
    selected_scene <- reactive({
      req(isTRUE(tab_active()))
      req(isTRUE(district_ready())); req(zone(), region(), district())
      sc      <- initial_scene$scene()
      seed_df <- initial_scene$seed_points_df()
      
      dynamic_dfa_names <- if (!is.null(seed_df) && nrow(seed_df) > 0 && "dfa_name" %in% names(seed_df)) {
        normalize_dfa_names(c(as.character(seed_df$dfa_name), extra_dfa_names))
      } else {
        normalize_dfa_names(c(unique(sc$initial_assignments), extra_dfa_names))
      }
      
      pop_overlay_sf <- NULL
      if (isTRUE(isolate(controls$show_pop_raster()))) {
        pop_overlay_sf <- tryCatch(
          make_population_overlay_sf(district_sf = sc$district_sf, u5_rast = get_u5_worldpop()),
          error = function(e) NULL)
      }
      friction_overlay_sf <- NULL
      if (isTRUE(isolate(controls$show_friction_raster())) &&
          !is.null(sc$friction_path) && file.exists(sc$friction_path)) {
        friction_overlay_sf <- tryCatch(
          make_friction_overlay_sf(district_sf = sc$district_sf,
                                   friction_rast = terra::rast(sc$friction_path)),
          error = function(e) NULL)
      }
      list(district_sf = sc$district_sf, grid_sf = sc$grid_sf,
           initial_assignments = sc$initial_assignments,
           cumulative_cost = sc$cumulative_cost,
           neighbors_list = sc$neighbors_list, edge_list = sc$edge_list,
           pop_overlay_sf = pop_overlay_sf, friction_overlay_sf = friction_overlay_sf,
           friction_path = sc$friction_path, max_dim_m = sc$max_dim_m,
           seed_points = sc$seed_points_list, dfa_names = dynamic_dfa_names,
           grid_spec = sc$grid_spec, draw = draw_rv(),
           from_tracks = sc$from_tracks, clear_share = sc$clear_share, unlinked = sc$unlinked)
    })

    # Short signature of a grid spec for the scene key: a different grid is
    # a different scene (its cells -- and so every saved assignment --
    # differ), the same as a different district or different sites.
    .grid_sig <- grid_spec_sig   # helpers/variable_grid.R
    
    scene_ever_sent <- reactiveVal(FALSE)
    # Separate from scene_ever_sent (which only tracks "has ANY scene
    # ever been sent, ever" -- once TRUE, stays TRUE forever). This one
    # tracks whether the MOST RECENT send has actually been confirmed
    # loaded by the JS side yet -- reset to FALSE right when a new send
    # goes out, only set back to TRUE by the map_ready() observer below,
    # which is the JS side's own confirmation that loadScene() finished.
    # Needed because send_current_scene() sending a message is not the
    # same moment as the browser finishing loadScene() -- rebuilding the
    # entire grid layer takes real, measurable time (confirmed directly
    # in earlier testing) -- and vertex-mode boundary tracing reads
    # client-side state (this.assignments/this.cellLayers) that isn't
    # trustworthy until that's actually finished.
    scene_load_confirmed <- reactiveVal(FALSE)
    
    send_current_scene <- function(dfa_colors_override = NULL) {
      req(tab_active())
      req(!is.null(rv$district_sf), !is.null(rv$grid_sf), !is.null(rv$current_assignments))
      scene_ever_sent(TRUE)
      scene_load_confirmed(FALSE)
      outline_current <- editor$scene_start()

      init_named       <- setNames(as.list(rv$current_assignments), as.character(rv$grid_sf$cell_id))
      pop_geojson      <- if (!is.null(rv$pop_overlay_sf) && nrow(rv$pop_overlay_sf) > 0)
        as_geojson_text(rv$pop_overlay_sf) else NULL
      friction_geojson <- if (!is.null(rv$friction_overlay_sf) && nrow(rv$friction_overlay_sf) > 0)
        as_geojson_text(rv$friction_overlay_sf) else NULL
      saved_sf <- rv$saved_dfa_sf
      if (is.null(saved_sf))
        saved_sf <- build_saved_dfa_sf(grid_sf = rv$grid_sf,
                                       assignments = rv$current_assignments,
                                       district_sf = rv$district_sf)
      # Guarded before being turned into GeoJSON below (savedGeojson) --
      # this is the INITIAL scene-load path (send_current_scene(), called
      # whenever this tab/district loads, not just on a vertex edit), so
      # an unconditional as_geojson_text(saved_sf) here was a more
      # serious version of the same bug already confirmed elsewhere: a
      # null or empty saved_sf would crash jsonlite::toJSON() on every
      # load of this tab, not just one save action.
      saved_geojson_text <- if (!is.null(saved_sf) && nrow(saved_sf) > 0) as_geojson_text(saved_sf) else NULL
      facility_pts <- list()
      fac_df <- tryCatch(all_facilities_r(), error = function(e) NULL)
      if (!is.null(fac_df) && nrow(fac_df) > 0) {
        non_sia <- fac_df[!is.na(fac_df$polio_sia_coordination_site) &
                            fac_df$polio_sia_coordination_site != 'Yes', , drop = FALSE]
        if (nrow(non_sia) > 0)
          facility_pts <- lapply(seq_len(nrow(non_sia)), function(i)
            list(lat = non_sia$lat[i], lon = non_sia$lon[i], name = non_sia$facility_name[i]))
      }
      landmark_pts <- list()
      lm_df <- tryCatch(landmarks_r(), error = function(e) NULL)
      if (!is.null(lm_df) && nrow(lm_df) > 0)
        landmark_pts <- lapply(seq_len(nrow(lm_df)), function(i)
          list(lat = lm_df$lat[i], lon = lm_df$lon[i], name = lm_df$landmark_name[i]))
      # Subdivision boundaries — subdivisions_r() already returns NULL for
      # rural planning units, so subdivision_boundary_lines_r() will be NULL too.
      subdiv_geojson <- tryCatch({
        bl <- subdivision_boundary_lines_r()
        if (!is.null(bl) && nrow(bl) > 0) as_geojson_text(bl) else NULL
      }, error = function(e) NULL)
      
      settlement_extents_geojson <- tryCatch({
        se <- settlement_extents_r()
        if (!is.null(se) && nrow(se) > 0) as_geojson_text(se) else NULL
      }, error = function(e) NULL)
      
      idp_pts <- tryCatch(idp_sf_to_points_list(idp_sf_r()), error = function(e) list())
      cat(sprintf('[idp_debug][HA] idp_sf_r() is.null=%s nrow=%s -> idp_pts length=%d\n',
                  is.null(idp_sf_r()), if (is.null(idp_sf_r())) 'NA' else nrow(idp_sf_r()), length(idp_pts)))
      
      send_paint_message("show_loading")
      scene_payload <- list(
        districtGeojson      = as_geojson_text(rv$district_sf),
        gridGeojson          = as_geojson_text(rv$grid_sf),
        popGeojson           = pop_geojson,
        frictionGeojson      = friction_geojson,
        subdivisionGeojson   = subdiv_geojson,
        settlementExtentsGeojson = settlement_extents_geojson,
        showPop              = isolate(controls$show_pop_raster()),
        showFriction         = isolate(controls$show_friction_raster()),
        initialAssignments   = init_named,
        dfaColors            = as.list(dfa_colors_override %||% current_fill_colors()),
        activeDfa            = active_dfa_rv(),
        neighbors            = rv$neighbors_list,
        edgeCells            = rv$edge_list,
        brushSize            = controls$brush_m() / 2,  # diameter -> radius for JS
        boundaryOnly         = controls$boundary_only(),
        seedPoints           = .seed_points_labelled(),
        facilityPoints       = facility_pts,
        landmarkPoints       = landmark_pts,
        idpPoints            = idp_pts,
        savedGeojson         = saved_geojson_text,
        # Lets the map show refined boundaries as-is (grid cells hidden)
        # until something is painted -- see refinedEpoch in paint-app.js.
        savedRefined         = outline_current,
        savedOlder           = !outline_current && !is.null(rv$saved_dfa_sf)
      )
      # [json_debug] Finds which part of the scene can't be serialised
      # before sending, so a failure names the culprit instead of only
      # failing inside session$sendCustomMessage().
      for (nm in names(scene_payload)) {
        tryCatch(invisible(shiny:::toJSON(list(x = scene_payload[[nm]]))),   # Shiny's own serializer, same options as sendCustomMessage
                 error = function(e) {
                   cat(sprintf('[json_debug] paint_load_scene element "%s" FAILS: %s\n', nm, conditionMessage(e)))
                   cat('[json_debug] structure:\n'); utils::str(scene_payload[[nm]], max.level = 2, list.len = 15)
                 })
      }
      send_paint_message("paint_load_scene", scene_payload)
    }
    
    # Seed markers are labelled with the facility name they were seeded
    # from, which is the area's name until the area is renamed. A seed
    # whose name is no longer an area takes the name of the area its grid
    # cell is assigned to instead, so the map label follows renames --
    # including ones made in another session, before this one loaded.
    .seed_points_labelled <- function() {
      sp <- rv$seed_points; asg <- rv$current_assignments
      if (length(sp) == 0 || is.null(rv$grid_sf) || length(asg) != nrow(rv$grid_sf)) return(sp)
      stale <- which(!vapply(sp, function(p) (p$dfa_name %||% '') %in% rv$dfa_names, logical(1)))
      if (length(stale) == 0) return(sp)
      tryCatch({
        pts <- sf::st_as_sf(data.frame(lon = vapply(sp[stale], function(p) as.numeric(p$lon %||% NA), numeric(1)),
                                       lat = vapply(sp[stale], function(p) as.numeric(p$lat %||% NA), numeric(1))),
                            coords = c('lon', 'lat'), crs = 4326)
        hit <- sf::st_intersects(sf::st_transform(pts, sf::st_crs(rv$grid_sf)), rv$grid_sf)
        for (k in seq_along(stale)) {
          nm <- if (length(hit[[k]]) > 0) asg[hit[[k]][1]] else NA_character_
          if (!is.na(nm) && nzchar(nm) && !nm %in% extra_dfa_names) sp[[stale[k]]]$dfa_name <- nm
        }
        sp
      }, error = function(e) sp)
    }

    # Spatially re-derives cell assignments from the SAVED BOUNDARY
    # POLYGONS (smoothed_dfa_sf preferred, else saved_dfa_sf) rather than
    # from the saved cell-by-cell assignments array -- used specifically
    # when that array's length doesn't match the CURRENT grid's cell
    # count, meaning this version was saved against a grid built at a
    # different resolution (e.g. before this session's own grid_n
    # formula changed) and its assignments are keyed to cell positions
    # that no longer correspond to the same cells at all. Polygons are
    # real geographic boundaries, independent of grid resolution, so
    # re-testing which of the NEW grid's cells fall inside each saved
    # polygon correctly re-applies the saved boundaries regardless of
    # how the grid itself was rebuilt.
    .spatial_remap_assignments <- function(snap, grid_sf) {
      poly_sf <- snap$smoothed_dfa_sf
      if (is.null(poly_sf) || nrow(poly_sf) == 0) poly_sf <- snap$saved_dfa_sf
      if (is.null(poly_sf) || nrow(poly_sf) == 0) return(NULL)
      area_col <- if ('dfa_name' %in% names(poly_sf)) 'dfa_name' else names(poly_sf)[1]
      
      tryCatch({
        poly_valid <- safe_make_valid(sf::st_transform(poly_sf, 4326))
        centroids  <- sf::st_centroid(sf::st_transform(grid_sf, sf::st_crs(poly_valid)))
        joined     <- sf::st_join(centroids, poly_valid[area_col], join = sf::st_intersects, left = TRUE)
        # st_join duplicates a row for every polygon it matches -- health
        # areas shouldn't overlap, but smoothing/vertex-editing artifacts
        # could produce a sliver of overlap; a row-count mismatch here
        # means the result no longer lines up positionally with grid_sf
        # at all, so treat it as a failure rather than risk silently
        # misaligned data (the same class of bug this whole function
        # exists to fix).
        if (nrow(joined) != nrow(centroids)) return(NULL)
        out        <- as.character(sf::st_drop_geometry(joined)[[area_col]])
        # Cells outside every saved polygon (edge slivers introduced by
        # the new, differently-sized grid not lining up exactly with the
        # old boundary lines) fall back to whatever the fresh proposal
        # assigned there, rather than a hardcoded guess.
        missing <- is.na(out)
        if (any(missing)) out[missing] <- rv$initial_assignments[missing]
        out
      }, error = function(e) NULL)
    }
    
    .apply_restore <- function(snap) {
      rv$from_tracks <- NULL   # a saved map: how it was first drawn isn't stored
      restore_just_applied(TRUE)
      if (!is.null(snap$dfa_names)) rv$dfa_names <- snap$dfa_names
      # This was the actual cause of a real reported bug: field targets
      # entered on a PREVIOUS session (or even earlier in this same
      # session, before a restore) never reappeared anywhere -- Team
      # Area Mapping's planning modal would show "Field target: –" even
      # when a real value was stored in the database, because rv$
      # team_targets started at list() and nothing in the normal
      # district-open/restore path (this function) ever loaded it from
      # snap$team_targets.
      if (!is.null(snap$team_targets)) rv$team_targets <- .unwrap_team_targets(snap$team_targets)
      n_grid <- nrow(rv$grid_sf)
      ca <- snap$current_assignments
      
      if (!is.null(ca) && length(ca) > 0 && is.list(ca)) {
        # Named-list form: keyed by cell_id, not position, so remapping
        # by name is inherently resolution-safe already (any cell_id not
        # present in the saved list -- e.g. a genuinely new cell from a
        # finer regenerated grid -- falls back to the fresh proposal for
        # just that cell, not the whole assignment).
        cell_ids <- as.character(rv$grid_sf$cell_id)
        ca <- vapply(cell_ids, function(id) {
          val <- ca[[id]]
          if (is.null(val)) rv$initial_assignments[as.integer(id)] else as.character(val)
        }, character(1))
        rv$current_assignments <- as.character(ca)
      } else if (!is.null(ca) && length(ca) > 0 && length(ca) == n_grid) {
        rv$current_assignments <- as.character(ca)
      } else if (!is.null(ca) && length(ca) > 0) {
        # Plain vector, but its length doesn't match the current grid --
        # confirmed as a real,
        # severe bug: this version was saved against a grid built at a
        # different resolution, so applying this vector positionally
        # would silently assign every cell some area, just the WRONG
        # one for its actual position -- exactly what produced a
        # bungled vertex trace with zero undefined/null assignments.
        remapped <- .spatial_remap_assignments(snap, rv$grid_sf)
        if (!is.null(remapped)) {
          rv$current_assignments <- remapped
          showNotification(
            'This district\'s saved boundaries were built at a different grid resolution -- re-applied to the current grid from the saved boundary shapes.',
            type = 'message', duration = 6)
        } else {
          rv$current_assignments <- rv$initial_assignments
          showNotification(
            'Could not re-apply this district\'s saved boundaries to the current grid resolution -- showing a fresh proposal instead.',
            type = 'warning', duration = 8)
        }
      } else {
        # current_assignments not stored (older submission) — use initial grid state
        rv$current_assignments <- rv$initial_assignments
      }
      if (!is.null(snap$saved_dfa_sf)) {
        # Prefer the stored presentation geometry (what was actually
        # refined and submitted), falling back to the raw saved shapes.
        rv$saved_dfa_sf    <- snap$smoothed_dfa_sf %||% snap$saved_dfa_sf
        rv$smoothed_dfa_sf <- rv$saved_dfa_sf
      }
      editor$opened()
      recompute_population_table(rv$current_assignments)
      if (isTRUE(tab_active())) send_current_scene()
      showNotification('Health area state restored.', type = 'message', duration = 2)
      # Clear immediately — the guard branch in observeEvent(selected_scene()) was
      # designed to fire on a second scene computation during restore, but that firing
      # never occurs in practice (submitted_facilities is set before selected_scene
      # ever runs). Leaving this TRUE permanently blocks all future user-driven
      # regenerations (e.g. submitting new SIA sites).
      restore_just_applied(FALSE)
    }
    
    observeEvent(selected_scene(), {
      sc <- selected_scene()
      
      if (isTRUE(restore_just_applied())) {
        restore_just_applied(FALSE)
        rv$neighbors_list      <- sc$neighbors_list
        rv$edge_list           <- sc$edge_list
        rv$pop_overlay_sf      <- sc$pop_overlay_sf
        rv$friction_overlay_sf <- sc$friction_overlay_sf
        rv$friction_path       <- sc$friction_path
        rv$max_dim_m           <- sc$max_dim_m
        rv$seed_points         <- sc$seed_points
        recompute_population_table(rv$current_assignments)
        if (tab_active()) send_current_scene()
        return()
      }
      
      # Build a key that identifies what DATA drives this scene.
      # It changes when the district or SIA seed locations change, but NOT
      # when the user simply switches tabs (tab_active() flip).
      seed_key <- if (!is.null(sc$seed_points) && length(sc$seed_points) > 0) {
        paste(sort(vapply(sc$seed_points, function(p)
          paste0(round(p$lon %||% 0, 5), ',', round(p$lat %||% 0, 5)),
          character(1)
        )), collapse = '|')
      } else ''
      new_key      <- paste0(isolate(district()), '|', seed_key, '|', .grid_sig(sc$grid_spec), '|', sc$draw$id)
      scene_is_new <- !identical(last_scene_key(), new_key)
      last_scene_key(new_key)
      
      # Always refresh spatial/structural data (cheap; needed by send_current_scene).
      # Names only for a genuinely new scene, though: sc$dfa_names comes
      # from the seed points (facility names), and for the same scene the
      # current names may differ -- restored from a version, or renamed --
      # so resetting them here on every tab revisit would orphan every
      # cell's assignment (and make every later capture look stale). A
      # pending restore (another version opened) starts from the seed
      # names too; .apply_restore() then applies that version's own.
      if (scene_is_new || !is.null(pending_restore())) rv$dfa_names <- sc$dfa_names
      rv$district_sf         <- sc$district_sf
      rv$grid_sf             <- sc$grid_sf
      rv$grid_spec           <- sc$grid_spec
      controls$set_grid_mode(sc$grid_spec)
      rv$initial_assignments <- sc$initial_assignments
      rv$neighbors_list      <- sc$neighbors_list
      rv$edge_list           <- sc$edge_list
      rv$pop_overlay_sf      <- sc$pop_overlay_sf
      rv$friction_overlay_sf <- sc$friction_overlay_sf
      rv$friction_path       <- sc$friction_path
      rv$max_dim_m           <- sc$max_dim_m
      rv$seed_points         <- sc$seed_points
      
      if (!active_dfa_rv() %in% rv$dfa_names) active_dfa_rv(rv$dfa_names[[1]])
      if (!"u5_pop" %in% names(rv$grid_sf) || all(rv$grid_sf$u5_pop == 0, na.rm = TRUE))
        rv$grid_sf$u5_pop <- calculate_grid_cell_population(rv$grid_sf, get_u5_worldpop())
      
      snap <- pending_restore()
      if (!is.null(snap)) {
        pending_restore(NULL)
        .apply_restore(snap)
      } else if (scene_is_new) {
        # Genuinely new scene (different district or different SIA sites) —
        # full reset. Send an empty (all-unassigned, renders neutral gray)
        # scene immediately so the map/loading state resolves right away,
        # then animate the reveal wave by wave via wave_timer above,
        # ordered by cumulative_cost -- rv$current_assignments only gets
        # set to the real, full result once that animation completes
        # (inside the wave_timer observer), keeping this reactive's own
        # notion of "current state" honest throughout the animation
        # rather than claiming completion early.
        had_areas              <- !is.null(rv$saved_dfa_sf)
        rv$from_tracks         <- sc$from_tracks
        if (!identical(sc$draw$method, 'travel')) {
          if (is.null(sc$from_tracks)) showNotification('The team tracks could not be used. This map is drawn from travel and population.', type = 'warning', duration = 10)
          for (msg in track_draw_note(sc$clear_share, sc$unlinked)) showNotification(msg, type = 'warning', duration = 15)
        }
        rv$current_assignments <- rep(NA_character_, length(sc$initial_assignments))
        rv$saved_dfa_sf        <- NULL
        rv$smoothed_dfa_sf     <- NULL
        editor$opened()
        rv$pop_table           <- NULL
        recompute_population_table(sc$initial_assignments)
        if (tab_active()) {
          # Distinct per-area colors baked directly into the initial scene
          # message itself, rather than a separate paint_set_colors call
          # sent right after -- eliminates any dependency on message
          # ordering/timing between the two for the animation's colors to
          # actually take effect.
          scene_claimed_this_tab_switch(TRUE)
          send_current_scene(dfa_colors_override = animation_fill_colors(rv$dfa_names))
          start_wave_reveal(rv$grid_sf$cell_id, sc$cumulative_cost, sc$initial_assignments)
          wave_final(sc$initial_assignments)
        } else {
          rv$current_assignments <- sc$initial_assignments
        }
        if (had_areas) areas_regenerated_counter(areas_regenerated_counter() + 1L)
      } else {
        # Same scene — tab just became visible again; restore painted state as-is.
        # observeEvent(active_tab()) handles the re-send, so just ensure pop table is current.
        recompute_population_table(rv$current_assignments %||% sc$initial_assignments)
      }
    }, ignoreInit = FALSE)
    
    observeEvent(restore_r(), {
      snap <- restore_r()
      if (is.null(snap)) return()
      # The version's own paint grid (NULL = standard). When it differs from
      # the grid on the map, the saved cells belong to a grid that isn't
      # built yet: drop the current grid and wait for the scene to rebuild
      # on the version's grid -- observeEvent(selected_scene()) then applies
      # the pending restore. Same grid (every standard-grid version opened
      # over a standard grid): unchanged, as before.
      has_cells <- !is.null(snap$current_assignments) && length(snap$current_assignments) > 0
      if (!has_cells) {
        # No saved health areas: new ones get the automatic grid.
        grid_fixed_rv(list(fixed = FALSE, spec = NULL))
        # Started from an earlier campaign's tracks: drawn from them. The new
        # id makes sure this version gets its own map, also when the same
        # district was open before.
        src <- track_source()
        draw_rv(list(method = if (isTRUE(src$direct)) src$method else 'travel', id = draw_rv()$id + 1L))
        return()
      }
      want_spec <- snap$paint_grid_spec
      grid_fixed_rv(list(fixed = TRUE, spec = want_spec))   # no-op when unchanged
      if (!is.null(rv$grid_sf) && !identical(.grid_sig(want_spec), .grid_sig(rv$grid_spec)))
        rv$grid_sf <- NULL
      if (has_cells) {
        if (!is.null(rv$grid_sf)) .apply_restore(snap)
        else pending_restore(snap)
      }
      # priority = -1: when a district is opened, the district-change
      # reset above fires in the same flush and must run first (it clears
      # the previous district's grid, so this waits for the new one).
    }, ignoreNULL = TRUE, ignoreInit = TRUE, priority = -1)

    observeEvent(active_tab(), {
      if (isTRUE(scene_claimed_this_tab_switch())) {
        scene_claimed_this_tab_switch(FALSE)
        return()
      }
      if (tab_active() && isTRUE(district_ready()) && !is.null(rv$grid_sf))
        send_current_scene()
    }, ignoreInit = TRUE)
    
    # readyInputId (map_ready()) fires from INSIDE paint-app.js's own
    # loadScene() every time a scene finishes loading -- not just once,
    # at true initial map creation -- so calling send_current_scene()
    # here unconditionally would ping-pong forever (scene loads -> JS
    # signals ready -> this resends the scene -> JS reloads and signals
    # ready again -> ...). Gated on scene_ever_sent() specifically to
    # avoid that: this only ever catches up a scene that never
    # successfully sent in the first place (e.g. paint_load_scene
    # arriving before the map container existed, on a fast direct-from-
    # intro navigation), and does nothing on every subsequent, ordinary
    # "scene finished loading" signal.
    observeEvent(map_mod$map_ready(), {
      if (tab_active()) send_paint_message("hide_loading")
      scene_load_confirmed(TRUE)
      if (tab_active() && isTRUE(district_ready()) && !is.null(rv$grid_sf) && !isTRUE(scene_ever_sent()))
        send_current_scene()
      else if (tab_active()) editor$scene_loaded()
    }, ignoreInit = TRUE)
    
    # Catch-up for settlement_extents_r()/idp_sf_r() arriving AFTER the
    # initial scene already sent -- each is its own independent ArcGIS
    # fetch in server.R (settlement_extents_rv / idp_context_rv), with
    # no guaranteed ordering against this tab's own grid-build. Gated
    # on scene_ever_sent() -- if the scene hasn't sent yet, the
    # upcoming send_current_scene() call will already pick up whatever
    # these currently resolve to, so no separate update is needed. A
    # LIGHTWEIGHT context-layer-only message, not a full resend (which
    # would reset in-progress paint state) -- see paint-app.js's
    # updateContextLayers for the JS side.
    observeEvent(list(settlement_extents_r(), idp_sf_r()), {
      req(isTRUE(scene_ever_sent()), tab_active())
      settlement_extents_geojson <- tryCatch({
        se <- settlement_extents_r()
        if (!is.null(se) && nrow(se) > 0) as_geojson_text(se) else NULL
      }, error = function(e) NULL)
      idp_pts <- tryCatch(idp_sf_to_points_list(idp_sf_r()), error = function(e) list())
      cat(sprintf('[idp_debug][HA] idp_sf_r() is.null=%s nrow=%s -> idp_pts length=%d\n',
                  is.null(idp_sf_r()), if (is.null(idp_sf_r())) 'NA' else nrow(idp_sf_r()), length(idp_pts)))
      send_paint_message("paint_update_context_layers", list(
        settlementExtentsGeojson = settlement_extents_geojson,
        idpPoints                = idp_pts
      ))
    }, ignoreInit = TRUE, ignoreNULL = FALSE)
    
    # Enable/disable the paint-step Undo button based on stack depth --
    # same pattern as mod_team_area_tab.R's identical wiring. Harmless if
    # the button isn't currently in the DOM (refining mode hides it via
    # paint_step_ui) -- shinyjs::toggleState on a missing element is a
    # no-op, not an error.
    observeEvent(map_mod$undo_count(), {
      shinyjs::toggleState(session$ns('controls-paint_undo_btn'),
                           condition = isTRUE(map_mod$undo_count() > 0))
    }, ignoreInit = TRUE, ignoreNULL = FALSE)
    
    # Same for the refine-step Undo button. This was the missing half of
    # the refine undo wiring -- without it, the button is always
    # clickable even with an empty stack, so clicking it with nothing to
    # undo does nothing, with no visual indication of why (reads exactly
    # like "the button doesn't work").
    observeEvent(map_mod$vertex_undo_count(), {
      shinyjs::toggleState(session$ns('controls-refine_undo_btn'),
                           condition = isTRUE(map_mod$vertex_undo_count() > 0))
    }, ignoreInit = TRUE, ignoreNULL = FALSE)
    
    # ── Continue → Team Areas ─────────────────────────────────────────────────
    # Was .do_continue_to_microplan(), targeting the now-deleted
    # 'tab_microplan' -- this file was left unchanged when the v2 rewrite
    # replaced Microplanning with Team Areas, so Continue silently never
    # navigated anywhere correct. Team Areas' own tab_active() check is
    # against 'tab_team_area_mapping' (see mod_team_area_tab.R).
    .do_continue_to_team_areas <- function() {
      session$sendCustomMessage('switch_tab', list(value = 'tab_team_area_mapping'))
    }
    
    .do_submit_and_continue_areas <- function() {
      req(!is.null(rv$grid_sf), !is.null(rv$district_sf))
      editor$submit()
      # Navigation happens once the vertex-converted boundary comes back
      # and submit completes, via a one-shot observer below.
      areas_continue_after_submit(TRUE)
    }
    
    areas_continue_after_submit <- reactiveVal(FALSE)
    
    observeEvent(areas_submitted_to_db(), {
      if (isTRUE(areas_continue_after_submit()) && isTRUE(areas_submitted_to_db())) {
        areas_continue_after_submit(FALSE)
        .do_continue_to_team_areas()
      }
    }, ignoreInit = TRUE)
    
    observeEvent(controls$continue_click(), {
      if (is.null(rv$saved_dfa_sf)) {
        showNotification(
          'Please save your health area boundaries before continuing.',
          type = 'warning', duration = 4
        )
        return()
      }
      if (!isTRUE(areas_submitted_to_db())) {
        showModal(modalDialog(
          title     = 'Unsaved health area edits',
          size      = 's', easyClose = FALSE, footer = NULL,
          div(style = 'font-size:13px;color:#475569;margin-bottom:16px;',
              'Your health area boundaries have not been submitted to the database. Submit them now to keep your work, or continue without saving.'),
          div(style = 'display:flex;gap:8px;justify-content:flex-end;flex-wrap:wrap;',
              actionButton(session$ns('ha_continue_cancel'),       'Cancel',                  class = 'btn btn-default'),
              actionButton(session$ns('ha_continue_without_save'), 'Continue without saving', class = 'btn btn-default'),
              actionButton(session$ns('ha_submit_and_continue'),   'Submit & Continue',       class = 'btn btn-primary',
                           style = 'font-weight:600;')
          )
        ))
        return()
      }
      .do_continue_to_team_areas()
    }, ignoreInit = TRUE)
    
    observeEvent(input$ha_continue_cancel, {
      removeModal()
    }, ignoreInit = TRUE)
    
    observeEvent(input$ha_continue_without_save, {
      removeModal()
      .do_continue_to_team_areas()
    }, ignoreInit = TRUE)
    
    observeEvent(input$ha_submit_and_continue, {
      removeModal()
      .do_submit_and_continue_areas()
    }, ignoreInit = TRUE)
    
    # ── Editing: Save, Submit, Undo, Reset, Refine, drafts ───────────────────
    # Points the areas are named after, for keeping each in its own area.
    .area_sites <- function() {
      sp <- .seed_points_labelled(); if (!length(sp)) return(NULL)
      d <- data.frame(name = vapply(sp, function(p) as.character(p$dfa_name %||% NA), ''),
                      lon = vapply(sp, function(p) as.numeric(p$lon %||% NA), 0), lat = vapply(sp, function(p) as.numeric(p$lat %||% NA), 0))
      d <- d[stats::complete.cases(d), ]; if (!nrow(d)) return(NULL)
      sf::st_as_sf(d, coords = c('lon', 'lat'), crs = 4326)
    }

    # Streets, rivers and city-section lines for the district; NULL = off
    .street_lines <- function() {
      if (!isTRUE(controls$follow_streets())) return(NULL)
      s <- load_street_lines(district())
      sec <- tryCatch(subdivision_boundary_lines_r(), error = function(e) NULL)
      if (!is.null(s) && !is.null(sec) && nrow(sec)) s <- rbind(s, sf::st_sf(cls = 'section', geometry = sf::st_geometry(sf::st_transform(sec, sf::st_crs(s)))))
      s
    }

    editor <- boundary_editor(
      session, controls, map_mod, rv, in_vertex_mode, send_paint_message,
      active      = function() isTRUE(district_ready()) && tab_active(),
      scene_ready = function() scene_load_confirmed(),
      fields      = c(saved = 'saved_dfa_sf', refined = 'smoothed_dfa_sf'),
      canvas      = function() rv$district_sf,
      sites       = .area_sites, streets = .street_lines,
      river       = function() if (isTRUE(controls$one_bank())) river_for(rv$district_sf, rv$grid_sf),
      area_names  = function() rv$dfa_names,
      recompute   = function(cells) recompute_population_table(cells),
      final_name  = 'Health area boundaries',
      on_reset    = function() {
        if (!isTRUE(active_dfa_rv() %in% rv$dfa_names)) active_dfa_rv(rv$dfa_names[[1]])
        send_paint_message("paint_set_colors", list(colors = as.list(current_fill_colors()), activeDfa = active_dfa_rv()))
      },
      on_change   = function() areas_submitted_to_db(FALSE),
      on_final    = function(act, outline, before) .store_areas(act, outline, before),
      resend      = send_current_scene,
      settled     = function() is.null(wave_final()),
      draft_key   = function() draft_key_r()
    )

    # After Save or Submit: outline is the finished boundary, before the one it
    # replaces. A Submit writes it; FALSE = that failed (already reported).
    .store_areas <- function(act, outline, before) {
      changed_areas_rv(.find_changed_areas(before, outline))
      if (act == 'save') { areas_submitted_to_db(FALSE); return(TRUE) }
      if (is.null(submit_stage_fn)) return(TRUE)
      # Computed WorldPop per health area, from the just-submitted
      # boundary -- stored alongside it (dfa_worldpop_pop) so
      # every later read (PDF/CSV export, the intro popup) uses
      # this instead of re-running raster extraction every time.
      # .polygon_u5_population() (printable_export.R), not the
      # urban/rural split variant -- this is a plain total, no
      # urban/rural breakdown is stored or needed here.
      # Inaccessible and Unpopulated are stored too: scope_pop_scale()
      # shares the In-Scope Field U5 over every area except
      # Unpopulated, so it needs Inaccessible's WorldPop. Readers
      # that list health areas already skip extra_dfa_names.
      dfa_worldpop_list <- tryCatch({
        nms <- unique(as.character(outline$dfa_name))
        vals <- lapply(nms, function(nm) {
          poly <- outline[outline$dfa_name == nm, , drop = FALSE]
          sum(.polygon_u5_population(poly, u5_rast), na.rm = TRUE)
        })
        setNames(vals, nms)
      }, error = function(e) list())
      
      ok <- submit_stage_fn('areas', list(
        saved_dfa_sf        = outline,
        dfa_names           = rv$dfa_names,
        current_assignments = rv$current_assignments,
        smoothed_dfa_sf     = outline,
        team_targets        = rv$team_targets,
        dfa_worldpop_pop    = dfa_worldpop_list,
        # grid current_assignments belong to; NA = standard grid
        paint_grid_spec     = rv$grid_spec %||% NA
      ))
      if (isFALSE(ok)) return(FALSE)
      areas_submitted_to_db(TRUE)
      .show_team_targets_modal(after_submit = TRUE)
      TRUE
    }

    observeEvent(active_dfa_rv(), {
      req(isTRUE(district_ready()), tab_active())
      req(!is.null(rv$current_assignments), !is.null(rv$grid_sf), !is.null(rv$district_sf))
      send_paint_message("paint_set_colors",
                         list(colors = as.list(current_fill_colors()), activeDfa = active_dfa_rv()))
      editor$refresh()
    }, ignoreInit = TRUE)
    
    # ── Post-submit team planning targets modal ──────────────────────────────
    # Fires once per successful submit. One row per real health area
    # (Inaccessible/Unpopulated excluded -- they don't get outreach teams).
    # Field Target U5 does NOT feed this modal's Recommended Teams, which
    # is always based on Scaled WorldPop U5 (WorldPop U5 if the district
    # has no In-Scope Field U5) and the admin's population-per-team
    # setting. It IS the health area's Target Population downstream --
    # Team Areas uses it (area_population()), and the exports show it.
    # Field Requested Teams is what actually overrides Team Areas' own
    # team count when non-blank.
    .safe_target_id <- function(area_name) gsub("[^A-Za-z0-9]+", "_", area_name)
    
    # after_submit: opened by a health-area submit (Done then offers to
    # publish) vs. opened on its own from the Population figures box (Done
    # just saves and closes).
    team_targets_after_submit <- reactiveVal(FALSE)

    .show_team_targets_modal <- function(after_submit = FALSE) {
      if (is.null(rv$pop_table)) return(invisible(NULL))
      team_targets_after_submit(isTRUE(after_submit))
      area_rows <- rv$pop_table[!(rv$pop_table$area_name %in% c("District Total", extra_dfa_names)), , drop = FALSE]
      if (nrow(area_rows) == 0) return(invisible(NULL))
      
      # WorldPop U5 always; Scaled WorldPop U5 next to it when the district
      # has an In-Scope Field U5 (recommended teams are then based on it).
      scaled <- !is.na(pop_scale_r())
      header_row <- tagList(
        tags$strong('Health Area'), tags$strong(.WP_POP_COL),
        if (scaled) tags$strong(.SCALED_POP_COL),
        tags$strong(.FIELD_POP_COL), tags$strong('Recommended Teams'),
        tags$strong('Field Requested Teams')
      )
      
      data_rows <- lapply(seq_len(nrow(area_rows)), function(i) {
        area_name <- area_rows$area_name[i]
        area_pop  <- area_rows$est_u5_pop[i]
        sid <- .safe_target_id(area_name)
        recommended <- tryCatch(
          compute_n_teams(area_pop, campaign_id = campaign_id()),
          error = function(e) NA_integer_
        )
        existing <- rv$team_targets[[area_name]]
        
        tagList(
          # Editable -- a changed name is applied on Done, through the same
          # names-only rename as the population table (.on_health_area_rename).
          textInput(session$ns(paste0('target_name_', sid)), NULL, value = area_name, width = '100%'),
          div(style = 'align-self:center;font-size:12px;', format(round(area_rows$raw_worldpop[i] %||% NA), big.mark = ',')),
          if (scaled) div(style = 'align-self:center;font-size:12px;', format(round(area_pop), big.mark = ',')),
          numericInput(session$ns(paste0('target_pop_', sid)), NULL,
                       value = existing$target_pop %||% NA, min = 0, width = '100%'),
          div(style = 'align-self:center;font-size:12px;', recommended),
          numericInput(session$ns(paste0('requested_teams_', sid)), NULL,
                       value = existing$requested_teams %||% NA, min = 1, step = 1, width = '100%')
        )
      })
      
      showModal(modalDialog(
        title = 'Team Planning Targets', size = 'l', easyClose = FALSE,
        footer = actionButton(session$ns('team_targets_done'), 'Done', class = 'btn btn-primary'),
        div(
          style = 'font-size:12px;color:#475569;margin-bottom:12px;',
          'Optionally set a Field Target U5 or a specific number of teams for each health area. ',
          'Leave a field blank to use the recommended number of teams, based on ',
          if (scaled) 'Scaled WorldPop U5 (WorldPop scaled to the In-Scope Field U5) '
          else 'WorldPop U5 ',
          'and the population-per-team setting from the Admin page. ',
          'Health area names can be edited here too -- only the name changes, never the boundary.'
        ),
        div(
          style = paste0('display:grid;grid-template-columns:',
                         if (scaled) '2fr 1fr 1fr 1.2fr 1fr 1.2fr;' else '2fr 1fr 1.2fr 1fr 1.2fr;',
                         'gap:8px 10px;align-items:center;'),
          header_row,
          data_rows
        )
      ))
    }
    
    observeEvent(input$team_targets_done, {
      if (!is.null(rv$pop_table)) {
        area_rows <- rv$pop_table[!(rv$pop_table$area_name %in% c("District Total", extra_dfa_names)), , drop = FALSE]
        old_names <- area_rows$area_name

        # Renames typed into the Health Area column, checked together
        # before any is applied -- a problem keeps the dialog open so it
        # can be corrected, rather than half the renames going through.
        typed <- vapply(old_names, function(nm) {
          v <- input[[paste0('target_name_', .safe_target_id(nm))]]
          if (is.null(v)) nm else trimws(v)
        }, character(1))
        renamed <- old_names[typed != old_names]
        problem <- if (any(!nzchar(typed))) 'Health area names can\'t be blank.'
          else if (any(nchar(typed) > 100)) 'Health area names are limited to 100 characters.'
          else if (any(tolower(typed) %in% tolower(extra_dfa_names))) sprintf('"%s" and "%s" are reserved names.', extra_dfa_names[1], extra_dfa_names[2])
          else if (anyDuplicated(tolower(typed))) 'Two health areas can\'t have the same name.'
          # Taking a name another area currently has (e.g. swapping two
          # names) would collide mid-way, since renames apply one at a time.
          else if (any(tolower(typed[renamed]) %in% tolower(setdiff(rv$dfa_names, renamed))))
            'One of the new names is already used by another health area -- pick a different name.'
        if (!is.null(problem)) {
          showNotification(problem, type = 'warning', duration = 6)
          return()
        }
        final_name <- setNames(old_names, old_names)
        for (nm in renamed)
          if (isTRUE(.on_health_area_rename(nm, typed[[nm]]))) final_name[[nm]] <- typed[[nm]]

        new_targets <- list()
        for (area_name in old_names) {
          sid <- .safe_target_id(area_name)
          target_pop_val      <- input[[paste0('target_pop_', sid)]]
          requested_teams_val <- input[[paste0('requested_teams_', sid)]]
          new_targets[[final_name[[area_name]]]] <- list(
            target_pop = if (is.null(target_pop_val) || is.na(target_pop_val))
              NA_real_ else as.numeric(target_pop_val),
            requested_teams = if (is.null(requested_teams_val) || is.na(requested_teams_val))
              NA_integer_ else as.integer(requested_teams_val)
          )
        }
        rv$team_targets <- new_targets
        
        # Persisted in place (set_team_targets_fn) -- only team_targets is
        # written, so boundaries are never re-submitted and a published
        # version is never forked just to record field figures. The
        # fallback re-submits the boundary data already submitted (still
        # current in rv$saved_dfa_sf etc. at this point).
        if (!is.null(set_team_targets_fn)) {
          if (!isTRUE(set_team_targets_fn(rv$team_targets))) { removeModal(); return() }
        } else if (!is.null(submit_stage_fn) && !is.null(rv$saved_dfa_sf)) {
          ok <- submit_stage_fn('areas', list(
            saved_dfa_sf        = rv$saved_dfa_sf,
            dfa_names           = rv$dfa_names,
            current_assignments = rv$current_assignments,
            smoothed_dfa_sf     = rv$smoothed_dfa_sf,
            team_targets        = rv$team_targets,
            paint_grid_spec     = rv$grid_spec %||% NA
          ))
          # Don't offer to publish a version whose save just failed.
          if (isFALSE(ok)) { removeModal(); return() }
        }
      }
      if (isTRUE(team_targets_after_submit())) .show_make_current_prompt() else removeModal()
    }, ignoreInit = TRUE)
    
    # ── "Make current" prompt -- shown right after a health-area submission.
    # Published team maps no longer block publishing: the prompt lists what
    # happens to them (kept, refitted to the new outlines, or unpublished
    # to be redrawn; team_refit.R), and that same plan is applied with the
    # publish.
    publish_plan <- reactiveVal(NULL)
    .show_make_current_prompt <- function() {
      if (is.null(make_current_fn)) { removeModal(); return(invisible(NULL)) }
      plan <- if (is.function(plan_publish_fn)) tryCatch(plan_publish_fn(), error = function(e) {
        cat('[health_area] team map check failed:', conditionMessage(e), '\n'); NULL }) else NULL
      publish_plan(plan)
      showModal(modalDialog(
        title = 'Health areas submitted', size = if (is.null(team_plan_summary_ui(plan))) 's' else 'm', easyClose = FALSE,
        footer = tagList(
          actionButton(session$ns('make_current_skip'), 'Not now', class = 'btn btn-default'),
          actionButton(session$ns('make_current_confirm'), 'Publish', class = 'btn btn-primary')
        ),
        div(
          style = 'font-size:13px;color:#475569;line-height:1.6;',
          tags$p('Publish this submission as ', tags$strong(paste0(district() %||% 'this district', "'s")),
                 'health area map?'),
          team_plan_summary_ui(plan)
        )
      ))
    }
    
    observeEvent(input$make_current_skip, { publish_plan(NULL); removeModal() }, ignoreInit = TRUE)
    
    observeEvent(input$make_current_confirm, {
      removeModal()
      if (!is.null(make_current_fn)) make_current_fn(actor_role = actor_role_r() %||% 'user', team_plan = publish_plan())
      publish_plan(NULL)
    }, ignoreInit = TRUE)
    
    # team_targets, once restored from the DB, needs unwrapping: .from_json_db()
    # (mod_db_v2.R) deliberately uses jsonlite's simplifyVector = FALSE to
    # preserve team_targets' named-list-keyed-by-health-area-name structure,
    # but that means every scalar leaf (target_pop, requested_teams) comes
    # back wrapped in its own length-1 list rather than as a plain number
    # (e.g. list(1114), not 1114) -- silently breaking anything downstream
    # that does arithmetic or numericInput(value = ...) on it. Freshly-set
    # values from the modal below are already plain numerics and pass
    # through this unchanged.
    .unwrap_num <- function(x) {
      if (is.null(x)) return(NA_real_)
      if (is.list(x)) x <- if (length(x) == 0) NA else x[[1]]
      if (is.null(x) || length(x) == 0) return(NA_real_)
      suppressWarnings(as.numeric(x))
    }
    .unwrap_team_targets <- function(tt) {
      if (is.null(tt)) return(tt)
      lapply(tt, function(entry) list(
        target_pop      = .unwrap_num(entry$target_pop),
        requested_teams = .unwrap_num(entry$requested_teams)
      ))
    }
    
    list(
      has_scene             = reactive(!is.null(rv$grid_sf)),
      friction_path         = reactive(rv$friction_path),
      current_assignments_r = reactive(rv$current_assignments),
      saved_dfa_sf_r        = reactive(rv$saved_dfa_sf),
      dfa_names_r           = reactive(rv$dfa_names),
      pop_table_r           = reactive(rv$pop_table),
      areas_regenerated     = areas_regenerated_counter,
      changed_areas         = changed_areas_rv,
      # Session-side half of a rename made elsewhere (Overview's Team
      # Areas list) on the version this tab has open.
      apply_rename          = .apply_health_area_rename
    )
  })
}
