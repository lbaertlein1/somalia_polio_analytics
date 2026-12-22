healthAreaControlsUI <- function(id) {
  ns <- NS(id)
  
  tagList(
    
    # ── Title row ─────────────────────────────────────────────────────────────
    div(
      style = 'display:flex; align-items:center; justify-content:space-between; margin-bottom:8px;',
      div(style = 'font-size:14px; font-weight:600; color:#0f172a;', 'Health Areas'),
      actionButton(ns('help_btn'), '?', width = '28px',
                   style = 'font-size:11px;padding:0;height:24px;line-height:24px;')
    ),
    
    # Instructions, folded away so Save and Submit stay in view on a laptop
    # screen; the ? button above opens the full help.
    tags$details(
      class = 'controls-howto',
      tags$summary(style = 'font-size:12px;color:#0f766e;cursor:pointer;margin-bottom:6px;', 'How to use this tab'),
      # ── Instructions ──────────────────────────────────────────────────────────
      uiOutput(ns('about_text_ui')),
    
      tags$p(
        style = 'font-size: 11px; color: #475569; line-height: 1.7; margin-bottom: 8px;',
        tags$strong('Suggested approach:'),
        tags$br(),
        '1. Click a row in the table on the right to select a health area.',
        tags$br(),
        '2. Click and drag on the map to paint that area\'s boundaries.',
        tags$br(),
        '3. Start with ', tags$strong('Inaccessible'), ' and ', tags$strong('Unpopulated'), ' areas, then adjust remaining boundaries.',
        tags$br(),
        '4. ', tags$strong('Save'), ' to confirm, then ', tags$strong('Submit'), ' when done.',
        tags$br(),
        '5. Use ', tags$strong('Refine Boundaries'), ' to smooth an area\'s edges once its cells are painted.'
      )
    ),
    
    tags$hr(style = 'margin: 6px 0;'),
    
    # ── Starting map (how the first map is drawn) ─────────────────────────────
    # Starting map and brush: painting only, hidden while refining
    # (set_vertex_mode_ui below).
    div(id = ns('starting_map_block'), uiOutput(ns('starting_map_ui'))),

    # ── Brush size ────────────────────────────────────────────────────────────
    div(
      id = ns('brush_block'),
      style = paste0(
        'background:#f8fafc;border:1px solid #e2e8f0;border-radius:8px;',
        'padding:10px 12px;margin-bottom:10px;'
      ),
      div(
        style = 'display:flex;align-items:center;justify-content:space-between;margin-bottom:6px;',
        tags$span(
          style = 'font-size:11px;font-weight:700;color:#475569;text-transform:uppercase;letter-spacing:.05em;',
          'Brush Diameter (meters)'
        )
      ),
      div(
        style = 'display:flex;align-items:center;gap:6px;',
        actionButton(
          ns('brush_minus'), '\u2212',
          style = paste0(
            'width:28px;height:28px;padding:0;line-height:28px;text-align:center;',
            'font-size:16px;font-weight:700;border-radius:6px;',
            'background:#fff;border:1px solid #cbd5e1;color:#475569;flex-shrink:0;'
          )
        ),
        div(
          style = 'flex:1;',
          sliderInput(
            ns('brush_m_ui'), NULL,
            min = 100, max = 10000, value = 5000,
            step = 100, width = '100%',
            ticks = FALSE
          )
        ),
        actionButton(
          ns('brush_plus'), '+',
          style = paste0(
            'width:28px;height:28px;padding:0;line-height:28px;text-align:center;',
            'font-size:16px;font-weight:700;border-radius:6px;',
            'background:#fff;border:1px solid #cbd5e1;color:#475569;flex-shrink:0;'
          )
        )
      )
    ),
    
    # ── Overlay options ───────────────────────────────────────────────────────
    div(
      style = 'margin-bottom:8px;',
      checkboxInput(ns('show_pop_raster'),     'Show WorldPop U5 Population', value = show_pop_default),
      checkboxInput(ns('show_friction_raster'), 'Show Friction Surface',       value = FALSE),
      checkboxInput(ns('boundary_only'),        'Boundaries only',             value = boundary_only_default),
      checkboxInput(ns('follow_streets'),       'Borders follow streets',      value = TRUE),
      uiOutput(ns('river_ui'))
    ),

    # ── Paint grid note (helpers/variable_grid.R) ───────────────────────
    # Which grid the map uses, set by the parent tab from the scene: the
    # finer grid in towns (new health areas) or the standard grid (saved
    # versions drawn on it). Information only -- there is no choice to make.
    uiOutput(ns('grid_mode_note')),
    
    # ── STEP 1: Painting / STEP 2: Refine Boundaries ─────────────────────
    # Two visually distinct, mutually-exclusive steps: only one group's
    # controls are ever interactive at once, matching which mode the
    # canvas is actually in. Rendered via uiOutput/renderUI (not a static
    # div toggled by shinyjs::show/hide, which silently does nothing if
    # shinyjs::useShinyjs() isn't set up -- renderUI needs no such setup
    # and fails loudly instead of just never appearing).
    uiOutput(ns('paint_step_ui')),

    tags$hr(style = 'margin: 6px 0;'),

    div(
      id = ns('refine_controls'),
      actionButton(
        ns('refine_boundaries_btn'), 'Refine Boundaries',
        class = 'btn btn-default btn-sm', width = '100%',
        icon = icon('draw-polygon')
      ),
      uiOutput(ns('refine_step_ui'))
    ),

    tags$hr(style = 'margin: 6px 0;'),
    
    actionButton(
      ns('submit_btn'), 'Submit Health Areas',
      class = 'btn btn-primary btn-sm',
      width = '100%',
      icon  = icon('check-circle')
    ),
    div(
      style = 'font-size: 11px; color: #64748b; margin-top: 4px; line-height: 1.4;',
      'Saves boundaries to the database.'
    ),
    
    tags$hr(style = 'margin: 8px 0;'),
    
    actionButton(
      ns('continue_btn'), 'Continue \u2192',
      class = 'btn btn-default btn-sm',
      width = '100%',
      style = 'font-weight: 600;'
    )
  )
}


healthAreaControlsServer <- function(id, campaign_id = reactive(NULL)) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns  # needed for renderUI blocks below, which construct namespaced input ids server-side

    # Only where the Jubba or the Shabelle runs through the map
    has_river <- reactiveVal(FALSE)
    output$river_ui <- renderUI(if (has_river()) checkboxInput(ns('one_bank'), 'Keep areas on one side of the river', value = !isFALSE(isolate(input$one_bank))))
    
    # These two targets are admin-configured per campaign (Admin tab ->
    # generation_settings table), not fixed app defaults -- read live
    # here rather than hardcoding a number, so this text always matches
    # whatever the admin actually set for the current campaign. Falls
    # back to the app-wide default (campaign_id = NULL row) if this
    # specific campaign has no override, matching db_get_generation_
    # setting()'s own fallback behavior; falls back further to a
    # plain-language description if the settings table is unreachable
    # for any reason, rather than showing a broken number.
    output$about_text_ui <- renderUI({
      pop_target   <- tryCatch(db_get_generation_setting(pool, 'target_pop_per_health_area', campaign_id()),
                               error = function(e) NA_real_)
      team_target  <- tryCatch(db_get_generation_setting(pool, 'target_pop_per_team', campaign_id()),
                               error = function(e) NA_real_)
      teams_text <- if (!is.na(pop_target) && !is.na(team_target) && team_target > 0) {
        sprintf('~%d outreach teams', as.integer(round(pop_target / team_target)))
      } else {
        'several outreach teams'
      }
      pop_text <- if (!is.na(pop_target)) sprintf('~%s children', format(pop_target, big.mark = ',')) else 'a population target set for this campaign'

      div(
        style = paste0('background:#f0fdf4;border-left:3px solid #0d9488;',
                       'border-radius:0 6px 6px 0;padding:7px 10px;margin-bottom:8px;'),
        tags$p(
          style = 'font-size: 11px; font-weight: 600; color: #0f172a; margin: 0 0 3px;',
          'About health areas'
        ),
        tags$p(
          style = 'font-size: 11px; color: #475569; line-height: 1.6; margin: 0;',
          'Each health area is coordinated by one outreach coordination site, ideally covering ',
          tags$strong(pop_text), ' with ', tags$strong(teams_text), '. ',
          'Boundaries generate automatically with a brief animated reveal, then are adjusted by the group.'
        )
      )
    })
    
    # "Starting map" box, filled in by the parent tab (helpers/track_drawing.R)
    starting_map_rv <- reactiveVal(NULL)
    output$starting_map_ui <- renderUI({
      m <- starting_map_rv(); req(!is.null(m))
      starting_map_ui(ns, m$source, method = m$method, from_tracks = isTRUE(m$from_tracks),
                      show_prev = isTRUE(isolate(input$show_prev)), show_filled = isTRUE(isolate(input$show_filled)))
    })

    # Fixed step for +/- buttons (diameter units)
    BRUSH_STEP <- 100L
    BRUSH_MIN  <- 100L
    BRUSH_MAX  <- 10000L
    
    observeEvent(input$brush_minus, {
      val <- input$brush_m_ui %||% 5000L
      updateSliderInput(session, 'brush_m_ui',
                        value = max(BRUSH_MIN, val - BRUSH_STEP))
    }, ignoreInit = TRUE)
    
    observeEvent(input$brush_plus, {
      val <- input$brush_m_ui %||% 5000L
      updateSliderInput(session, 'brush_m_ui',
                        value = min(BRUSH_MAX, val + BRUSH_STEP))
    }, ignoreInit = TRUE)
    
    # The slider's range is fixed; each district starts at a brush in
    # proportion to its size (calc_brush_limits()$default, a tenth of its
    # width), so a small city district doesn't start wider than itself.
    brush_default <- reactiveVal(5000L)
    set_brush_limits <- function(brush_limits) {
      d <- suppressWarnings(as.integer(round((brush_limits$default %||% 5000) / BRUSH_STEP) * BRUSH_STEP))
      if (length(d) != 1 || is.na(d)) return(invisible(NULL))
      d <- min(BRUSH_MAX, max(BRUSH_MIN, d)); brush_default(d)
      updateSliderInput(session, 'brush_m_ui', value = d)
    }

    # Drives output$paint_step_ui/output$refine_step_ui below via a plain
    # reactiveVal, rather than toggling visibility with shinyjs::show/hide
    # -- that depends on shinyjs::useShinyjs() having been called in the
    # app's UI, which is easy to miss and fails completely silently (the
    # elements just never appear, with nothing in the logs). renderUI/
    # uiOutput need no such setup and fail loudly if something's wrong.
    vertex_mode_active <- reactiveVal(FALSE)

    set_vertex_mode_ui <- function(in_vertex_mode) {
      vertex_mode_active(isTRUE(in_vertex_mode))
      shinyjs::toggle(id = session$ns('starting_map_block'), asis = TRUE, condition = !isTRUE(in_vertex_mode))   # full id: called from the tab's own session
      shinyjs::toggle(id = session$ns('brush_block'), asis = TRUE, condition = !isTRUE(in_vertex_mode))   # full id: called from the tab's own session
      if (isTRUE(in_vertex_mode)) {
        updateActionButton(session, 'refine_boundaries_btn', label = 'Back to Painting',
                            icon = icon('paintbrush'))
      } else {
        updateActionButton(session, 'refine_boundaries_btn', label = 'Refine Boundaries',
                            icon = icon('draw-polygon'))
      }
    }

    # ── Step 1: Painting ────────────────────────────────────────────────
    # Full controls while painting; collapses to a plain status line while
    # refining -- painting's own Undo/Reset/Save are only ever clickable
    # in painting mode, never while refining, by simply not existing in
    # the DOM at that point (not just being disabled).
    output$paint_step_ui <- renderUI({
      if (isTRUE(vertex_mode_active())) {
        div(
          style = paste0('padding:8px 10px;background:#f1f5f9;border-radius:6px;',
                         'color:#64748b;font-size:12px;text-align:center;'),
          tags$strong('Step 1: Painting'), tags$br(),
          'Currently refining — click "Back to Painting" below to resume.'
        )
      } else {
        tagList(
          div(style = 'font-size:11px;font-weight:700;color:#0f172a;margin-bottom:6px;',
              'STEP 1: PAINTING'),
          div(
            style = 'display:flex;gap:6px;margin-bottom:8px;',
            actionButton(ns('paint_undo_btn'), 'Undo',
                         class = 'btn btn-default btn-sm', style = 'flex:1;',
                         icon = icon('rotate-left')),
            actionButton(ns('reset_btn'), 'Reset',
                         class = 'btn btn-default btn-sm', style = 'flex:1;'),
            actionButton(ns('save_btn'),  'Save',
                         class = 'btn btn-default btn-sm', style = 'flex:1;')
          )
        )
      }
    })

    # ── Step 2: Refine Boundaries ───────────────────────────────────────
    # Smoothness/stiffness tracked in their own reactiveVals, not read
    # back from isolate(input$...) -- an update*Input() call sent while
    # this UI isn't currently rendered (e.g. reset_controls() firing
    # while the user is on Step 1) is silently dropped client-side, so
    # relying on the raw input value surviving a reset wouldn't work.
    # These are the actual source of truth; the sliders below just
    # reflect them at render time and update them on change.
    vertex_smoothness_val <- reactiveVal(2)
    vertex_stiffness_val  <- reactiveVal(17)
    observeEvent(input$vertex_smoothness_ui, vertex_smoothness_val(input$vertex_smoothness_ui), ignoreInit = TRUE)
    observeEvent(input$vertex_stiffness_ui,  vertex_stiffness_val(input$vertex_stiffness_ui),  ignoreInit = TRUE)

    # Everything here (sliders, its own Undo/Reset, Save Refinements) is
    # only ever rendered while actually refining -- symmetric with step 1
    # collapsing away while this is active.
    output$refine_step_ui <- renderUI({
      req(vertex_mode_active())
      tagList(
        div(style = 'font-size:11px;font-weight:700;color:#0f172a;margin:8px 0 6px;',
            'STEP 2: REFINE BOUNDARIES'),
        div(style = 'font-size:11px;color:#475569;', 'Smoothness'),
        sliderInput(ns('vertex_smoothness_ui'), NULL, min = 1, max = 15,
                    value = isolate(vertex_smoothness_val()),
                    step = 1, width = '100%', ticks = FALSE),
        div(style = 'font-size:11px;color:#475569;', 'Stiffness'),
        sliderInput(ns('vertex_stiffness_ui'), NULL, min = 1, max = 20,
                    value = isolate(vertex_stiffness_val()),
                    step = 1, width = '100%', ticks = FALSE),
        div(
          style = 'display:flex;gap:6px;margin-top:8px;',
          actionButton(ns('refine_undo_btn'), 'Undo',
                       class = 'btn btn-default btn-sm', style = 'flex:1;',
                       icon = icon('rotate-left')),
          actionButton(ns('refine_reset_btn'), 'Reset',
                       class = 'btn btn-default btn-sm', style = 'flex:1;')
        ),
        div(
          style = 'margin-top:6px;',
          actionButton(ns('cleanup_boundaries_btn'), 'Clean Up Boundaries',
                       class = 'btn btn-default btn-sm', width = '100%',
                       icon = icon('broom'),
                       title = 'Pinches off thin peninsulas, absorbs small slivers into a neighbor, closes small gaps, and resolves overlaps -- the same cleanup Save applies automatically, run now so you can see and undo the result before saving.')
        ),
        div(
          style = 'margin-top:6px;',
          actionButton(ns('save_refinements_btn'), 'Save Refinements',
                       class = 'btn btn-default btn-sm', width = '100%')
        )
      )
    })

    # Resets every user-adjustable control back to its default -- called
    # by the parent tab when the user navigates away from this tab, so a
    # later visit always starts fresh rather than carrying over whatever
    # was left set from a previous session on a different (or the same)
    # district. Explicit update*Input() calls for brush/checkboxes (safe
    # regardless of current DOM state -- Step 1's own controls are always
    # rendered); vertex_mode_active/smoothness/stiffness reset via their
    # own reactiveVals directly, per the comment above.
    reset_controls <- function() {
      updateSliderInput(session, 'brush_m_ui', value = isolate(brush_default()))
      updateCheckboxInput(session, 'show_pop_raster', value = show_pop_default)
      updateCheckboxInput(session, 'show_friction_raster', value = FALSE)
      updateCheckboxInput(session, 'boundary_only', value = boundary_only_default)
      vertex_mode_active(FALSE)
      vertex_smoothness_val(2)
      vertex_stiffness_val(17)
    }

    # One-line grid note, set by the parent tab whenever the scene's grid
    # changes (spec = NULL: standard grid).
    grid_mode_note_rv <- reactiveVal(NULL)
    output$grid_mode_note <- renderUI({
      txt <- grid_mode_note_rv(); if (is.null(txt)) return(NULL)
      div(style = 'font-size: 11px; color: #64748b; margin-bottom: 8px; line-height: 1.4;', txt)
    })
    set_grid_mode <- function(spec) {
      grid_mode_note_rv(if (is.null(spec)) 'Grid: every cell the same size.'
                        else sprintf('Grid: %.0f m cells in towns, %.0f m elsewhere.', spec$fine_m, spec$cell_m))
    }

    list(
      set_grid_mode        = set_grid_mode,
      set_starting_map     = function(source, method = NULL, from_tracks = FALSE, always = FALSE) starting_map_rv(if (!is.null(source) || always) list(source = source, method = method, from_tracks = from_tracks)),
      draw_method          = reactive(input$draw_method %||% 'travel'),
      draw_again_click     = reactive(input$draw_again_btn),
      show_prev            = reactive(isTRUE(input$show_prev)),
      show_filled          = reactive(isTRUE(input$show_filled)),
      brush_m              = reactive(input$brush_m_ui),
      show_pop_raster      = reactive(isTRUE(input$show_pop_raster)),
      show_friction_raster = reactive(input$show_friction_raster),
      boundary_only        = reactive(isTRUE(input$boundary_only)),
      help_click           = reactive(input$help_btn),
      save_click           = reactive(input$save_btn),
      submit_click         = reactive(input$submit_btn),
      reset_click          = reactive(input$reset_btn),
      paint_undo_click     = reactive(input$paint_undo_btn),
      continue_click       = reactive(input$continue_btn),
      brush_minus_click    = reactive(input$brush_minus),
      brush_plus_click     = reactive(input$brush_plus),
      set_brush_limits     = set_brush_limits,
      refine_boundaries_click = reactive(input$refine_boundaries_btn),
      save_refinements_click  = reactive(input$save_refinements_btn),
      refine_undo_click       = reactive(input$refine_undo_btn),
      refine_reset_click      = reactive(input$refine_reset_btn),
      cleanup_boundaries_click = reactive(input$cleanup_boundaries_btn),
      set_vertex_mode_ui      = set_vertex_mode_ui,
      vertex_smoothness       = vertex_smoothness_val,
      vertex_stiffness        = vertex_stiffness_val,
      follow_streets          = reactive(!isFALSE(input$follow_streets)),
      one_bank                = reactive(!isFALSE(input$one_bank)),
      has_river               = has_river,
      reset_controls          = reset_controls
    )
  })
}