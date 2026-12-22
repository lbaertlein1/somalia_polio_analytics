# =============================================================================
# mod_orientation_tab.R
# =============================================================================

orientationTabUI <- function(id) {
  ns <- NS(id)
  
  fluidRow(
    
    column(
      width = 3,
      
      div(class = 'rightbar-title', style = 'margin-top: 4px;', 'Landmarks'),
      
      tags$p(
        style = 'font-size: 12px; color: #475569; line-height: 1.6; margin-bottom: 8px;',
        'Use this map to orient the group to the district before starting health area planning.'
      ),
      
      div(
        style = paste0('background:#f0fdf4;border-left:3px solid #0d9488;',
                       'border-radius:0 6px 6px 0;padding:8px 10px;margin-bottom:10px;'),
        tags$p(
          style = 'font-size: 11px; font-weight: 600; color: #0f172a; margin: 0 0 3px;',
          'What is a landmark?'
        ),
        tags$p(
          style = 'font-size: 11px; color: #475569; line-height: 1.5; margin: 0;',
          'Any recognisable reference point such as a town, village, school, mosque, ',
          'road junction, or river crossing. Landmarks are only used to help the group ',
          'navigate the map during this session.'
        )
      ),
      
      tags$p(
        style = 'font-size: 11px; color: #475569; line-height: 1.6; margin-bottom: 6px;',
        tags$strong('To add a landmark:'), ' click anywhere on the map to drop a pin. ',
        'Drag to reposition it. Edit the name in the table on the right.'
      ),
      
      tags$p(
        style = 'font-size: 11px; color: #94a3b8; line-height: 1.5; margin-bottom: 8px;',
        'Take time to explore the map — zoom in and out, pan around, and switch ',
        'base layers using the control in the top right to find the view that works best.'
      ),
      
      tags$hr(style = 'margin: 8px 0;'),
      
      uiOutput(ns('landmark_count')),
      
      tags$hr(style = 'margin: 10px 0;'),
      
      actionButton(
        ns('clear_all'), 'Clear all landmarks',
        class = 'btn btn-default btn-sm',
        width = '100%',
        icon  = icon('trash')
      ),
      
      tags$hr(style = 'margin: 10px 0;'),
      
      actionButton(
        ns('submit_landmarks'), 'Submit Landmarks',
        class = 'btn btn-primary btn-sm',
        width = '100%',
        icon  = icon('check-circle')
      ),
      div(
        style = 'font-size: 11px; color: #64748b; margin-top: 5px; line-height: 1.4;',
        'Saves your landmarks to the database.'
      ),
      
      tags$hr(style = 'margin: 10px 0;'),
      
      actionButton(
        ns('continue'),
        'Continue →',
        class = 'btn btn-default btn-block',
        style = 'font-weight: 600; font-size: 13px; height: 36px; width: 100%;'
      )
    ),
    
    column(
      width = 6,
      div(
        style = 'height: calc(100vh - 120px); position: relative;',
        leaflet::leafletOutput(ns('map'), width = '100%', height = '100%'),
        # Zooms to the district in the browser as soon as this tab is shown
        # (bounds come with the district outline, see the observer in the
        # server), without waiting for the server to hear about the tab
        # switch -- it can be busy with the district's context fetches.
        tags$script(HTML(sprintf("
          (function(id) {
            function fit() {
              var b = window._orientBounds, w = window.HTMLWidgets && HTMLWidgets.find('#' + id);
              if (!b || !w || !w.getMap()) return;
              var m = w.getMap(); if (!m.getContainer().offsetWidth) return;
              m.invalidateSize(); m.fitBounds([[b.ymin, b.xmin], [b.ymax, b.xmax]]);
            }
            Shiny.addCustomMessageHandler('orientation_bounds', function(b) { window._orientBounds = b; fit(); });
            $(document).on('shown.bs.tab', 'a[data-value=\"tab_orientation\"]', function() { setTimeout(fit, 50); });
          })('%s');", ns('map'))))
      )
    ),
    
    column(
      width = 3,
      div(class = 'rightbar-title', 'Landmarks'),
      div(
        style = 'font-size: 11px; color: #94a3b8; margin-bottom: 6px;',
        'Click a row to pan to that landmark. Edit the Name column to rename.'
      ),
      div(
        style = 'overflow-y: auto; height: calc(100vh - 170px);',
        rhandsontable::rHandsontableOutput(ns('landmark_table'), height = '100%')
      )
    )
  )
}


# =============================================================================
# Server
# =============================================================================

orientationTabServer <- function(
    id,
    zone,
    region,
    district,
    district_ready,
    active_tab         = reactive(NULL),
    submit_stage_fn    = NULL,
    save_snapshot_fn   = NULL,   # kept for compatibility, no-op
    restore_r          = reactive(NULL),
    subdivisions_r     = reactive(NULL),
    planning_area_sf_r = reactive(NULL),
    campaign_id        = reactive(NULL),   # for the district-outline fallback below
    # Context-only overlays, shown the same way subdivisions_r already
    # is -- see server.R's settlement_extents_rv / idp_context_rv.
    settlement_extents_r = reactive(NULL),
    idp_sf_r              = reactive(NULL)
) {
  moduleServer(id, function(input, output, session) {
    
    updating_table           <- reactiveVal(FALSE)
    landmarks_submitted_to_db <- reactiveVal(FALSE)
    
    rv <- reactiveValues(
      landmarks = data.frame(
        landmark_id   = character(0),
        landmark_name = character(0),
        lat           = numeric(0),
        lon           = numeric(0),
        stringsAsFactors = FALSE
      )
    )
    
    selected_id <- reactiveVal(NULL)
    
    # ── District boundary reactive ────────────────────────────────────────────
    district_sf <- reactive({
      req(isTRUE(district_ready()))
      # Use planning area (urban/rural/full) when provided by intro module
      pa <- tryCatch(planning_area_sf_r(), error = function(e) NULL)
      if (!is.null(pa) && nrow(pa) > 0) {
        pa <- sf::st_transform(pa, 4326)
        pa <- tryCatch(sf::st_collection_extract(pa, 'POLYGON'), error = function(e) pa)
        return(pa)
      }
      req(zone(), region(), district())
      sf <- districts_shp_for_campaign(campaign_id()) |>
        dplyr::filter(
          zone_name     == zone(),
          region_name   == region(),
          district_name == district()
        ) |>
        dplyr::summarise(
          admin_id      = dplyr::first(admin_id),
          district_name = dplyr::first(district_name),
          region_name   = dplyr::first(region_name),
          zone_name     = dplyr::first(zone_name),
          geometry      = sf::st_union(geometry),
          .groups       = 'drop'
        ) |>
        sf::st_as_sf() |>
        safe_make_valid()
      req(nrow(sf) >= 1)
      sf <- sf::st_transform(sf, 4326)
      sf <- tryCatch(sf::st_collection_extract(sf, 'POLYGON'), error = function(e) sf)
      sf
    })
    
    # ── Clear landmarks when district changes ─────────────────────────────────
    observeEvent(district(), {
      rv$landmarks <- data.frame(
        landmark_id   = character(0),
        landmark_name = character(0),
        lat           = numeric(0),
        lon           = numeric(0),
        stringsAsFactors = FALSE
      )
      selected_id(NULL)
      landmarks_submitted_to_db(FALSE)
    }, ignoreInit = TRUE)
    
    # ── Restore ───────────────────────────────────────────────────────────────
    observeEvent(restore_r(), {
      snap <- restore_r()
      if (is.null(snap) || is.null(snap$landmarks)) return()
      rv$landmarks <- snap$landmarks
      showNotification('Landmark state restored.', type = 'message', duration = 2)
    }, ignoreNULL = TRUE, ignoreInit = TRUE)
    
    # ── Base map ──────────────────────────────────────────────────────────────
    output$map <- leaflet::renderLeaflet({
      # No reactive dependencies here — base tiles only.
      # District boundary and fitBounds are handled by the observe block below
      # so they re-fire on every district change without destroying the widget.
      leaflet::leaflet(
        options = leaflet::leafletOptions(zoomSnap = 0.25)
      ) |>
        leaflet::addTiles(group = 'OpenStreetMap') |>
        leaflet::addProviderTiles(
          leaflet::providers$Esri.WorldImagery, group = 'ESRI Satellite'
        ) |>
        # CARTO Light removed -- CARTO started requiring a (free, but
        # per-account) API key on its basemap tiles in late August 2026;
        # unauthenticated requests now render an "API KEY REQUIRED"
        # watermark across the map instead of failing outright. Same fix
        # as paint-app.js's basemap switcher and mod_admin_tab_v2.R's
        # district-review map -- removed rather than replaced, since
        # OpenStreetMap and ESRI Satellite remain free and keyless.
        leaflet::addLayersControl(
          baseGroups = c('OpenStreetMap', 'ESRI Satellite'),
          options    = leaflet::layersControlOptions(collapsed = TRUE)
        ) |>
        leaflet::addScaleBar(
          position = 'bottomright',
          options  = leaflet::scaleBarOptions(imperial = FALSE, maxWidth = 200)
        ) |>
        leaflet::addControl(
          html = paste0(
            '<div style="background:white;padding:8px 10px;border-radius:4px;',
            'font-size:12px;line-height:1.8;border:1px solid #ccc;">',
            '<span style="display:inline-block;width:10px;height:10px;border-radius:50%;',
            'background:#7c3aed;margin-right:6px;vertical-align:middle;"></span>Landmark<br>',
            site_legend_html(),
            '<span style="display:inline-block;width:14px;height:0;border-top:2px dashed #7c3aed;',
            'margin-right:6px;vertical-align:middle;"></span>Subdivision<br>',
            '<span style="display:inline-block;width:14px;height:0;border-top:2px dashed #0d9488;',
            'margin-right:6px;vertical-align:middle;"></span>Settlement Extent',
            '</div>'
          ),
          position = 'bottomleft'
        )
    })
    # Pre-render map while user is still on intro tab so the district boundary
    # proxy call lands on an already-rendered map when district_sf() resolves.
    outputOptions(output, 'map', suspendWhenHidden = FALSE)
    
    # ── District boundary ─────────────────────────────────────────────────────
    observe({
      req(district_sf())
      cat('[orientation] boundary observer fired, district:', isolate(district()), '\n')
      bbox <- sf::st_bbox(district_sf())
      mx <- 0.05 * (bbox[['xmax']] - bbox[['xmin']]); my <- 0.05 * (bbox[['ymax']] - bbox[['ymin']])
      session$sendCustomMessage('orientation_bounds', list(xmin = bbox[['xmin']] - mx, xmax = bbox[['xmax']] + mx,
                                                           ymin = bbox[['ymin']] - my, ymax = bbox[['ymax']] + my))
      leaflet::leafletProxy('map', session = session) |>
        leaflet::clearGroup('district') |>
        leaflet::addPolygons(
          data    = district_sf(),
          group   = 'district',
          color   = '#334155',
          weight  = 2,
          fill    = FALSE,
          opacity = 1
        )
    })
    
    # fitBounds must fire when the tab becomes visible (leaflet ignores fitBounds
    # on a hidden container). Two explicit observers handle the two triggers:
    # (1) user switches to this tab, (2) district changes while tab is already active.
    
    .do_fit_bounds <- function(bbox, source) {
      cat('[orientation fitBounds] source:', source,
          '| xmin:', round(bbox[['xmin']], 3),
          '| xmax:', round(bbox[['xmax']], 3),
          '| ymin:', round(bbox[['ymin']], 3),
          '| ymax:', round(bbox[['ymax']], 3), '\n')
      # 5% margin around the district, so its edge isn't on the map's edge
      mx <- 0.05 * (bbox[['xmax']] - bbox[['xmin']]); my <- 0.05 * (bbox[['ymax']] - bbox[['ymin']])
      leaflet::leafletProxy('map', session = session) |>
        leaflet::fitBounds(
          lng1 = bbox[['xmin']] - mx, lat1 = bbox[['ymin']] - my,
          lng2 = bbox[['xmax']] + mx, lat2 = bbox[['ymax']] + my
        )
    }
    
    observeEvent(active_tab(), {
      cat('[orientation] active_tab changed to:', active_tab(), '\n')
      req(identical(active_tab(), 'tab_orientation'))
      sf <- district_sf()
      req(!is.null(sf))
      cat('[orientation] tab active, district_sf nrow:', nrow(sf), '\n')
      bbox <- sf::st_bbox(sf)
      shinyjs::delay(500, .do_fit_bounds(bbox, 'tab_switch'))
    }, ignoreInit = TRUE)
    
    observeEvent(district_sf(), {
      cat('[orientation] district_sf changed, active_tab:', isolate(active_tab()), '\n')
      req(identical(isolate(active_tab()), 'tab_orientation'))
      bbox <- sf::st_bbox(district_sf())
      .do_fit_bounds(bbox, 'district_change')
    }, ignoreInit = TRUE)
    
    # ── Subdivision boundaries ────────────────────────────────────────────────
    observe({
      proxy <- leaflet::leafletProxy('map', session = session) |>
        leaflet::clearGroup('subdivisions')
      subs <- tryCatch(subdivisions_r(), error = function(e) NULL)
      if (is.null(subs) || nrow(subs) == 0) return()
      
      # Draw outlines
      proxy <- proxy |>
        leaflet::addPolygons(
          data      = subs,
          group     = 'subdivisions',
          color     = '#7c3aed',
          weight    = 2,
          dashArray = '6,4',
          fill      = FALSE,
          opacity   = 0.8
        )
      
      # Labels at point-on-surface (avoids centroid falling outside polygon)
      label_pts <- tryCatch(
        sf::st_point_on_surface(sf::st_transform(subs, 3857)) |>
          sf::st_transform(4326),
        error = function(e) suppressWarnings(sf::st_centroid(subs))
      )
      coords <- sf::st_coordinates(label_pts)
      for (i in seq_len(nrow(subs))) {
        proxy <- proxy |>
          leaflet::addMarkers(
            lng   = coords[i, 1],
            lat   = coords[i, 2],
            group = 'subdivisions',
            icon  = leaflet::makeIcon(
              iconUrl   = 'data:image/gif;base64,R0lGODlhAQABAIAAAAAAAP///yH5BAEAAAAALAAAAAABAAEAAAIBRAA7',
              iconWidth = 1, iconHeight = 1
            ),
            label        = subs$subdivision_name[i],
            labelOptions = leaflet::labelOptions(
              noHide    = TRUE, direction = 'center', textOnly = TRUE,
              style     = list('font-size' = '11px', 'font-weight' = '700',
                               'color' = '#7c3aed')
            )
          )
      }
    })
    
    # ── Settlement extents (context-only) ───────────────
    observe({
      proxy <- leaflet::leafletProxy('map', session = session) |>
        leaflet::clearGroup('settlement_extents')
      se <- tryCatch(settlement_extents_r(), error = function(e) NULL)
      if (is.null(se) || nrow(se) == 0) return()
      proxy |>
        leaflet::addPolygons(
          data      = se,
          group     = 'settlement_extents',
          color     = '#0d9488',
          weight    = 2,
          dashArray = '2,4',
          fill      = FALSE,
          opacity   = 0.8
        )
    })

    # ── IDP settlement points (context-only) ───────────
    observe({
      proxy <- leaflet::leafletProxy('map', session = session) |>
        leaflet::clearGroup('idp_settlements')
      idp <- tryCatch(idp_sf_r(), error = function(e) NULL)
      if (is.null(idp) || nrow(idp) == 0) return()
      coords <- sf::st_coordinates(sf::st_geometry(idp))
      # Microplan site registry points: one symbol per site type.
      if ('icon' %in% names(idp)) {
        proxy |> leaflet::addMarkers(
          lng = coords[, 1], lat = coords[, 2], group = 'idp_settlements',
          icon = leaflet::icons(iconUrl = unname(idp$icon), iconWidth = unname(idp$icon_px), iconHeight = unname(idp$icon_px),
                                iconAnchorX = unname(idp$icon_px) / 2, iconAnchorY = unname(idp$icon_px) / 2),
          label = unname(paste0(idp$idp_name, ' – ', SITE_TYPES[idp$site_type])),
          options = leaflet::markerOptions(keyboard = FALSE))
        return()
      }
      proxy |>
        leaflet::addCircleMarkers(
          lng         = coords[, 1],
          lat         = coords[, 2],
          group       = 'idp_settlements',
          radius      = 4,
          color       = '#ffffff',
          weight      = 1,
          fillColor   = '#FF1744',
          fillOpacity = 0.9,
          label       = idp$idp_name
        )
    })

    # ── Draw / redraw all landmark markers ───────────────────────────────────────────────────────────────────
    .redraw_markers <- function() {
      proxy <- leaflet::leafletProxy('map', session = session) |>
        leaflet::clearGroup('landmarks')
      
      lm <- rv$landmarks
      if (nrow(lm) == 0) return()
      
      sel <- selected_id()
      
      for (i in seq_len(nrow(lm))) {
        is_sel   <- !is.null(sel) && identical(lm$landmark_id[i], sel)
        icon_url <- if (is_sel) {
          'https://raw.githubusercontent.com/pointhi/leaflet-color-markers/master/img/marker-icon-yellow.png'
        } else {
          'https://raw.githubusercontent.com/pointhi/leaflet-color-markers/master/img/marker-icon-blue.png'
        }
        
        proxy <- proxy |>
          leaflet::addMarkers(
            lng     = lm$lon[i],
            lat     = lm$lat[i],
            layerId = lm$landmark_id[i],
            group   = 'landmarks',
            icon    = leaflet::makeIcon(
              iconUrl    = icon_url,
              shadowUrl  = 'https://unpkg.com/leaflet@1.9.4/dist/images/marker-shadow.png',
              iconWidth  = 25, iconHeight  = 41,
              iconAnchorX = 12, iconAnchorY = 41
            ),
            options      = leaflet::markerOptions(draggable = TRUE, riseOnHover = TRUE),
            label        = lm$landmark_name[i],
            labelOptions = leaflet::labelOptions(
              noHide    = TRUE,
              direction = 'right',
              offset    = c(10, 0),
              textsize  = '11px',
              className = 'hf-tooltip'
            )
          )
      }
    }
    
    observe({
      rv$landmarks
      selected_id()
      .redraw_markers()
    })
    
    # ── Left-click on map → add landmark ──────────────────────────────────────
    observeEvent(input$map_click, {
      click <- input$map_click
      req(!is.null(click))
      
      new_id <- paste0('lm_', format(Sys.time(), '%Y%m%d%H%M%S'), '_', sample(1000:9999, 1))
      n      <- nrow(rv$landmarks) + 1L
      
      rv$landmarks <- rbind(rv$landmarks, data.frame(
        landmark_id   = new_id,
        landmark_name = paste('Landmark', n),
        lat           = as.numeric(click$lat),
        lon           = as.numeric(click$lng),
        stringsAsFactors = FALSE
      ))
      
      selected_id(new_id)
      landmarks_submitted_to_db(FALSE)
    })
    
    # ── Drag → update position ────────────────────────────────────────────────
    observeEvent(input$map_marker_dragend, {
      info <- input$map_marker_dragend
      req(!is.null(info$id))
      
      idx <- which(rv$landmarks$landmark_id == as.character(info$id))
      if (length(idx) != 1) return()
      
      rv$landmarks$lat[idx] <- as.numeric(info$lat)
      rv$landmarks$lon[idx] <- as.numeric(info$lng)
      landmarks_submitted_to_db(FALSE)
    })
    
    # ── Click pin → select in table ───────────────────────────────────────────
    observeEvent(input$map_marker_click, {
      info <- input$map_marker_click
      req(!is.null(info$id))
      selected_id(as.character(info$id))
    })
    
    # ── Clear all ─────────────────────────────────────────────────────────────
    observeEvent(input$clear_all, {
      rv$landmarks <- data.frame(
        landmark_id   = character(0),
        landmark_name = character(0),
        lat           = numeric(0),
        lon           = numeric(0),
        stringsAsFactors = FALSE
      )
      selected_id(NULL)
      landmarks_submitted_to_db(FALSE)
    })
    
    # ── Submit landmarks → DB ─────────────────────────────────────────────────
    observeEvent(input$submit_landmarks, {
      if (!is.null(submit_stage_fn)) {
        # Only marked submitted if the save actually worked.
        if (!isFALSE(submit_stage_fn('landmarks', list(landmarks = rv$landmarks))))
          landmarks_submitted_to_db(TRUE)
      } else {
        showNotification('Submit not configured.', type = 'warning', duration = 3)
      }
    }, ignoreInit = TRUE)
    
    
    
    # ── Landmark count display ────────────────────────────────────────────────
    output$landmark_count <- renderUI({
      n <- nrow(rv$landmarks)
      div(
        style = 'font-size: 12px; color: #0d9488; font-weight: 600;',
        if (n == 0) {
          span(style = 'color: #94a3b8;', 'No landmarks added yet')
        } else {
          paste0(n, ' landmark', if (n != 1) 's' else '', ' added')
        }
      )
    })
    
    # ── Landmark table ────────────────────────────────────────────────────────
    output$landmark_table <- rhandsontable::renderRHandsontable({
      updating_table(TRUE)
      on.exit(updating_table(FALSE))
      lm <- rv$landmarks
      if (nrow(lm) == 0) return(NULL)
      
      sel_id      <- selected_id()
      sel_row     <- if (!is.null(sel_id)) which(lm$landmark_id == sel_id) else integer(0)
      sel_row_js  <- if (length(sel_row) == 1) sel_row - 1L else -1L
      
      display_df <- data.frame(
        landmark_id_internal = lm$landmark_id,
        Name                 = lm$landmark_name,
        Delete               = seq_len(nrow(lm)),
        stringsAsFactors     = FALSE
      )
      
      highlight_renderer <- htmlwidgets::JS(sprintf("
        function(instance, td, row, col, prop, value, cellProperties) {
          Handsontable.renderers.TextRenderer.apply(this, arguments);
          if (row === %d) {
            td.style.background = '#FFF176';
            td.style.fontWeight = '600';
          } else {
            td.style.background = '';
            td.style.fontWeight = '';
          }
        }
      ", sel_row_js))
      
      blank_renderer <- htmlwidgets::JS("
        function(instance, td, row, col, prop, value, cellProperties) {
          td.innerHTML = '';
          td.style.border = 'none';
          td.style.background = 'transparent';
          td.style.padding = '0px';
        }
      ")
      
      delete_renderer <- htmlwidgets::JS(sprintf("
        function(instance, td, row, col, prop, value, cellProperties) {
          td.innerHTML = '<button style=\"font-size:11px;padding:1px 6px;cursor:pointer;' +
            'border:1px solid #ef4444;border-radius:3px;background:#fff;color:#ef4444;\"' +
            ' onclick=\"Shiny.setInputValue(\\'%s\\', ' + value + ', {priority:\\'event\\'})\">✕</button>';
          if (row === %d) { td.style.background = '#FFF176'; }
          else { td.style.background = ''; }
        }
      ", session$ns('delete_row'), sel_row_js))
      
      rhandsontable::rhandsontable(
        display_df,
        rowHeaders = NULL,
        stretchH   = 'all',
        useTypes   = FALSE
      ) |>
        rhandsontable::hot_col('landmark_id_internal', width = 1,   readOnly = TRUE,  renderer = blank_renderer) |>
        rhandsontable::hot_col('Name',                 width = 140, readOnly = FALSE, renderer = highlight_renderer) |>
        rhandsontable::hot_col('Delete',               width = 44,  readOnly = TRUE,  renderer = delete_renderer) |>
        rhandsontable::hot_table(
          highlightRow   = TRUE,
          columnSorting  = FALSE,
          afterSelection = htmlwidgets::JS(sprintf("
            function(r, c, r2, c2) {
              Shiny.setInputValue('%s', r + 1, {priority: 'event'});
            }
          ", session$ns('selected_row')))
        ) |>
        rhandsontable::hot_rows(rowHeights = 28) |>
        rhandsontable::hot_cols(manualColumnResize = TRUE)
    })
    
    # ── Table row click → select + pan map ───────────────────────────────────
    observeEvent(input$selected_row, ignoreInit = TRUE, {
      idx <- as.integer(input$selected_row)
      lm  <- rv$landmarks
      req(!is.na(idx), idx >= 1, idx <= nrow(lm))
      
      sel_id <- lm$landmark_id[idx]
      selected_id(sel_id)
      
      leaflet::leafletProxy('map', session = session) |>
        leaflet::setView(
          lng  = lm$lon[idx],
          lat  = lm$lat[idx],
          zoom = 13
        )
    })
    
    # ── Table name edit → update rv ───────────────────────────────────────────
    observeEvent(input$landmark_table, ignoreInit = TRUE, ignoreNULL = TRUE, {
      if (isTRUE(updating_table())) return()
      
      edited <- rhandsontable::hot_to_r(input$landmark_table)
      req(!is.null(edited), nrow(edited) == nrow(rv$landmarks))
      
      if (!identical(edited$Name, rv$landmarks$landmark_name)) {
        rv$landmarks$landmark_name <- edited$Name
        landmarks_submitted_to_db(FALSE)
      }
    })
    
    # ── Delete row ────────────────────────────────────────────────────────────
    observeEvent(input$delete_row, ignoreInit = TRUE, ignoreNULL = TRUE, {
      idx <- as.integer(input$delete_row)
      lm  <- rv$landmarks
      req(!is.na(idx), idx >= 1, idx <= nrow(lm))
      
      del_id       <- lm$landmark_id[idx]
      rv$landmarks <- lm[-idx, , drop = FALSE]
      landmarks_submitted_to_db(FALSE)
      
      if (!is.null(selected_id()) && identical(selected_id(), del_id)) {
        selected_id(NULL)
      }
    })
    
    # ── Continue → Campaign Scope ──────────────────────────────────────────────────
    
    .do_continue_to_scope <- function() {
      # Every district goes through Campaign Scope -- a 'full' district
      # starts there with the whole district In Scope, and every district
      # gets the in-scope population prompt on submit (see mod_campaign_
      # scope_tab.R). A scope that's already locked is sent on to
      # Facilities by server.R's tab redirect.
      next_tab <- 'tab_campaign_scope'
      shinyjs::runjs(paste0("$('#main_tabs a[data-value=",
                            '"', next_tab, '"',
                            "]').tab('show');"))
    }
    
    .do_submit_and_continue_landmarks <- function() {
      if (!is.null(submit_stage_fn)) {
        # Stay on this step if the save failed (its error is already shown).
        if (isFALSE(submit_stage_fn('landmarks', list(landmarks = rv$landmarks)))) return(invisible(NULL))
        landmarks_submitted_to_db(TRUE)
      }
      .do_continue_to_scope()
    }
    
    observeEvent(input$continue, {
      has_landmarks <- nrow(rv$landmarks) > 0
      if (has_landmarks && !isTRUE(landmarks_submitted_to_db())) {
        showModal(modalDialog(
          title     = 'Unsaved landmark edits',
          size      = 's', easyClose = FALSE, footer = NULL,
          div(style = 'font-size:13px;color:#475569;margin-bottom:16px;',
              'You have landmarks that have not been submitted to the database. Submit them now to keep your work, or continue without saving.'),
          div(style = 'display:flex;gap:8px;justify-content:flex-end;flex-wrap:wrap;',
              actionButton(session$ns('lm_continue_cancel'),       'Cancel',                  class = 'btn btn-default'),
              actionButton(session$ns('lm_continue_without_save'), 'Continue without saving', class = 'btn btn-default'),
              actionButton(session$ns('lm_submit_and_continue'),   'Submit & Continue',       class = 'btn btn-primary',
                           style = 'font-weight:600;')
          )
        ))
        return()
      }
      .do_continue_to_scope()
    }, ignoreInit = TRUE)
    
    observeEvent(input$lm_continue_cancel, {
      removeModal()
    }, ignoreInit = TRUE)
    
    observeEvent(input$lm_continue_without_save, {
      removeModal()
      .do_continue_to_scope()
    }, ignoreInit = TRUE)
    
    observeEvent(input$lm_submit_and_continue, {
      removeModal()
      .do_submit_and_continue_landmarks()
    }, ignoreInit = TRUE)
    
    # ── Return ────────────────────────────────────────────────────────────────
    list(
      landmarks_r           = reactive(rv$landmarks)
    )
  })
}