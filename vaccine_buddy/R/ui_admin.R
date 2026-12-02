# =============================================================================
# ui_admin.R -- admin app, in the health area adjuster's layout and look
# (www/styles.css, header bar with tab buttons, grey left sidebar), behind
# the adjuster-style login screen (mod_auth.R) with this app's own accounts.
#
# A tool for quickly getting missed places to supervisors during a
# campaign, for users with little training -- not an analysis dashboard.
# Everything is per campaign + district (selected top right), in three
# steps, each leading to the next:
#   1 Find missed places   dates -> GTS targeted areas not visited (R/gts.R)
#                          -> paint cells missed / visited -> check -> save
#   2 Check supervisors    who gets each health area's list -> continue
#   3 Send                 WhatsApp click-to-send per supervisor with the
#                          health area's Google My Maps link
# Messages are prepared automatically for the newest saved list.
# Coverage figures (share visited, population reached) are deliberately
# never shown; only missed places and the approximate children in each.
# Admin page (admins only): users, each campaign's teams (ignored or not)
# and settings.
#
# Only campaigns linked to a GTS round (data/gts_grids/rounds.csv) can be
# searched. Local place names still come from ODK (status and "Check for new
# place names" on the Find tab). The older 100 m WorldPop analysis
# (analysis.R), the Vaccine Buddy tracks in ODK and the other ways of sending (places list, supervisor app link,
# PDF maps -- prepare_messages() still takes them) stay in the code, out of
# the screens.
# =============================================================================

# styles.css hides DataTables paging/search chrome (as in the adjuster), so
# tables show every row in a scroll box instead of pages.
DT_OPTS <- list(paging = FALSE, scrollY = '40vh', scrollX = TRUE, dom = 't')

# GTS targeted areas on the Find map: missed, visited (a valid team GPS
# point inside), or not visited but left out (taken off by hand, or in a
# health area with no team GPS)
CELL_STYLE <- list(
  missed  = list(color = '#7f1d1d', weight = 0.8, opacity = 0.9, fillColor = '#dc2626', fillOpacity = 0.45),
  visited = list(color = '#15803d', weight = 0.4, opacity = 0.6, fillColor = '#22c55e', fillOpacity = 0.15),
  off     = list(color = '#94a3b8', weight = 0.4, opacity = 0.7, fillColor = '#94a3b8', fillOpacity = 0.05)
)

# "ELDAS HC T3 (60 m away)" -- the vaccination team whose GPS track came
# closest to a missed place (or its mapped team area, where there is one)
.team_closest <- function(pl) {
  ifelse(pl$team_source %in% 'nearest carrier' & !is.na(pl$team_dist_m),
         sprintf('%s (%s m away)', team_label(pl$assigned_team), format(round(pl$team_dist_m), big.mark = ',')),
         team_label(pl$assigned_team))
}

# The analysis settings admins can change (Admin page): setting = label.
# Everything else in DEFAULT_PARAMS is fixed.
# The district pickers, one on each page that works on one district (kept the same)
DISTRICT_INPUTS <- c('district_rec', 'district_send')

PARAM_UI <- c(
  label_max_m = 'Describe each missed cell from a landmark (health facility, IDP site, local place name) within this distance (m)'
)

# A team's role, as shown on the Admin page
.role_label <- function(role, health_area) {
  ifelse(role == 'ignore', 'Ignored – not a vaccination team',
         ifelse(role == 'no_area', 'Not part of a health area',
                ifelse(is.na(health_area), 'Not matched – where it worked most', health_area)))
}


admin_ui <- function() {
  # One tab = sidebar (first column, grey in styles.css) + main panel
  tab_layout <- function(sidebar, ...) fluidRow(column(3, div(style = 'padding: 12px 14px;', sidebar)), column(9, div(style = 'padding: 12px 16px;', ...)))
  step <- function(icon_name, title, ...) div(class = 'step', div(class = 'step-h', span(class = 'step-n', icon(icon_name)), title), ...)
  # A section folded away until clicked
  more <- function(title, ...) tags$details(class = 'more', tags$summary(title), div(style = 'margin-top: 6px;', ...))

  fluidPage(
    shinyjs::useShinyjs(),
    tags$head(
      tags$link(rel = 'stylesheet', type = 'text/css', href = 'styles.css'),
      tags$style(HTML("
        #header-right .form-group { margin: 0; }
        #header-right .hdr-sel { display: flex; flex-direction: column; }
        #header-right .hdr-sel span { font-size: 10px; color: #94a3b8; line-height: 1.2; }
        #header-right select { height: 26px; font-size: 12px; padding: 1px 6px; background: #273549; color: #f1f5f9; border: 1px solid #334155; }
        .step { margin-bottom: 16px; }
        .step-h { font-size: 13px; font-weight: 600; color: #0f172a; margin-bottom: 6px; display: flex; align-items: center; gap: 8px; }
        .step-n { display: inline-flex; width: 22px; height: 22px; border-radius: 50%; background: #0d9488; color: #fff;
                  font-size: 11px; align-items: center; justify-content: center; flex: none; }
        .hint { font-size: 12px; color: #475569; margin: 0 0 6px; }
        .summary { font-size: 14px; color: #0f172a; margin: 0 0 10px; }
        .summary .muted { color: #64748b; font-size: 12px; display: block; margin-top: 2px; }
        .track-bar { display: flex; flex-wrap: wrap; align-items: center; gap: 14px; margin-bottom: 6px; font-size: 12px; }
        .track-bar .shiny-input-container, .track-bar .checkbox { margin: 0; }
        .track-bar .radio-inline { padding: 3px 10px; border: 1px solid #cbd5e1; border-radius: 14px; margin: 0 4px 0 0; background: #fff; }
        .track-bar .radio-inline input { display: none; }
        .track-bar .radio-inline:has(input:checked) { background: #0d9488; border-color: #0d9488; color: #fff; }
        .brush-size { display: flex; align-items: center; gap: 4px; color: #64748b; font-size: 11px; }
        .brush-size .irs { margin-top: -14px; }
        .msg-preview { white-space: pre-wrap; font-family: inherit; font-size: 12px; background: #f8fafc; border: 1px solid #e2e8f0; }
        .data-box { padding: 8px; background: #fff; border: 1px solid #e2e8f0; border-radius: 4px; margin-bottom: 8px; }
        .callout { padding: 8px; background: #fffbeb; border: 1px solid #fcd34d; border-radius: 4px; margin-bottom: 8px; font-size: 12px; }
        .unsaved { font-size: 12px; color: #b45309; margin-bottom: 6px; }
        .mm-cell { display: flex; align-items: center; gap: 4px; }
        .mm-cell .mm-link { width: 190px; height: 24px; padding: 2px 6px; font-size: 11px; }
        .msg-panel { background: #fff; border: 1px solid #e2e8f0; border-radius: 4px; padding: 10px; position: sticky; top: 10px; }
        details.more { margin: 8px 0; font-size: 12px; }
        details.more summary { cursor: pointer; color: #0f766e; font-weight: 600; }
        .set-default { font-size: 10px; color: #b45309; margin-top: -10px; margin-bottom: 6px; }
        .adding.leaflet-container, .adding .leaflet-interactive { cursor: crosshair !important; }
        .add-hint { font-size: 12px; background: #ecfeff; border: 1px solid #67e8f9; border-radius: 4px; padding: 6px 10px; margin-bottom: 6px; }
        #admin_tabs { margin-bottom: 12px; }
      ")),
      tags$script(HTML("
        $(document).on('click', '.hdr-tab', function() {
          $('#main_tabs a[data-value=\"' + $(this).data('tab') + '\"]').tab('show');
        });
        $(document).on('shown.bs.tab', '#main_tabs a[data-toggle=\"tab\"]', function(e) {
          var val = $(e.target).data('value');
          $('.hdr-tab').removeClass('hdr-tab-active');
          $('.hdr-tab[data-tab=\"' + val + '\"]').addClass('hdr-tab-active');
          setTimeout(function() { window.dispatchEvent(new Event('resize')); }, 150);
        });
        // A file made by the server (a health area's My Maps file), saved by the browser
        Shiny.addCustomMessageHandler('save_text', function(m) {
          var a = document.createElement('a');
          a.href = URL.createObjectURL(new Blob([m.text], {type: m.type}));
          a.download = m.name; document.body.appendChild(a); a.click();
          setTimeout(function() { URL.revokeObjectURL(a.href); a.remove(); }, 1000);
        });
        // Missed places back on top of the Find map's other shapes
        Shiny.addCustomMessageHandler('places_front', function(m) {
          var w = HTMLWidgets.find('#an_map'); if (!w || !w.getMap()) return;
          var g = w.getMap().layerManager.getLayerGroup('places', false);
          if (g) g.eachLayer(function(l) { if (l.bringToFront) l.bringToFront(); });
        });
        // Painting missed places on the Find map (mechanics as the health
        // area adjuster's paint-app.js): the left button paints with a round
        // brush, the right button drags the map. On release the stroke -- its
        // path and the brush radius -- goes to input$paint_cells, and the
        // server picks the GTS cells it touched. State lives on each map
        // object, since the map is redrawn when the district changes.
        Shiny.addCustomMessageHandler('paint_mode', function(m) {
          var w = HTMLWidgets.find('#an_map'); if (!w || !w.getMap()) return;
          var map = w.getMap();
          var P = map._vbPaint;
          if (!P) {
            P = map._vbPaint = {on: false, down: false, path: [], last: null, stroke: null, pending: [], pan: null, size: 100,
                                brush: L.circle([0, 0], {radius: 50, color: '#222', weight: 1, opacity: 0.7, fillOpacity: 0.05, interactive: false})};
            var dab = function(ll) {
              P.path.push([ll.lng, ll.lat]); P.last = ll;
              L.circle(ll, {radius: P.size / 2, stroke: false, fillColor: P.erase ? '#64748b' : '#dc2626', fillOpacity: 0.35,
                            interactive: false}).addTo(P.stroke);
            };
            var box = map.getContainer();
            L.DomEvent.on(box, 'contextmenu', function(e) { if (P.on) L.DomEvent.preventDefault(e); });
            L.DomEvent.on(box, 'mousedown', function(e) {
              if (!P.on) return;
              if (e.button === 0) {
                P.down = true; P.path = []; P.stroke = L.layerGroup().addTo(map);
                dab(map.mouseEventToLatLng(e)); L.DomEvent.preventDefault(e);
              } else if (e.button === 2) { P.pan = {x: e.clientX, y: e.clientY}; L.DomEvent.preventDefault(e); }
            });
            map.on('mousemove', function(e) {
              if (!P.on) return;
              P.brush.setLatLng(e.latlng); if (!map.hasLayer(P.brush)) P.brush.addTo(map);
              // a dab every quarter brush (the server joins them into one line)
              if (P.down && map.distance(P.last, e.latlng) >= P.size / 4) dab(e.latlng);
            });
            L.DomEvent.on(document, 'mousemove', function(e) {
              if (!P.pan) return;
              map.panBy([P.pan.x - e.clientX, P.pan.y - e.clientY], {animate: false}); P.pan = {x: e.clientX, y: e.clientY};
            });
            L.DomEvent.on(document, 'mouseup', function(e) {
              if (e.button === 2) { P.pan = null; return; }
              if (e.button !== 0 || !P.down) return;
              P.down = false;
              P.pending.push(P.stroke);   // shown until the server has changed the cells
              Shiny.setInputValue('paint_cells', {path: P.path, radius: P.size / 2, nonce: Math.random()}, {priority: 'event'});
            });
          }
          if (m.clear) { var s = P.pending.shift(); if (s) map.removeLayer(s); return; }
          if ('erase' in m) P.erase = m.erase;   // mark cells visited instead of missed
          if (m.size) { P.size = m.size; P.brush.setRadius(m.size / 2); }
          if (m.on === undefined) return;
          P.on = m.on;
          if (m.on) { map.dragging.disable(); map.doubleClickZoom.disable(); }
          else {
            map.dragging.enable(); map.doubleClickZoom.enable(); P.down = false; P.pan = null;
            map.removeLayer(P.brush); P.pending.forEach(function(s) { map.removeLayer(s); }); P.pending = [];
          }
        });
        // The Find map's cells recoloured in place (missed / visited), by layerId
        Shiny.addCustomMessageHandler('cell_style', function(m) {
          var w = HTMLWidgets.find('#an_map'); if (!w || !w.getMap()) return;
          var lm = w.getMap().layerManager;
          var set = function(ids, st) { [].concat(ids || []).forEach(function(id) { var l = lm.getLayer('shape', id); if (l) l.setStyle(st); }); };
          set(m.missed, m.missed_style); set(m.visited, m.visited_style);
        });
      "))
    ),

    authUI('auth'),

    shinyjs::hidden(div(
      id = 'main_app',
      div(id = 'app-header',
          div(id = 'header-title',
              tags$span('Vaccine Buddy Follow-up', style = 'font-size: 14px; line-height: 1;'),
              tags$span('Coverage maps for health area supervisors', style = 'color: #0d9488; font-size: 14px; line-height: 1;')),
          div(id = 'header-tabs',
              tags$button(class = 'hdr-tab hdr-tab-active', `data-tab` = 'supervisors', '1  Recipients'),
              tags$button(class = 'hdr-tab', `data-tab` = 'send', '2  Send'),
              tags$button(class = 'hdr-tab', `data-tab` = 'analytics', icon('chart-line'), ' Analytics')),
          div(id = 'header-right',
              div(class = 'hdr-sel', span('Campaign'), selectInput('campaign', NULL, choices = NULL, width = '200px')),
              shinyjs::hidden(tags$button(id = 'hdr_admin', class = 'hdr-tab', `data-tab` = 'admin',
                                          style = 'align-self: center; border-radius: 4px; padding: 5px 12px;', icon('gear'), ' Admin')),
              uiOutput('who', inline = TRUE))),

      tabsetPanel(
        id = 'main_tabs', type = 'tabs', selected = 'supervisors',

        tabPanel('Recipients', value = 'supervisors', tab_layout(
          sidebar = tagList(
            step('map', 'District', selectInput('district_rec', NULL, choices = NULL, width = '100%')),
            step('user-check', 'Who gets the district message',
                 p(class = 'hint', 'Each one gets the district\'s message, with a map link for every health area, to forward to ',
                   'the health area supervisors. Add people (Type Person, with their WhatsApp number) and/or the district\'s ',
                   'WhatsApp group (Type Group, with the group\'s name). Right-click a row to add or delete rows. Changes save by themselves.'),
                 uiOutput('sup_copy_ui'),
                 actionButton('sup_continue', 'Continue to Send', class = 'btn btn-success', width = '100%', icon = icon('arrow-right'))),
            more('Fill in with Excel instead',
                 p(class = 'hint', 'Download this district\'s list, fill in each row (type Person or Group, name, WhatsApp number), then upload it.'),
                 downloadButton('sup_template', 'Download template', class = 'btn btn-default btn-sm', style = 'width: 100%;'),
                 div(style = 'height: 6px;'),
                 fileInput('sup_upload', NULL, accept = c('.xlsx', '.xls', '.csv'), width = '100%', buttonLabel = 'Upload...'))
          ),
          uiOutput('sup_checks'),
          rHandsontableOutput('sup_table')
        )),

        tabPanel('Send', value = 'send', tab_layout(
          sidebar = tagList(
            step('map', 'District', selectInput('district_send', NULL, choices = NULL, width = '100%')),
            step('globe', 'Team checks',
                 div(class = 'data-box', uiOutput('gts_status')),
                 div(class = 'mini-label', 'Up to campaign day'),
                 selectInput('send_upto', NULL, choices = NULL, width = '100%'),
                 actionButton('gts_fetch', 'Get latest checks', class = 'btn btn-primary', width = '100%', icon = icon('rotate')),
                 div(style = 'height: 8px;'),
                 uiOutput('send_run_info'),
                 more('Send an earlier one', selectInput('send_run', NULL, choices = NULL, width = '100%'))),
            step('envelope', 'Each WhatsApp message',
                 div(class = 'mini-label', 'Message'),
                 radioButtons('send_type', NULL, inline = TRUE,
                              choices = c('Team checks' = 'checks', 'Missed places' = 'missed'), selected = 'checks'),
                 conditionalPanel("input.send_type == 'checks'",
                   p(class = 'hint', 'Lists every health area of the district: teams that reported every day (and which ',
                     'did not), geo coverage so far, teams working mostly outside the district or their health area, ',
                     'and a link to its GTS map.')),
                 conditionalPanel("input.send_type == 'missed'",
                   p(class = 'hint', 'For the mop-up: lists every health area of the district with the number of GTS ',
                     'targeted areas not yet visited, its geo coverage so far, and a link to its GTS map.')),
                 div(class = 'mini-label', 'Language'),
                 radioButtons('send_lang', NULL, inline = TRUE, choices = MSG_LANGS, selected = 'en'))
          ),
          # One table, one row per health area, and the selected row's message on the right
          fluidRow(
            column(8,
                   uiOutput('send_progress'),
                   DTOutput('send_table')),
            column(4, div(class = 'msg-panel', uiOutput('send_preview'))))
        )),

        # Daily team checks per health area (R/ui_analytics.R)
        analytics_tab(tab_layout, step, more),

        # Admins only (the header button is shown, and every action checked
        # on the server, only for role = admin)
        tabPanel('Admin', value = 'admin', div(style = 'padding: 12px 16px;',
          tabsetPanel(
            id = 'admin_tabs', type = 'pills',

            tabPanel('Teams', value = 'teams',
              uiOutput('teams_hint'),
              rHandsontableOutput('teams_hot')),

            tabPanel('Users', value = 'users', div(style = 'max-width: 900px;',
              p(class = 'hint', 'Edit in the table, then click ', tags$b('Save changes'), '. To add someone, fill in a blank row ',
                '(with a password of at least 8 characters). Leave ', tags$b('New password'), ' blank to keep the current one. ',
                'Tick ', tags$b('Remove'), ' to remove someone. Admins can add users and change settings.'),
              rHandsontableOutput('users_hot'),
              actionButton('u_save', 'Save changes', class = 'btn btn-success', icon = icon('floppy-disk'), style = 'margin-top: 10px;'))),

            tabPanel('Settings', value = 'settings', div(style = 'max-width: 520px;',
              p(class = 'hint', 'Used every time anyone finds missed places, in every district. Saved lists keep the settings they were made with.'),
              uiOutput('settings_form'),
              div(style = 'display: flex; gap: 8px; margin-top: 8px;',
                  actionButton('set_save', 'Save settings', class = 'btn btn-primary', icon = icon('floppy-disk')),
                  actionButton('set_reset', 'Back to the defaults', class = 'btn btn-default', icon = icon('rotate-left')))))
          )
        ))
      )
    ))
  )
}

admin_server <- function(input, output, session, auth) {
  user <- reactive(auth$username %||% 'unknown')
  output$who <- renderUI(div(class = 'nav-user-av', title = auth$display_name %||% user(), toupper(substr(user(), 1, 2))))

  no_gts <- !nzchar(Sys.getenv('GTS_USER')) || !nzchar(Sys.getenv('GTS_PASSWORD'))
  if (is.null(adj_pool) || is.null(vb_pool) || no_gts) {
    showModal(modalDialog(title = 'Setup incomplete', easyClose = TRUE,
      tags$ul(if (is.null(adj_pool)) tags$li('Health area planning database not reachable (ADJ_DB_* in .env).'),
              if (is.null(vb_pool)) tags$li('Vaccine Buddy database not reachable (VB_DB_* in .env; run scripts/create_db.R).'),
              if (no_gts) tags$li('No GTS login (GTS_USER / GTS_PASSWORD in .env).'))))
  }

  # Analysis settings (changed on the Admin page)
  params_changed <- reactiveVal(0)
  params <- reactive({ params_changed(); vb_get_params() })

  # --- Campaign and district --------------------------------------------------------
  # Where this user left off: the campaign, district and days they last had
  # chosen (saved as they change, below; their search there comes back too)
  # -- else the newest campaign from its start date
  campaigns <- tryCatch(adj_get_campaigns(), error = function(e) data.frame(campaign_id = integer(0), campaign_name = character(0), start_date = as.Date(character(0))))
  last_view <- vb_get_last_view(isolate(user()))
  # Opens on the newest campaign linked to a GTS round (rounds.csv; now SIA
  # 2026 Round 1), whatever the user last had; their district and days come
  # back if it's the campaign they were on.
  gts_cid <- campaigns$campaign_id[vapply(campaigns$campaign_id, function(id) !is.null(gts_round_for(id)), logical(1))]
  resume_cid <- if (length(gts_cid)) gts_cid[1] else if (isTRUE(last_view$campaign_id %in% campaigns$campaign_id)) last_view$campaign_id else NULL
  if (!identical(as.integer(resume_cid), as.integer(last_view$campaign_id))) last_view$date_from <- last_view$date_to <- NA
  updateSelectInput(session, 'campaign', choices = setNames(campaigns$campaign_id, campaigns$campaign_name), selected = resume_cid)
  last_district <- last_view$district_name
  # the days, used once: when that campaign first opens
  view_dates <- if (!is.null(resume_cid) && !is.na(last_view$date_from) && !is.na(last_view$date_to)) c(last_view$date_from, last_view$date_to)

  campaign_id <- reactive({ req(input$campaign); as.integer(input$campaign) })
  campaign_name <- reactive(campaigns$campaign_name[campaigns$campaign_id == campaign_id()])

  areas <- reactive({
    cid <- campaign_id()
    withProgress(message = 'Loading health areas...', adj_load_campaign_cached(cid))
  })

  # The district: chosen on the Recipients or Send page (one picker on each,
  # kept the same); Analytics has its own drill-down
  dist_rv <- reactiveVal(NULL)
  for (id in DISTRICT_INPUTS) local({
    me <- id
    observeEvent(input[[me]], {
      v <- input[[me]]; req(nzchar(v))
      if (!identical(v, dist_rv())) dist_rv(v)
      for (o in setdiff(DISTRICT_INPUTS, me)) if (!identical(input[[o]], v)) updateSelectInput(session, o, selected = v)
    })
  })

  # The campaign's districts: those of its GTS targeted areas, else (not
  # linked to GTS) those with published health areas or a boundary
  observeEvent(list(areas(), gts()), {
    a <- areas(); g <- gts()
    d <- if (!is.null(g)) base::sort(base::unique(g$grid$district))
         else base::sort(base::unique(c(a$health_areas$district_name, a$districts$district_name)))
    keep <- isolate(dist_rv())
    sel <- if (isTRUE(keep %in% d)) keep else if (isTRUE(last_district %in% d)) last_district else if (length(d)) d[1] else NULL
    for (id in DISTRICT_INPUTS) updateSelectInput(session, id, choices = if (length(d)) d else c('No districts' = ''), selected = sel)
    dist_rv(sel)
    sd <- campaigns$start_date[campaigns$campaign_id == campaign_id()]
    if (!is.null(view_dates) && identical(campaign_id(), as.integer(resume_cid))) {
      updateDateRangeInput(session, 'dates', start = view_dates[1], end = view_dates[2])
      view_dates <<- NULL
    } else if (length(sd) && !is.na(sd)) updateDateRangeInput(session, 'dates', start = as.Date(sd), end = max(as.Date(sd), Sys.Date()))
  })
  district <- reactive({ req(dist_rv()); dist_rv() })

  # Saved a moment after any of them changes
  view_now <- debounce(reactive(list(campaign_id(), district(), input$dates)), 1000)
  observeEvent(view_now(), {
    v <- view_now(); dts <- if (length(v[[3]]) == 2) v[[3]] else as.Date(c(NA, NA))
    vb_set_last_view(user(), v[[1]], v[[2]], dts[1], dts[2])
  })

  # This district's slice of every layer
  areas_d <- reactive({
    a <- areas(); d <- district()
    lapply(a, function(x) if (is.null(x)) NULL else x[x$district_name == d, ])
  })
  # No health areas drawn for this district in this campaign: they come
  # from the team names in the GPS data instead
  no_map <- reactive({ h <- areas_d()$health_areas; is.null(h) || nrow(h) == 0 })

  # --- GTS round and targeted areas ------------------------------------------------
  # The campaign's GTS tracking round and the grid uploaded to it
  # (data/gts_grids/rounds.csv); NULL if the campaign isn't linked to one.
  gts <- reactive({
    r <- gts_round_for(campaign_id())
    if (is.null(r)) return(NULL)
    r$grid <- tryCatch(withProgress(message = 'Loading GTS targeted areas...', gts_grid(r$grid_file)),
                       error = function(e) { showNotification(conditionMessage(e), type = 'error', duration = NULL); NULL })
    if (is.null(r$grid)) NULL else r
  })
  # This district's targeted areas
  cells_d <- reactive({ g <- gts(); req(g); g$grid[g$grid$district == district(), ] })

  output$gts_status <- renderUI({
    g <- gts()
    if (is.null(g)) return(div(style = 'font-size: 11px; color: #b45309;',
      'This campaign is not linked to a GTS tracking round (data/gts_grids/rounds.csv), so it can\'t be searched.'))
    n <- sum(g$grid$district == (dist_rv() %||% ''))
    div(style = 'font-size: 11px; color: #475569;',
        'GTS tracking round ', tags$b(g$round_id), ': the team checks are computed on the server after each GPS copy from GTS (every 15 min). ',
        if (n) sprintf('%s targeted areas in %s.', format(n, big.mark = ','), dist_rv())
        else span(style = 'color: #b45309;', sprintf('No GTS targeted areas in %s.', dist_rv() %||% 'this district')))
  })

  # --- 1. Find missed places ------------------------------------------------------------
  # Find the GTS targeted areas with no valid team GPS point (R/gts.R),
  # paint cells missed or not by hand, then save. Every missed cell is a
  # missed place (no grouping); health areas with no valid team GPS at all
  # are left out (no one carried a Vaccine Buddy there).
  #
  # analysis(): source ('gts'), params, round_id, campaign_id, district,
  # date_from / date_to, cells (the district's grid cells), pts (GTS points
  # around the district), trk (pts as tracks), report, coverage (per health
  # area), found_missed (as found), missed (tgt_ids now).
  analysis <- reactiveVal(NULL)
  saved_run <- reactiveVal(NULL)        # run_id once these places are saved
  found <- reactiveVal(0)             # bumped by each new search (not by edits)

  # Missed cells stay the top map layer, so they can always be hovered and
  # clicked: after anything else is drawn (the map's own updates go first)
  places_to_front <- function() session$onFlushed(function() session$sendCustomMessage('places_front', list()), once = TRUE)

  # --- Saved automatically, picked up again ---------------------------------
  # Each search is saved once (work_sessions.base), and what's changed since
  # -- cells painted, the list saved, the tab -- a moment after each change
  # (edits). Opening a campaign + district this user worked on brings it back.
  work_edits <- reactive({
    an <- analysis(); req(an)
    list(missed = an$missed, saved_run = saved_run(), tab = input$main_tabs)
  })
  work_edits_later <- debounce(work_edits, 1500)
  observeEvent(work_edits_later(), {
    an <- isolate(analysis()); req(an)
    tryCatch(vb_save_work(user(), an$campaign_id, an$district, edits = work_edits_later()),
             error = function(e) message('[autosave] ', conditionMessage(e)))
  })

  first_open <- TRUE
  observeEvent(list(campaign_id(), district()), {
    analysis(NULL); saved_run(NULL)
    w <- tryCatch(vb_load_work(user(), campaign_id(), district()), error = function(e) { message('[resume] ', conditionMessage(e)); NULL })
    if (identical(w$base$source, 'gts')) {   # (work saved by the older 100 m analysis is not resumed)
      an <- w$base; e <- w$edits
      an$missed <- if (!is.null(e$missed)) e$missed else an$found_missed
      analysis(an); saved_run(e$saved_run)
      found(found() + 1)
      # its days -- except at sign-in, where the days the user last chose stay
      if (!first_open) updateDateRangeInput(session, 'dates', start = as.Date(an$date_from), end = as.Date(an$date_to))
      if (first_open && isTRUE(e$tab %in% c('supervisors', 'send'))) updateTabsetPanel(session, 'main_tabs', selected = e$tab)
      showNotification(sprintf('Picked up where you left off (saved %s).', format(lubridate::with_tz(w$updated_at, ODK_TZ), '%d %b %H:%M')),
                       type = 'message', duration = 5)
    }
    first_open <<- FALSE
  })
  observe({
    an <- analysis()
    shinyjs::toggle('brush_box', condition = !is.null(an))
    shinyjs::toggleState('save_run', !is.null(an))
  })

  # Find: the targeted areas no team visited (GTS's rule, R/gts.R)
  observeEvent(input$run, {
    req(input$dates)
    g <- gts()
    if (is.null(g)) return(showNotification('This campaign is not linked to a GTS tracking round, so it can\'t be searched.', type = 'warning'))
    cells <- cells_d()
    if (nrow(cells) == 0) return(showNotification(sprintf('There are no GTS targeted areas in %s.', district()), type = 'warning'))
    withProgress(message = 'Finding missed areas', value = 0, {
      tryCatch({
        pts <- gts_points(g$round_id, input$dates[1], input$dates[2], progress = function(i, n, day)
          setProgress(0.05 + 0.8 * (i - 1) / n, detail = sprintf('Loading team GPS: %s', format(day, '%d %b'))))
        if (nrow(pts) == 0) stop('GTS has no team GPS for these days. Check the dates.')
        # Ignored teams (Admin > Teams, e.g. FETP monitors)
        p <- apply_team_roles(params(), team_roles(pts$team_name, tryCatch(vb_get_team_roles(campaign_id()), error = function(e) NULL)))
        # The district's points: in its cells, or nearby (for the tracks)
        bb <- sf::st_bbox(cells); pad <- 0.01
        pts <- pts[pts$tgt_id %in% cells$tgt_id | (!is.na(pts$lon) & !is.na(pts$lat) &
                     pts$lon >= bb[['xmin']] - pad & pts$lon <= bb[['xmax']] + pad & pts$lat >= bb[['ymin']] - pad & pts$lat <= bb[['ymax']] + pad), ]
        setProgress(0.9, detail = 'Finding cells with no valid GPS point')
        f <- gts_find_missed(cells, pts, p$ignore_teams)
        if (!any(f$coverage$has_data))
          stop(sprintf('No valid team GPS points in %s on these days. Check the dates.', district()))
        # Only health areas where teams carried Vaccine Buddies
        with_data <- f$coverage$health_area[f$coverage$has_data]
        missed <- f$missed[cells$health_area[match(f$missed, cells$tgt_id)] %in% with_data]
        an <- list(source = 'gts', params = p, round_id = g$round_id, campaign_id = campaign_id(), district = district(),
                   date_from = input$dates[1], date_to = input$dates[2], cells = cells, pts = pts,
                   trk = gts_track_points(pts[!pts$team_name %in% p$ignore_teams, ]),
                   report = f$report, coverage = f$coverage, found_missed = missed, missed = missed)
        analysis(an); saved_run(NULL)
        found(found() + 1)
        # Saved straight away, replacing this user's earlier work here
        setProgress(0.95, detail = 'Saving')
        tryCatch(vb_save_work(user(), an$campaign_id, an$district, base = an,
                              edits = list(missed = an$missed, saved_run = NULL, tab = 'find')),
                 error = function(e) message('[autosave] ', conditionMessage(e)))
      }, error = function(e) showNotification(conditionMessage(e), type = 'error', duration = NULL))
    })
  })

  # Health area filter follows the analysed health areas
  observeEvent(list(found(), dist_rv()), {
    updateSelectInput(session, 'ha_filter', selected = 'all',
                      choices = c('All health areas' = 'all', if (!is.null(analysis())) ha_names()))
  })

  output$an_summary <- renderUI({
    an <- analysis()
    if (is.null(an)) return(p(class = 'summary', style = 'color: #64748b;',
                              'Choose the days on the left, then click ', tags$b('Find missed areas'), '.'))
    cov <- an$coverage
    no_data <- base::sort(cov$health_area[!cov$has_data])
    m <- an$cells[an$cells$tgt_id %in% an$missed, ]
    p(class = 'summary',
      if (nrow(m) == 0) tagList(tags$b('No missed areas'), sprintf(' in %s.', an$district))
      else tagList(tags$b(sprintf('%s missed %s', format(nrow(m), big.mark = ','), if (nrow(m) == 1) 'cell' else 'cells')),
                   sprintf(' in %s, with about %s children under 5.', an$district, .fmt_n(sum(m$u5_pop)))),
      span(class = 'muted', sprintf('GTS targeted areas with no valid team GPS point, %s to %s. Check them, paint cells on or off with the brush, then save.',
                                    format(as.Date(an$date_from), '%d %b'), format(as.Date(an$date_to), '%d %b'))),
      if (length(no_data)) span(class = 'muted', sprintf('No valid team GPS in %d health %s, so %s left out: %s.',
                                length(no_data), if (length(no_data) == 1) 'area' else 'areas',
                                if (length(no_data) == 1) 'it was' else 'they were', paste(no_data, collapse = ', '))))
  })

  # Map: base layers per district; the cells, tracks and highlights via proxy
  output$an_map <- renderLeaflet({
    a <- areas_d()
    m <- leaflet(options = leafletOptions(preferCanvas = TRUE)) |>
      # Same keyless basemaps as the adjuster (CARTO now needs an API key)
      addProviderTiles(providers$OpenStreetMap, group = 'OpenStreetMap') |>
      addProviderTiles(providers$Esri.WorldImagery, group = 'ESRI Satellite') |>
      addProviderTiles(providers$OpenTopoMap, group = 'Topo') |>
      addLayersControl(baseGroups = c('OpenStreetMap', 'ESRI Satellite', 'Topo'), options = layersControlOptions(collapsed = TRUE))
    cells <- tryCatch(cells_d(), error = function(e) NULL)
    outline <- if (!no_map()) a$health_areas else if (!is.null(cells) && nrow(cells)) cells else a$districts
    if (!is.null(outline) && nrow(outline) > 0) {
      bb <- sf::st_bbox(outline)
      m <- m |> fitBounds(bb[['xmin']], bb[['ymin']], bb[['xmax']], bb[['ymax']])
    }
    # Team areas (thin teal lines), under the health areas (dark)
    if (!is.null(a$team_areas) && nrow(a$team_areas) > 0)
      m <- addPolylines(m, data = sf::st_cast(a$team_areas, 'MULTILINESTRING'), color = '#0d7b88', weight = 1, opacity = 0.8,
                        label = ~sprintf('%s – %s', health_area, team_area))
    if (!no_map()) m <- addPolygons(m, data = a$health_areas, color = '#0f172a', weight = 2, fill = FALSE, label = ~health_area)
    # Only this district's SIA coordination sites / facilities a health area
    # is named after
    f <- a$facilities
    if (!is.null(f) && nrow(f) > 0)
      f <- f[f$polio_sia_coordination_site %in% 'Yes' | trimws(f$facility_name) %in% trimws(a$health_areas$health_area), ]
    m <- add_facilities(m, f, label_class = NULL)
    m |> addLegend('bottomright', colors = c(CELL_STYLE$missed$fillColor, CELL_STYLE$visited$fillColor, CELL_STYLE$off$color),
                   labels = c('Missed', 'Visited (GTS)', 'Not visited, left out'), opacity = 1)
  })

  # Every targeted area of the district, coloured missed / visited / left
  # out; painting recolours cells in place (cell_style), so this redraws
  # only for a new search or district.
  cell_state <- function(an) {
    visited <- an$cells$tgt_id %in% an$pts$tgt_id[an$pts$valid & !an$pts$team_name %in% an$params$ignore_teams]
    ifelse(an$cells$tgt_id %in% an$missed, 'missed', ifelse(visited, 'visited', 'off'))
  }
  observe({
    found(); areas_d()
    an <- isolate(analysis())
    proxy <- leafletProxy('an_map') |> clearGroup('cells')
    req(an)
    st <- cell_state(an)
    hover <- lapply(sprintf('<b>%s</b><br>%s, cell %s<br>~%s children under 5', htmltools::htmlEscape(an$cells$health_area),
                            htmltools::htmlEscape(an$cells$team_area), htmltools::htmlEscape(an$cells$cell_no), .fmt_n(an$cells$u5_pop)),
                    htmltools::HTML)
    for (k in names(CELL_STYLE)) {
      i <- which(st == k); if (!length(i)) next
      s <- CELL_STYLE[[k]]
      proxy <- addPolygons(proxy, data = an$cells[i, ], layerId = an$cells$tgt_id[i], group = 'cells', label = hover[i],
                           color = s$color, weight = s$weight, opacity = s$opacity, fillColor = s$fillColor, fillOpacity = s$fillOpacity)
    }
    places_to_front()
  })

  # Team GPS tracks over the searched days, in cyan. With a health area
  # chosen, the teams with valid GPS in it in magenta (their whole track),
  # on top of every other team's.
  observe({
    an <- analysis()
    proxy <- leafletProxy('an_map') |> clearGroup('tracks') |> removeControl('trk_legend')
    req(an, isTRUE(input$trk_show))
    pg <- an$trk
    if (is.null(pg) || nrow(pg) == 0) return()
    if (nzchar(ha_sel())) {
      cov <- an$coverage
      teams <- trimws(strsplit(cov$teams[cov$health_area == ha_sel()][1] %||% '', ',')[[1]])
      own <- pg$team_name %in% teams
      proxy <- add_tracks(proxy, pg[!own, ], an$params)
      proxy <- add_tracks(proxy, pg[own, ], an$params, line_color = TRACK_MINE_LINE, point_color = TRACK_MINE_POINT)
      proxy |> addLegend('bottomright', layerId = 'trk_legend', opacity = 1, colors = c(TRACK_POINT, TRACK_MINE_POINT),
                         labels = c('Team GPS track (other teams)', 'Team GPS track (teams with GPS in this health area)'))
    } else {
      proxy <- add_tracks(proxy, pg, an$params)
      proxy |> addLegend('bottomright', layerId = 'trk_legend', opacity = 1, colors = TRACK_POINT, labels = 'Team GPS track')
    }
    places_to_front()
  })

  # --- Paint cells missed or not ---------------------------------------------
  # The brush (above the map) paints over the targeted areas; each stroke
  # changes the cells it touches as soon as the mouse is let go.
  adding <- reactive(!is.null(analysis()) && isTRUE(input$brush %in% c('add', 'remove')))
  observeEvent(list(found(), input$main_tabs, dist_rv()), updateRadioButtons(session, 'brush', selected = 'off'))
  observe({
    on <- adding()
    shinyjs::toggleClass('an_map', 'adding', condition = on)
    session$sendCustomMessage('paint_mode', list(on = on, erase = identical(input$brush, 'remove'), size = input$brush_m %||% 100))
  })
  output$brush_hint <- renderUI(if (adding()) div(class = 'add-hint', icon('paintbrush'),
    if (identical(input$brush, 'remove')) ' Hold the left mouse button and paint over cells to take them off the list.'
    else ' Hold the left mouse button and paint over cells that were missed.',
    ' Drag with the right mouse button to move the map.'))

  observeEvent(input$paint_cells, {
    on.exit(session$sendCustomMessage('paint_mode', list(clear = TRUE)))
    an <- analysis(); req(an, adding())
    xy <- do.call(rbind, lapply(input$paint_cells$path, function(p) as.numeric(unlist(p))))
    req(is.matrix(xy), ncol(xy) == 2)
    epsg <- .utm_epsg(xy[1, 1], xy[1, 2])
    line <- if (nrow(xy) == 1) sf::st_point(xy[1, ]) else sf::st_linestring(xy)
    stroke <- sf::st_buffer(sf::st_transform(sf::st_sfc(line, crs = 4326), epsg), as.numeric(input$paint_cells$radius %||% 50))
    hit <- an$cells$tgt_id[lengths(sf::st_intersects(sf::st_transform(sf::st_geometry(an$cells), epsg), stroke)) > 0]
    if (length(hit) == 0) return(showNotification('Paint over the targeted areas (grid cells).', type = 'warning', duration = 3))
    remove <- identical(input$brush, 'remove')
    changed <- if (remove) intersect(hit, an$missed) else setdiff(hit, an$missed)
    if (length(changed) == 0) return()
    an$missed <- if (remove) setdiff(an$missed, changed) else c(an$missed, changed)
    analysis(an); saved_run(NULL)
    st <- cell_state(an)[match(changed, an$cells$tgt_id)]
    for (k in base::unique(st))
      session$sendCustomMessage('cell_style', list(missed = I(changed[st == k]), missed_style = CELL_STYLE[[k]]))
  })

  # Chosen health area, or '' for all
  ha_sel <- reactive({ h <- input$ha_filter %||% 'all'; if (identical(h, 'all')) '' else h })

  # Health area filter: zooms to the health area on the map (and outlines
  # it, where it's drawn), and limits the list to its missed cells (tracks
  # above follow it too).
  observe({
    a <- areas_d(); h <- ha_sel(); an <- isolate(analysis())
    proxy <- leafletProxy('an_map') |> clearGroup('ha_hl')
    cells <- if (!is.null(an)) an$cells else tryCatch(cells_d(), error = function(e) NULL)
    if (!nzchar(h)) {   # back to all health areas: show the whole district again
      whole <- if (!no_map()) a$health_areas else cells
      if (is.null(whole) || nrow(whole) == 0) return()
      bb <- sf::st_bbox(whole)
      return(proxy |> flyToBounds(bb[['xmin']], bb[['ymin']], bb[['xmax']], bb[['ymax']]))
    }
    poly <- if (!no_map()) a$health_areas[a$health_areas$health_area == h, ]
    if (!is.null(poly) && nrow(poly))
      proxy <- proxy |> addPolygons(data = poly, group = 'ha_hl', color = '#0d9488', weight = 4, fill = FALSE,
                                    options = pathOptions(interactive = FALSE))
    zoom_to <- if (!is.null(poly) && nrow(poly)) poly else if (!is.null(cells)) cells[cells$health_area == h, ]
    if (is.null(zoom_to) || nrow(zoom_to) == 0) return()
    bb <- sf::st_bbox(zoom_to)
    places_to_front()
    proxy |> flyToBounds(bb[['xmin']], bb[['ymin']], bb[['xmax']], bb[['ymax']])
  })

  # The missed cells the list shows (rows of an$cells), in grid order
  shown <- reactive({
    an <- analysis(); req(an)
    i <- which(an$cells$tgt_id %in% an$missed)
    h <- ha_sel()
    if (nzchar(h)) i <- i[an$cells$health_area[i] == h]
    i[order(an$cells$health_area[i], an$cells$tgt_id[i])]
  })

  # List <-> map: selecting a row outlines that cell on the map; clicking a
  # missed cell on the map selects its row (switching the health area
  # filter first if it's in another health area).
  observeEvent(input$an_places_rows_selected, {
    an <- analysis(); r <- input$an_places_rows_selected
    proxy <- leafletProxy('an_map') |> clearGroup('hl')
    req(an, length(r) == 1)
    o <- sf::st_geometry(an$cells)[shown()[r]]
    bb <- sf::st_bbox(sf::st_buffer(o, 0.003))
    proxy |>
      addPolygons(data = sf::st_sf(geometry = o), group = 'hl', color = '#facc15', weight = 5, fill = FALSE, opacity = 1,
                  options = pathOptions(interactive = FALSE)) |>
      flyToBounds(bb[['xmin']], bb[['ymin']], bb[['xmax']], bb[['ymax']])
  }, ignoreNULL = FALSE)

  pending_select <- reactiveVal(NULL)
  observeEvent(input$an_map_shape_click, {
    ev <- input$an_map_shape_click; an <- isolate(analysis())
    if (isolate(adding()) || is.null(an) || is.null(ev$id) || !ev$id %in% an$missed) return()   # painting, or not a missed cell
    i <- match(ev$id, an$cells$tgt_id)
    if (i %in% isolate(shown())) return(DT::selectRows(DT::dataTableProxy('an_places'), match(i, isolate(shown()))))
    pending_select(i)
    updateSelectInput(session, 'ha_filter', selected = an$cells$health_area[i])
  })
  observeEvent(shown(), {
    i <- pending_select()
    if (!is.null(i) && i %in% shown()) {
      session$onFlushed(function() DT::selectRows(DT::dataTableProxy('an_places'), match(i, isolate(shown()))), once = TRUE)
      pending_select(NULL)
    }
  })

  output$an_places <- renderDT({
    an <- analysis(); req(an)
    c_ <- sf::st_drop_geometry(an$cells)[shown(), ]
    tbl <- data.frame(`Health area` = c_$health_area, `Team area` = c_$team_area, Cell = c_$cell_no, `GTS ID` = c_$tgt_id,
                      Children = ifelse(c_$u5_pop < 10, round(c_$u5_pop), signif(c_$u5_pop, 2)),   # shown as ~1,100
                      check.names = FALSE)
    datatable(tbl, rownames = FALSE, selection = 'single', options = DT_OPTS) |>
      formatCurrency('Children', currency = '~', digits = 0)
  })

  # Landmarks for describing places: local place names, IDP sites, health facilities
  district_landmarks <- function(bb) {
    a <- areas_d()
    lm <- .landmarks(a$facilities, a$idp)
    local <- local_name_landmarks(tryCatch(vb_load_place_names(bb), error = function(e) NULL))
    if (is.null(local)) lm else if (is.null(lm)) local else rbind(local, lm)
  }

  observeEvent(input$save_run, {
    an <- analysis(); req(an)
    if (is.null(saved_run())) {
      run_id <- withProgress(message = 'Saving the missed places', value = 0.5, tryCatch({
        places <- gts_places(an$cells, an$missed, an$coverage, district_landmarks(sf::st_bbox(an$cells)), an$params,
                             pts = an$pts, ignore = an$params$ignore_teams)
        cov <- an$coverage
        cov$n_places <- if (is.null(places)) 0L else as.integer(table(factor(places$health_area, levels = cov$health_area)))
        vb_save_run(an$campaign_id, campaign_name(), an$district, an$date_from, an$date_to, an$params, an$report,
                    data.frame(moving_fast = !an$pts$valid, device_id = an$pts$device_id),
                    list(places = places, coverage = cov), user())
      }, error = function(e) { showNotification(paste('Could not save:', conditionMessage(e)), type = 'error', duration = NULL); NULL }))
      req(run_id)
      saved_run(run_id)
      runs_changed(runs_changed() + 1)
      showNotification('Saved. Check the supervisors, then continue to Send.', type = 'message')
    }
    updateTabsetPanel(session, 'main_tabs', selected = 'supervisors')
  })

  # --- 2. Check supervisors ------------------------------------------------------------
  # Saved lists of this district, newest first
  runs_changed <- reactiveVal(0)
  runs <- reactive({
    runs_changed()
    tryCatch(vb_get_runs(campaign_id(), district()), error = function(e) NULL)
  })

  # The district's health areas: drawn ones, or else the ones taken from
  # team names by the current (or the last saved) search
  ha_names <- reactive({
    if (!is.null(gts())) return(base::sort(base::unique(cells_d()$health_area)))
    if (!no_map()) return(base::sort(base::unique(areas_d()$health_areas$health_area)))
    an <- analysis()
    h <- if (!is.null(an)) an$coverage$health_area else {
      r <- runs()
      if (is.null(r) || nrow(r) == 0) NULL else tryCatch(vb_get_coverage(r$run_id[1])$health_area_name, error = function(e) NULL)
    }
    base::sort(base::unique(h))
  })

  # Who gets the district message: the district's people and/or its
  # WhatsApp group, stored as supervisors with health area '' (the whole
  # district); a group has phone 'group' (is_group()). One row each; rows
  # can be added and deleted (right-click); saved a moment after each edit.
  # The District column keeps an edit made just before a district change
  # from landing on the new district.
  SUP_COLS <- c('District', 'Type', 'Name', 'WhatsApp number')
  sup_load <- reactiveVal(0)   # bumped after copying or uploading: reload the table
  sup_stored <- reactive({
    sup_load()
    s <- tryCatch(vb_get_supervisors(campaign_id(), district()), error = function(e) NULL)
    s <- if (is.null(s)) s else s[s$health_area_name == '', ]
    d <- if (is.null(s) || nrow(s) == 0) data.frame(District = district(), Type = 'Person', Name = '', `WhatsApp number` = '', check.names = FALSE)
         else data.frame(District = district(), Type = ifelse(is_group(s$phone), 'Group', 'Person'), Name = s$supervisor_name,
                         `WhatsApp number` = ifelse(is_group(s$phone), '', s$phone), check.names = FALSE)
    d[order(d$Type != 'Group', d$Name), ]
  })
  output$sup_table <- renderRHandsontable({
    rhandsontable(sup_stored(), rowHeaders = NULL, stretchH = 'all', height = 400, contextMenu = TRUE) |>
      hot_col('District', readOnly = TRUE) |>
      hot_col('Type', type = 'dropdown', source = c('Person', 'Group'), strict = TRUE, allowInvalid = FALSE) |>
      hot_context_menu(allowRowEdit = TRUE, allowColEdit = FALSE)
  })
  # The table as it is now, as supervisors rows (health area '' = the district)
  sup_now <- reactive({
    req(input$sup_table)
    d <- hot_to_r(input$sup_table)
    d[] <- lapply(d, function(x) trimws(dplyr::coalesce(as.character(x), '')))
    # The table still shows another district (it hasn't re-drawn since the
    # district changed -- e.g. hidden while on the Send tab): nothing to save.
    # Saving it would switch off every recipient of the new district (30 Nov 2026).
    req(!any(nzchar(d$District) & d$District != district()))
    d$District[!nzchar(d$District)] <- district()   # rows just added
    data.frame(health_area_name = rep('', nrow(d)), supervisor_name = d$Name,
               phone = ifelse(d$Type == 'Group', 'group', d$`WhatsApp number`))
  })
  sup_last <- NULL
  observeEvent(sup_stored(), {
    d <- sup_stored()
    sup_last <<- data.frame(health_area_name = rep('', nrow(d)), supervisor_name = d$Name,
                            phone = ifelse(d$Type == 'Group', 'group', d$`WhatsApp number`))
  })
  .sup_key <- function(d) { r <- d[nzchar(d$supervisor_name) | nzchar(d$phone), ]
                            paste(sort(paste(r$supervisor_name, ifelse(is_group(r$phone), 'group', normalize_phone(r$phone)))), collapse = '|') }
  save_supervisors <- function(d) {
    if (identical(.sup_key(d), .sup_key(sup_last))) return(TRUE)
    tryCatch({
      vb_set_supervisors(campaign_id(), district(), d, user(), health_areas = '')
      sup_last <<- d
      # A phone stored differently from how it was typed (international form,
      # e.g. 0612... -> 252612...): show it as stored
      if (any(!is_group(d$phone) & normalize_phone(d$phone) != d$phone)) sup_load(sup_load() + 1)
      TRUE
    }, error = function(e) { showNotification(paste('Could not save:', conditionMessage(e)), type = 'error'); FALSE })
  }
  sup_paused <- debounce(sup_now, 1500)
  observeEvent(sup_paused(), save_supervisors(sup_paused()))

  # Complete recipients: a group with a name, or a person with a name and phone
  sup_ok <- function(d) nzchar(d$supervisor_name) & (is_group(d$phone) | nchar(normalize_phone(d$phone)) >= 11)
  output$sup_checks <- renderUI({
    line <- function(color, icon_name, text) div(style = sprintf('font-size: 12px; color: %s; margin-bottom: 10px;', color), icon(icon_name), ' ', text)
    d <- sup_now(); ok <- sup_ok(d)
    half <- (nzchar(d$supervisor_name) | nzchar(d$phone)) & !ok
    tagList(
      if (!any(ok)) line('#b45309', 'circle-info', sprintf('No one to send %s\'s message to yet.', district()))
      else line('#15803d', 'check', sprintf('%s\'s message goes to %d %s: %s.', district(), sum(ok), if (sum(ok) == 1) 'recipient' else 'recipients',
                                            paste(ifelse(is_group(d$phone[ok]), paste(d$supervisor_name[ok], '(group)'), d$supervisor_name[ok]), collapse = ', '))),
      if (any(half)) line('#b45309', 'circle-info', paste('Not complete, so not sent to (a person needs a name and WhatsApp number, a group a name):',
                                                         paste(d$supervisor_name[half], collapse = ', '))))
  })

  observeEvent(input$sup_continue, {
    if (!is.null(input$sup_table) && !save_supervisors(sup_now())) return()
    updateTabsetPanel(session, 'main_tabs', selected = 'send')
  })

  # While nothing is filled in: copy from the latest earlier campaign that
  # has supervisors for this district
  sup_source <- reactive({
    s <- tryCatch(vb_supervisor_campaigns(district()), error = function(e) NULL)
    s <- s[s$campaign_id != campaign_id() & s$campaign_id %in% campaigns$campaign_id, ]
    if (is.null(s) || nrow(s) == 0) return(NULL)
    s <- s[order(match(s$campaign_id, campaigns$campaign_id)), ][1, ]
    s$campaign_name <- campaigns$campaign_name[match(s$campaign_id, campaigns$campaign_id)]
    s
  })
  output$sup_copy_ui <- renderUI({
    src <- sup_source()
    if (is.null(src) || any(nzchar(sup_stored()$Name))) return(NULL)
    div(class = 'callout', sprintf('No supervisors saved for %s in this campaign yet.', district()),
        actionButton('sup_copy', sprintf('Copy %d from %s', src$n, src$campaign_name),
                     class = 'btn btn-default btn-sm', width = '100%', icon = icon('copy'), style = 'margin-top: 6px;'))
  })
  observeEvent(input$sup_copy, {
    n <- tryCatch(vb_copy_supervisors(sup_source()$campaign_id, campaign_id(), district(), user()), error = function(e) NA)
    sup_load(sup_load() + 1)
    showNotification(sprintf('Copied %s supervisors. Check the health area names still match.', n))
  })

  # Or with Excel: download the table, fill it in, upload it
  output$sup_template <- downloadHandler(
    filename = function() sprintf('recipients_%s_%s.xlsx', gsub('[^A-Za-z0-9]+', '_', district()), Sys.Date()),
    content = function(file) {
      d <- sup_stored()
      writexl::write_xlsx(list(Recipients = data.frame(type = d$Type, name = d$Name, whatsapp_number = d$`WhatsApp number`)), file)
    })
  observeEvent(input$sup_upload, {
    f <- input$sup_upload
    new <- tryCatch(
      if (grepl('[.]csv$', f$name, ignore.case = TRUE)) utils::read.csv(f$datapath, stringsAsFactors = FALSE, colClasses = 'character')
      else as.data.frame(readxl::read_excel(f$datapath, col_types = 'text')),
      error = function(e) NULL)
    if (!is.null(new)) names(new) <- tolower(trimws(names(new)))
    if (is.null(new) || !all(c('type', 'name', 'whatsapp_number') %in% names(new)))
      return(showNotification('Please use the downloaded template (columns type, name, whatsapp_number).', type = 'error'))
    grp <- tolower(trimws(dplyr::coalesce(new$type, ''))) == 'group'
    new <- data.frame(health_area_name = '', supervisor_name = trimws(dplyr::coalesce(new$name, '')),
                      phone = ifelse(grp, 'group', trimws(dplyr::coalesce(new$whatsapp_number, ''))))
    # the file replaces the district's list
    tryCatch(vb_set_supervisors(campaign_id(), district(), new, user(), health_areas = ''),
             error = function(e) showNotification(paste('Could not save:', conditionMessage(e)), type = 'error'))
    sup_load(sup_load() + 1)
    showNotification(sprintf('%d recipients loaded from the file.', sum(nzchar(new$supervisor_name))), type = 'message')
  })

  # --- 3. Send ------------------------------------------------------------------------------
  # Each "Get latest coverage" reads GTS's geocoverage for the district's
  # health areas (gts_geocoverage(), cumulative over the round so far) and
  # keeps it as a saved run (coverage only, no places), which the messages
  # and their send records hang on. (Missed places lists saved from the
  # hidden Find screen are not offered here.)
  cov_runs <- reactive({ r <- runs(); if (is.null(r)) r else r[r$source %in% 'gts_geocoverage', ] })
  observe({
    r <- cov_runs()
    ch <- if (is.null(r) || nrow(r) == 0) c('Nothing yet for this district' = '')
          else setNames(r$run_id, sprintf('Coverage as of %s (by %s)', format(lubridate::with_tz(r$created_at, ODK_TZ), '%d %b %H:%M'), r$created_by))
    updateSelectInput(session, 'send_run', choices = ch)   # newest selected
  })

  # Campaign days to choose from (day 1 to today); the default is today from
  # noon Somalia time, yesterday before (teams are still out in the morning)
  observe({
    g <- gts_round_for(campaign_id())
    if (is.null(g)) return(updateSelectInput(session, 'send_upto', choices = character(0)))
    now <- lubridate::with_tz(Sys.time(), ODK_TZ); today <- as.Date(now)
    last <- min(today, g$day1 + g$plan_days + 14)
    if (last < g$day1) return(updateSelectInput(session, 'send_upto', choices = character(0)))
    n <- as.integer(last - g$day1) + 1L
    def <- if (last == today && lubridate::hour(now) < 12) max(1L, n - 1L) else n
    updateSelectInput(session, 'send_upto', choices = setNames(seq_len(n), sprintf('Day %d (%s)', seq_len(n), format(g$day1 + seq_len(n) - 1, '%d %b'))),
                      selected = def)
  })

  # "Get latest checks": the team checks the server last computed (gts_analytics,
  # scripts/gts_analytics.R) summed up per health area of the district up to the
  # chosen day (ta_send_summary()), kept as a saved record the messages hang on.
  observeEvent(input$gts_fetch, {
    g <- gts()
    if (is.null(g)) return(showNotification('This campaign is not linked to a GTS tracking round.', type = 'warning'))
    upto <- as.integer(input$send_upto); req(!is.na(upto))
    rid <- withProgress(message = 'Loading the team checks and GTS geo coverage', value = 0.5, tryCatch({
      R <- vb_load_analytics(campaign_id())
      if (is.null(R)) stop('the server has not computed the team checks for this campaign yet.')
      r <- R$results[[district()]]
      if (is.null(r)) stop(sprintf('no team checks for %s (no team GPS or no targeted areas there).', district()))
      s <- ta_send_summary(r, upto)
      # geo coverage as GTS shows it (its own visited rule and areas), up to the chosen day
      gc <- gts_geocoverage(g, district(), g$day1 + upto - 1)
      k <- match(s$health_area, gc$health_area)
      s$cells <- gc$cells[k]; s$visited <- gc$visited[k]; s$geo_pct <- gc$geo_pct[k]
      cov <-data.frame(district_name = district(), health_area = s$health_area, team_area = '',
                        populated_cells = s$cells, visited_cells = s$visited, u5_pop = NA_real_, u5_pop_visited = NA_real_,
                        n_places = s$cells - s$visited, n_fixes = NA_integer_, n_devices = NA_integer_,
                        teams = '', has_data = s$has_data)
      sd <- campaigns$start_date[campaigns$campaign_id == campaign_id()]
      vb_save_run(campaign_id(), campaign_name(), district(), if (length(sd) && !is.na(sd)) as.Date(sd) else Sys.Date(),
                  g$day1 + upto - 1,
                  list(source = 'gts_geocoverage', tracking_round_id = g$round_id, upto = upto,
                       checks_computed_at = format(R$computed_at), ha_report = s), NULL,
                  data.frame(moving_fast = logical(0), device_id = character(0)), list(places = NULL, coverage = cov), user())
    }, error = function(e) { showNotification(paste('Could not load the team checks:', conditionMessage(e)), type = 'error', duration = NULL); NULL }))
    req(rid)
    runs_changed(runs_changed() + 1)
    session$onFlushed(function() updateSelectInput(session, 'send_run', selected = rid), once = TRUE)
  })

  send_refresh <- reactiveVal(0)
  # The chosen saved list -- only one of this campaign and district: just
  # after switching campaign or district, input$send_run can still hold the
  # previous one's list until the choices update
  run_id <- reactive({
    req(input$send_run)
    rid <- as.integer(input$send_run)
    req(rid %in% cov_runs()$run_id)
    rid
  })

  output$send_run_info <- renderUI({
    r <- cov_runs()
    if (is.null(r) || nrow(r) == 0)
      return(p(class = 'hint', 'No coverage read for this district yet: click Get latest coverage.'))
    x <- r[r$run_id %in% as.integer(input$send_run), ]
    if (nrow(x) == 0) x <- r[1, ]
    div(class = 'hint',
        tags$b(sprintf('Coverage as of %s', format(lubridate::with_tz(x$created_at, ODK_TZ), '%d %b %H:%M'))),
        sprintf(' (by %s)', x$created_by),
        if (x$run_id != r$run_id[1]) div(style = 'color: #b45309; margin-top: 4px;', 'This is an earlier one, not the newest.'))
  })

  # One district message per recipient (person or WhatsApp group): every
  # health area of the district with its My Maps link (district_message()).
  # Recipients already sent theirs keep it as sent. Returns the number of
  # messages, or NULL. (The older per-health-area messages --
  # supervisor_message(), with places list, supervisor page or PDF links --
  # are not offered on screen any more.)
  # The district message's health areas: data.frame(health_area, n_places,
  # has_data, url) for district_message()
  msg_areas <- function(rid, source = 'mymaps') {
    cov <- vb_get_coverage(rid); cov <- cov[cov$team_area_name == '', ]
    places <- vb_get_places(rid)
    n <- if (is.null(places)) rep(0L, nrow(cov)) else as.integer(table(factor(places$health_area_name, levels = cov$health_area_name)))
    url <- if (source == 'gts') { g <- gts(); if (is.null(g)) rep(NA_character_, nrow(cov)) else gts_map_link(g, district(), cov$health_area_name) }
           else { links <- vb_get_mymaps(rid); links$url[match(cov$health_area_name, links$health_area_name)] }
    out <- data.frame(health_area = cov$health_area_name, n_places = n, has_data = cov$has_data, url = url,
                      geo_pct = ifelse(cov$populated_cells > 0, 100 * cov$visited_cells / cov$populated_cells, NA_real_),
                      missed = as.integer(cov$populated_cells - cov$visited_cells))   # GTS targeted areas not visited
    # records from "Get latest checks" carry the per health area team checks
    rep <- tryCatch(jsonlite::fromJSON(vb_get_run(rid)$params)$ha_report, error = function(e) NULL)
    if (is.data.frame(rep) && nrow(rep)) {
      k <- match(out$health_area, rep$health_area)
      for (col in c('geo_pct', 'teams_expected', 'teams_all_days', 'missing', 'out_district', 'out_ha')) out[[col]] <- rep[[col]][k]
    }
    out
  }
  run_upto <- function(rid) tryCatch(as.integer(jsonlite::fromJSON(vb_get_run(rid)$params)$upto %||% NA), error = function(e) NA_integer_)
  prepare_messages <- function(rid) {
    tryCatch({
      run <- vb_get_run(rid)
      lang <- isolate(msg_opts())$lang; src <- isolate(msg_opts())$source; type <- isolate(msg_opts())$type
      sups <- vb_get_supervisors(campaign_id(), district())
      sups <- sups[sups$health_area_name == '' & sup_ok(sups), ]
      areas <- msg_areas(rid, src)
      existing <- vb_get_dispatches(rid)
      msgs <- lapply(seq_len(nrow(sups)), function(i) {
        s <- sups[i, ]
        tok <- existing$token[existing$supervisor_id == s$supervisor_id][1]
        if (is.na(tok)) tok <- new_token()
        data.frame(supervisor_id = s$supervisor_id, supervisor_name = s$supervisor_name, phone = s$phone, token = tok,
                   message = district_message(district(), run$data_to, areas, lang, src, run_upto(rid), type))
      })
      if (length(msgs)) vb_upsert_dispatches(rid, dplyr::bind_rows(msgs), user())
      send_refresh(send_refresh() + 1)
      nrow(sups)
    }, error = function(e) { showNotification(paste('Could not prepare the messages:', conditionMessage(e)), type = 'error'); NULL })
  }

  # Messages are kept ready whenever the Send tab is open (supervisors may
  # have changed since)
  # What goes in the messages (the sidebar's "What the message includes")
  # Only the Google My Maps link is offered on screen; the places list,
  # supervisor app link and PDF maps are still supported here.
  # GTS map links only. (The Google My Maps method -- msg_opts source
  # 'mymaps', its table columns and files -- stays in the code for later.)
  msg_opts <- reactive({
    src <- 'gts'
    list(list = 'none', app = FALSE, mymaps = identical(src, 'mymaps'), pdf = FALSE, attach = FALSE,
         map = list(size = 'A3', base = 'satellite', tracks = FALSE), lang = input$send_lang %||% 'en', source = src,
         type = input$send_type %||% 'checks')
  })
  observeEvent(list(input$main_tabs, input$send_run, msg_opts()), {
    req(input$main_tabs == 'send')
    prepare_messages(run_id())
  })
  # Maps are made only on asking, once the map options are set
  observeEvent(input$make_maps, {
    make_pdfs(run_id())
    prepare_messages(run_id())
  })


  # One row per health area of the list: its supervisor's message (if any)
  # and, sending with My Maps, its map link
  mm_changed <- reactiveVal(0)
  send_rows <- reactive({
    send_refresh(); mm_changed()
    rid <- run_id()
    cov <- vb_get_coverage(rid)
    cov <- cov[cov$team_area_name == '', ]
    list(ha = cov[order(cov$health_area_name), c('health_area_name', 'has_data', 'n_places', 'populated_cells', 'visited_cells')],
         d = vb_get_dispatches(rid), links = vb_get_mymaps(rid), sups = tryCatch(vb_get_supervisors(campaign_id(), district()), error = function(e) NULL),
         opt = msg_opts(), pdfs = vb_pdf_areas(rid), run = vb_get_run(rid), areas = msg_areas(rid, msg_opts()$source))
  })
  # The district message's dispatches (one per recipient)
  district_dispatches <- function(x) x$d[x$d$health_area_name %in% '', ]
  # Health areas with missed places still without a map link
  links_missing <- function(x) {
    if (identical(x$opt$source, 'gts')) return(x$areas$health_area[is.na(x$areas$url)])
    setdiff(isolate(mm_areas()), x$links$health_area_name[!is.na(x$links$url)])
  }

  # --- Sending with a Google My Maps link ---------------------------------------
  # My Maps has no API, so for each health area the operator imports the
  # app's KML file into a new My Maps map and pastes its share link back,
  # all from the health area's row: 1 file, 2 My Maps, 3 title, 4 link.
  run_places <- reactive(vb_get_places(run_id()))
  run_row <- reactive({ r <- runs(); r[r$run_id %in% run_id(), ] })
  # Health areas of the list with missed places, and their map titles
  mm_areas <- reactive({ pl <- run_places(); if (is.null(pl)) character(0) else base::sort(base::unique(pl$health_area_name)) })
  mm_title <- function(h) {
    r <- run_row()
    if (nrow(r) == 0) return(sprintf('Missed places – %s, %s', h, district()))
    sprintf('Missed places – %s, %s (%s to %s)', h, district(), format(as.Date(r$data_from[1]), '%d %b'), format(as.Date(r$data_to[1]), '%d %b %Y'))
  }
  mm_kml <- function(h) {
    pl <- run_places(); drawn <- areas_d()$health_areas
    ta <- areas_d()$team_areas
    places_kml(pl[pl$health_area_name == h, ], mm_title(h), ha_poly = if (!is.null(drawn)) drawn[drawn$health_area == h, ],
               ta_poly = if (!is.null(ta)) ta[ta$health_area == h, ])
  }
  # A row's file: made on request and handed to the browser to save
  observeEvent(input$mm_file, {
    h <- isolate(send_rows())$ha$health_area_name[as.integer(input$mm_file$i)]; req(h %in% mm_areas())
    session$sendCustomMessage('save_text', list(name = paste0(.file_part(mm_title(h)), '.kml'), text = mm_kml(h),
                                                type = 'application/vnd.google-earth.kml+xml'))
  })
  observeEvent(input$mm_link, {
    h <- isolate(send_rows())$ha$health_area_name[as.integer(input$mm_link$i)]; req(h %in% mm_areas())
    url <- trimws(input$mm_link$url %||% '')
    if (nzchar(url) && !grepl('^https?://', url)) url <- paste0('https://', url)
    if (nzchar(url) && !grepl('google\\.[a-z.]+/maps/d/|mymaps\\.google|maps\\.app\\.goo\\.gl|goo\\.gl/maps', url))
      return(showNotification('That doesn\'t look like a Google My Maps share link (it should contain google.com/maps/d/).', type = 'warning'))
    ok <- tryCatch({ vb_set_mymaps(run_id(), h, url, user()); TRUE },
                   error = function(e) { showNotification(paste('Could not save the link:', conditionMessage(e)), type = 'error'); FALSE })
    if (ok) { prepare_messages(run_id()); mm_changed(mm_changed() + 1) }
  })

  # Every team's GPS over the list's days around health area `h` (its
  # places `pa`, its drawn shape `ha_poly`), with a margin wider than a
  # printed map's, cleaned with the list's settings (saved lists don't keep
  # the GPS itself): list(lines = track_lines(), points), `mine` marking the
  # health area's own teams. NULL if none.
  area_tracks <- function(h, pa, ha_poly) tryCatch({
    run <- vb_get_run(run_id()); cov <- vb_get_coverage(run_id())
    teams <- trimws(strsplit(cov$teams[cov$team_area_name == '' & cov$health_area_name == h][1] %||% '', ',')[[1]])
    teams <- base::union(teams, stats::na.omit(pa$assigned_team))   # as on the supervisor's page
    bb <- sf::st_bbox(if (!is.null(ha_poly) && nrow(ha_poly)) ha_poly else pa)
    pad <- 0.15 * max(bb[['xmax']] - bb[['xmin']], bb[['ymax']] - bb[['ymin']]) + 0.005
    p <- utils::modifyList(DEFAULT_PARAMS, as.list(jsonlite::fromJSON(run$params)))
    pg <- gts_area_tracks(run$campaign_id, run$data_from, run$data_to, bb + c(-pad, -pad, pad, pad), unlist(p$ignore_teams))
    if (is.null(pg)) return(NULL)
    pg$mine <- pg$team_name %in% teams
    ln <- lapply(c(FALSE, TRUE), function(m) { l <- track_lines(pg[pg$mine == m, ], p); if (!is.null(l)) l$mine <- m; l })
    list(lines = do.call(rbind, Filter(Negate(is.null), ln)), points = pg)
  }, error = function(e) { message('[maps] tracks: ', conditionMessage(e)); NULL })

  # A health area's printed map of the list (exports.R)
  area_pdf <- function(h, file, size, basemap, tracks = FALSE) {
    pl <- run_places(); a <- areas_d(); drawn <- a$health_areas; r <- run_row()
    pa <- pl[pl$health_area_name == h, ]
    ha_poly <- if (!is.null(drawn)) drawn[drawn$health_area == h, ]
    trk <- if (tracks) area_tracks(h, pa, ha_poly)
    # Landmarks around its places: local place names, IDP sites, health facilities
    names_df <- tryCatch(vb_load_place_names(sf::st_bbox(pa)), error = function(e) NULL)
    lm <- .landmarks(a$facilities, a$idp)
    local <- local_name_landmarks(names_df)
    lm <- if (is.null(local)) lm else if (is.null(lm)) local else rbind(local, lm)
    places_pdf(pa, file,
               title = sprintf('Missed places – %s, %s', h, district()),
               subtitle = sprintf('From vaccination team GPS, %s to %s', format(as.Date(r$data_from), '%d %b'), format(as.Date(r$data_to), '%d %b %Y')),
               ha_poly = ha_poly, size = size, basemap = basemap, landmarks = lm, tracks = trk$lines, track_points = trk$points,
               # as on the app's map: SIA coordination sites and facilities a health area is named after
               facilities = if (!is.null(a$facilities) && nrow(a$facilities) > 0)
                 a$facilities[a$facilities$polio_sia_coordination_site %in% 'Yes' | trimws(a$facilities$facility_name) %in% trimws(drawn$health_area), ])
  }

  # --- The map (PDF) linked in, or attached to, each message ---------------------------
  # Made with the chosen map options on "Generate maps", once per list --
  # only health areas without one in those options yet -- then stored and
  # downloaded by supervisors from their ?t=<token>&pdf=1 link.
  # Health areas whose stored map has the options `o`
  pdf_ready <- function(pdfs, o)
    pdfs$health_area_name[pdfs$page_size %in% o$size & pdfs$basemap %in% o$base & pdfs$tracks %in% o$tracks]
  make_pdfs <- function(rid) {
    o <- isolate(msg_opts())$map
    todo <- setdiff(mm_areas(), pdf_ready(vb_pdf_areas(rid), o))
    if (length(todo) == 0) return(invisible())
    d <- tempfile('pdf'); dir.create(d); on.exit(unlink(d, recursive = TRUE))
    withProgress(message = 'Making the PDF maps', value = 0, tryCatch({
      for (k in seq_along(todo)) {
        setProgress((k - 0.5) / length(todo), detail = todo[k])
        f <- file.path(d, sprintf('%d.pdf', k))
        area_pdf(todo[k], f, o$size, o$base, tracks = o$tracks)
        vb_save_pdf(rid, todo[k], f, o$size, o$base, o$tracks, user())
      }
    }, error = function(e) showNotification(paste('Could not make the maps:', conditionMessage(e)), type = 'error', duration = NULL)))
  }
  # The same maps as a zip, one per health area, to attach by hand while sending
  output$pdf_zip <- downloadHandler(
    filename = function() sprintf('maps_%s_%s.zip', .file_part(district()), format(as.Date(run_row()$data_to), '%Y%m%d')),
    content = function(file) {
      rid <- run_id()
      ready <- intersect(mm_areas(), pdf_ready(vb_pdf_areas(rid), msg_opts()$map))
      validate(need(length(ready) > 0, 'Generate the maps first.'))
      d <- tempfile('pdf'); dir.create(d); on.exit(unlink(d, recursive = TRUE))
      for (h in ready) {
        raw <- vb_get_pdf(rid, h)
        if (!is.null(raw)) writeBin(raw, file.path(d, sprintf('Missed_places_%s.pdf', .file_part(h))))
      }
      zip::zip(file, list.files(d, full.names = TRUE), mode = 'cherry-pick')
    })
  output$pdf_status <- renderUI({
    x <- send_rows(); has <- mm_areas()
    p(class = 'hint', sprintf('%d of %d health area maps ready.', sum(has %in% pdf_ready(x$pdfs, x$opt$map)), length(has)))
  })

  # --- Export files: shapefile -----------------------------------------
  output$exp_shp <- downloadHandler(
    filename = function() sprintf('missed_places_%s_%s.zip', .file_part(district()), format(as.Date(run_row()$data_to), '%Y%m%d')),
    content = function(file) {
      pl <- run_places(); req(pl)
      places_shapefile_zip(pl, file)
    })

  output$send_progress <- renderUI({
    x <- send_rows(); d <- district_dispatches(x)
    if (nrow(d) == 0) return(p(class = 'summary', style = 'color: #64748b;',
                               'No one to send to yet – add the district\'s recipients (step 2).'))
    if (identical(x$opt$source, 'gts')) return(p(class = 'summary', tags$b(sprintf('%d of %d sent', sum(!is.na(d$send_clicked_at)), nrow(d)))))
    p(class = 'summary', tags$b(sprintf('%d of %d sent', sum(!is.na(d$send_clicked_at)), nrow(d))),
      span(class = 'muted', sprintf(
        '%d of %d My Maps links added. In My Maps: Create a new map, Import the file, paste the title, then Share with Anyone with the link.',
        sum(mm_areas() %in% x$links$health_area_name), length(mm_areas()))))
  })

  # One row per health area: its missed places and the steps to make its My Maps map
  send_tbl <- function(x) {
    h <- x$ha$health_area_name; i <- seq_along(h)
    mm <- !identical(x$opt$source, 'gts')
    url <- x$links$url[match(h, x$links$health_area_name)]
    with_places <- h %in% isolate(mm_areas())
    out <- if (mm) data.frame(`Health area` = h, `Missed places` = ifelse(!x$ha$has_data %in% TRUE, 'No team GPS data', as.character(x$ha$n_places)),
                              check.names = FALSE)
           else data.frame(`Health area` = h, `Geo coverage` = ifelse(!x$ha$has_data %in% TRUE, 'No Vaccine Buddy data received',
                                                                     paste0(fmt_geo(100 * x$ha$visited_cells / x$ha$populated_cells), '%')),
                           check.names = FALSE)
    if (!mm) {   # GTS: the health area's live map, or why it has none yet
      g <- x$areas$url[match(h, x$areas$health_area)]
      out$`GTS map` <- ifelse(is.na(g), '<span style="color: #b45309;">GTS ID not known yet</span>',
                              sprintf('<a class="btn btn-default btn-xs" href="%s" target="_blank" onclick="event.stopPropagation();">Open</a>',
                                      htmltools::htmlEscape(g, attribute = TRUE)))
    }
    if (mm) {
      js_str <- function(s) as.character(jsonlite::toJSON(s, auto_unbox = TRUE))
      act <- function(input, k) sprintf("event.stopPropagation(); Shiny.setInputValue('%s', {i: %d, nonce: Math.random()}, {priority: 'event'})", input, k)
      out$`1. File` <- ifelse(with_places, sprintf('<button class="btn btn-default btn-xs" onclick="%s"><i class="fa fa-download"></i></button>', act('mm_file', i)), '')
      # (My Maps has no address that creates a map directly: its home page's "Create a new map" button does)
      out$`2. My Maps` <- ifelse(with_places, '<a class="btn btn-default btn-xs" href="https://www.google.com/maps/d/" target="_blank" onclick="event.stopPropagation();">Open</a>', '')
      out$`3. Title` <- ifelse(with_places, sprintf('<button class="btn btn-default btn-xs" title="%s" onclick="event.stopPropagation(); navigator.clipboard.writeText(%s); this.innerText = \'Copied\';">Copy</button>',
                                                    htmltools::htmlEscape(vapply(h, mm_title, ''), attribute = TRUE), htmltools::htmlEscape(vapply(vapply(h, mm_title, ''), js_str, ''), attribute = TRUE)), '')
      out$`4. Share link` <- ifelse(with_places, sprintf(
        '<div class="mm-cell">%s<input type="url" class="form-control mm-link" value="%s" placeholder="Paste the share link" onclick="event.stopPropagation();" onchange="Shiny.setInputValue(\'mm_link\', {i: %d, url: this.value, nonce: Math.random()}, {priority: \'event\'})"></div>',
        ifelse(is.na(url), '', '<i class="fa fa-circle-check" style="color: #16a34a;"></i>'), htmltools::htmlEscape(ifelse(is.na(url), '', url), attribute = TRUE), i), '')
    }
    out
  }

  # A new table per list and method; later changes (a link pasted, a message
  # sent) only swap its data, so the selected row and scroll position stay
  output$send_table <- renderDT({
    run_id(); msg_opts()$mymaps
    tbl <- send_tbl(isolate(send_rows()))
    html <- c('GTS map', '1. File', '2. My Maps', '3. Title', '4. Share link')
    datatable(tbl, rownames = FALSE, escape = setdiff(names(tbl), html), selection = 'single',
              options = modifyList(DT_OPTS, list(scrollY = 'calc(100vh - 210px)',
                                                 columnDefs = list(list(orderable = FALSE, targets = which(names(tbl) %in% html) - 1)))))
  })
  observeEvent(send_rows(), {
    DT::replaceData(DT::dataTableProxy('send_table'), send_tbl(send_rows()), rownames = FALSE,
                    resetPaging = FALSE, clearSelection = 'none')
  }, ignoreInit = TRUE)

  observeEvent(input$sent_click, {
    vb_mark_sent(input$sent_click$id)
    send_refresh(send_refresh() + 1)
  })

  # On the right: who gets the district message, a Send button each (once
  # every health area has its map link), and the message in the language
  # chosen in the sidebar
  output$send_preview <- renderUI({
    x <- send_rows(); d <- district_dispatches(x)
    if (nrow(d) == 0) return(tagList(div(class = 'rightbar-title', 'District message'),
      p(class = 'hint', 'No recipients yet. ', tags$a(href = '#', onclick = "$('.hdr-tab[data-tab=supervisors]').click(); return false;",
                                                       'Add the district\'s people or WhatsApp group'), '.')))
    d <- d[order(!is_group(d$phone), d$supervisor_name), ]
    miss <- links_missing(x)
    btn <- function(k) {
      g <- is_group(d$phone[k])
      sent <- !is.na(d$send_clicked_at[k])
      label <- if (g) sprintf('Send to group: %s', d$supervisor_name[k]) else sprintf('Send to %s', d$supervisor_name[k])
      div(style = 'margin-bottom: 6px;',
          tags$a(class = 'btn btn-success btn-sm', style = 'width: 100%; text-align: left; white-space: normal;', target = '_blank',
                 href = wa_link(d$phone[k], d$message[k]),
                 onclick = sprintf("Shiny.setInputValue('sent_click', {id: %d, nonce: Math.random()}, {priority: 'event'})", d$dispatch_id[k]),
                 icon('whatsapp'), ' ', label, if (sent) ' (again)'),
          div(style = 'font-size: 11px; color: #64748b;',
              if (g) sprintf('WhatsApp asks which chat: choose the group "%s". ', d$supervisor_name[k]) else d$phone[k],
              if (sent) sprintf(' – sent %s', format(lubridate::with_tz(d$send_clicked_at[k], ODK_TZ), '%d %b %H:%M'))))
    }
    tagList(
      div(class = 'rightbar-title', sprintf('District message – %s', district())),
      if (length(miss)) div(class = 'callout',
        if (identical(x$opt$source, 'gts'))
          sprintf('No GTS map link yet for %d health %s (their GTS ID isn\'t known yet): %s. Run scripts/fetch_gts_area_ids.R, or switch to Google My Maps.',
                  length(miss), if (length(miss) == 1) 'area' else 'areas', paste(miss, collapse = ', '))
        else sprintf('Add the My Maps link for %d more health %s first: %s.', length(miss),
                     if (length(miss) == 1) 'area' else 'areas', paste(miss, collapse = ', ')))
      else lapply(seq_len(nrow(d)), btn),
      tags$pre(class = 'msg-preview', style = 'margin-top: 8px;', d$message[1]))
  })
  # --- Admin: users and analysis settings (admins only) ----------------------------------
  is_admin <- reactive(identical(auth$role, 'admin'))
  observe(if (is_admin()) shinyjs::show('hdr_admin') else shinyjs::hide('hdr_admin'))

  output$settings_form <- renderUI({
    req(is_admin())
    p <- params()
    tagList(lapply(names(PARAM_UI), function(k) div(
      div(class = 'mini-label', PARAM_UI[[k]]),
      numericInput(paste0('set_', k), NULL, p[[k]], min = 0, width = '100%'),
      if (!identical(as.numeric(p[[k]]), as.numeric(DEFAULT_PARAMS[[k]])))
        div(class = 'set-default', sprintf('Changed – the default is %s', DEFAULT_PARAMS[[k]])))))
  })

  observeEvent(input$set_save, {
    req(is_admin())
    new <- lapply(setNames(nm = names(PARAM_UI)), function(k) {
      v <- input[[paste0('set_', k)]]
      if (is.numeric(v) && length(v) == 1 && !is.na(v) && v >= 0) v else NA
    })
    problem <- if (anyNA(unlist(new))) 'Please enter a number (0 or more) in every box.'
      else NULL
    if (!is.null(problem)) return(showNotification(problem, type = 'error'))
    ok <- tryCatch({ vb_save_params(new, user()); TRUE },
                   error = function(e) { showNotification(paste('Could not save:', conditionMessage(e)), type = 'error'); FALSE })
    if (ok) { params_changed(params_changed() + 1); showNotification('Settings saved. They apply the next time missed places are found.', type = 'message') }
  })

  observeEvent(input$set_reset, {
    req(is_admin())
    ok <- tryCatch({ vb_save_params(DEFAULT_PARAMS, user()); TRUE },
                   error = function(e) { showNotification(paste('Could not save:', conditionMessage(e)), type = 'error'); FALSE })
    if (ok) { params_changed(params_changed() + 1); showNotification('Settings are back to the defaults.', type = 'message') }
  })

  # Teams of the campaign (selected top right), from the Vaccine Buddy GPS:
  # one row per team, in the district where it logged most GPS (or the one
  # an admin set), belonging to the health area its name gives unless an
  # admin sets otherwise. Edited in the table, saved a moment after each
  # change. Loaded only when an admin opens this page.
  campaign_days <- reactive({
    sd <- campaigns$start_date[campaigns$campaign_id == campaign_id()]
    if (length(sd) == 0 || is.na(sd)) return(c(Sys.Date() - 60, Sys.Date()))
    later <- campaigns$start_date[!is.na(campaigns$start_date) & campaigns$start_date > sd]
    # a week before it starts, until the next campaign starts
    c(as.Date(sd) - 7, if (length(later)) min(later) - 1 else max(as.Date(sd) + 60, Sys.Date()))
  })
  team_squares <- reactive({
    req(is_admin(), identical(input$main_tabs, 'admin'), identical(input$admin_tabs, 'teams'))
    days <- campaign_days(); g <- gts()
    if (is.null(g)) return(withProgress(message = 'Loading teams...', vb_team_squares(days[1], days[2])))
    # GTS: from the campaign's start to today
    sd <- campaigns$start_date[campaigns$campaign_id == campaign_id()]
    from <- if (length(sd) && !is.na(sd)) as.Date(sd) else Sys.Date() - 7
    withProgress(message = 'Loading teams...', {
      pts <- gts_points(g$round_id, from, max(from, min(Sys.Date(), days[2])))
      pts <- pts[!is.na(pts$lon) & !is.na(pts$lat) & !is.na(pts$team_name), ]
      if (nrow(pts) == 0) data.frame(team_name = character(0), lon = numeric(0), lat = numeric(0), n = integer(0))
      else as.data.frame(dplyr::count(data.frame(team_name = pts$team_name, lon = round(pts$lon, 2), lat = round(pts$lat, 2)),
                                 team_name, lon, lat, name = 'n'))
    })
  })
  teams_changed <- reactiveVal(0)
  team_list <- reactive({
    sq <- team_squares()
    shapes <- adj_district_shapes(campaign_id())
    if (nrow(sq) == 0 || is.null(shapes)) return(NULL)
    hit <- sf::st_intersects(sf::st_as_sf(sq, coords = c('lon', 'lat'), crs = 4326), shapes)
    sq$district <- shapes$district_name[vapply(hit, function(i) if (length(i)) i[1] else NA_integer_, integer(1))]
    sq <- sq[!is.na(sq$district), ]
    if (nrow(sq) == 0) return(NULL)
    # one row per team: the district where it logged most GPS
    by <- as.data.frame(dplyr::summarise(dplyr::group_by(sq, team_name, district), n = sum(n), .groups = 'drop'))
    tot <- tapply(by$n, by$team_name, sum)
    by <- by[order(by$team_name, -by$n), ]
    by <- by[!duplicated(by$team_name), ]
    teams_changed()
    ov <- tryCatch(vb_get_team_roles(campaign_id()), error = function(e) NULL)
    j <- match(by$team_name, ov$team_name)
    district <- ifelse(!is.na(j) & !is.na(ov$district_name[j]), ov$district_name[j], by$district)
    # From its name: ignored / no health area / the drawn health area of its
    # district its name matches (else the name itself, where none are drawn)
    drawn <- areas()$health_areas
    def <- team_roles(by$team_name)
    def <- def[match(by$team_name, def$team_name), ]
    auto_ha <- vapply(seq_len(nrow(by)), function(i) {
      if (def$role[i] != 'area') return(NA_character_)
      h <- drawn$health_area[drawn$district_name == district[i]]
      if (length(h) == 0) return(team_ha_name(by$team_name[i]))
      b <- .name_match(by$team_name[i], h)
      if (length(b)) h[b[1]] else NA_character_
    }, character(1))
    set <- !is.na(j) & !ov$role[j] %in% 'auto'
    out <- data.frame(team_name = by$team_name, n_points = as.integer(tot[by$team_name]), district = district,
                      usual_district = by$district, auto_role = def$role, auto_ha = auto_ha, set = set)
    out$role <- ifelse(set, ov$role[j], out$auto_role)
    out$health_area <- ifelse(set, ov$health_area_name[j], out$auto_ha)
    out[order(out$district, out$team_name), ]
  })

  # What "Belongs to" offers: the campaign's health areas, labelled with
  # their district -- drawn ones, or for districts without, those the team
  # names give
  TEAM_AUTO <- 'From its name'; TEAM_NONE <- 'Not part of a health area'; TEAM_IGNORE <- 'Ignore – not a vaccination team'
  ha_options <- reactive({
    t <- team_list(); drawn <- areas()$health_areas
    o <- if (!is.null(drawn) && nrow(drawn)) data.frame(district = drawn$district_name, ha = drawn$health_area)
         else data.frame(district = character(0), ha = character(0))
    no_map <- t[!t$district %in% o$district & !is.na(t$auto_ha), ]
    o <- base::unique(rbind(o, data.frame(district = no_map$district, ha = no_map$auto_ha)))
    o <- o[order(o$district, o$ha), ]
    o$label <- sprintf('%s (%s)', o$ha, o$district)
    o
  })

  # The table as loaded
  teams_table <- reactive({
    t <- team_list(); req(t)
    data.frame(Team = t$team_name, `GPS points` = t$n_points, District = t$district,
               `Belongs to` = ifelse(!t$set, TEAM_AUTO, ifelse(t$role == 'no_area', TEAM_NONE, ifelse(t$role == 'ignore', TEAM_IGNORE,
                                     sprintf('%s (%s)', t$health_area, t$district)))),
               `Its name gives` = .role_label(t$auto_role, t$auto_ha), check.names = FALSE)
  })

  output$teams_hint <- renderUI({
    days <- campaign_days()
    p(class = 'hint', sprintf('Teams with GPS data in %s (%s to %s – change the campaign at the top right). ', campaign_name(),
                              format(days[1], '%d %b'), format(days[2], '%d %b %Y')),
      'Change a team\'s district or what it belongs to in the table; it saves by itself and applies the next time missed places are found.')
  })

  output$teams_hot <- renderRHandsontable({
    tb <- teams_table()
    districts <- base::sort(base::unique(c(areas()$districts$district_name, tb$District)))
    rhandsontable(tb, rowHeaders = NULL, stretchH = 'all', height = 600, contextMenu = FALSE) |>
      hot_col(c('Team', 'GPS points', 'Its name gives'), readOnly = TRUE) |>
      hot_col('District', type = 'dropdown', source = districts, strict = TRUE) |>
      hot_col('Belongs to', type = 'dropdown', source = c(TEAM_AUTO, TEAM_NONE, TEAM_IGNORE, ha_options()$label), strict = TRUE)
  })

  # Save the rows that changed since the table was loaded (or last saved).
  # Picking a health area also sets its district; moving a team to another
  # district drops a health area of the old one.
  teams_last <- NULL
  observeEvent(teams_table(), teams_last <<- teams_table())
  teams_edited <- debounce(reactive({ req(input$teams_hot); hot_to_r(input$teams_hot) }), 1000)
  observeEvent(teams_edited(), {
    req(is_admin(), teams_last)
    e <- teams_edited(); e <- e[e$Team %in% teams_last$Team, ]
    o <- teams_last[match(e$Team, teams_last$Team), ]
    changed <- which(e$District != o$District | e$`Belongs to` != o$`Belongs to`)
    if (length(changed) == 0) return()
    t <- team_list(); opts <- ha_options()
    ok <- tryCatch({
      for (k in changed) {
        b <- e$`Belongs to`[k]; dist <- e$District[k]
        role <- if (b == TEAM_AUTO) 'auto' else if (b == TEAM_NONE) 'no_area' else if (b == TEAM_IGNORE) 'ignore' else 'area'
        ha <- NA_character_
        if (role == 'area') {
          i <- match(b, opts$label); ha <- opts$ha[i]
          if (b != o$`Belongs to`[k]) dist <- opts$district[i]
          else if (dist != opts$district[i]) { role <- 'auto'; ha <- NA_character_ }
        }
        usual <- t$usual_district[match(e$Team[k], t$team_name)]
        dist_set <- if (identical(dist, usual)) NA_character_ else dist
        if (role == 'auto' && is.na(dist_set)) vb_set_team_role(campaign_id(), e$Team[k], NULL, user = user())
        else vb_set_team_role(campaign_id(), e$Team[k], role, ha, dist_set, user = user())
      }
      TRUE
    }, error = function(err) { showNotification(paste('Could not save:', conditionMessage(err)), type = 'error'); FALSE })
    if (ok) teams_changed(teams_changed() + 1)
  })

  # Users: edited in the table -- name, role, a new password, Remove -- with
  # two blank rows for adding people; Save changes checks and applies it all
  # (asking first if anyone is to be removed).
  users_changed <- reactiveVal(0)
  users <- reactive({ users_changed(); req(is_admin()); vb_list_users() })

  output$users_hot <- renderRHandsontable({
    u <- users()
    d <- data.frame(Username = c(u$username, '', ''), Name = c(u$display_name, '', ''),
                    Role = c(ifelse(u$role == 'admin', 'Admin', 'Regular'), 'Regular', 'Regular'),
                    `New password` = '', Remove = FALSE, check.names = FALSE)
    h <- rhandsontable(d, rowHeaders = NULL, stretchH = 'all', contextMenu = FALSE) |>
      hot_col('Role', type = 'dropdown', source = c('Regular', 'Admin'), strict = TRUE) |>
      hot_col('Remove', type = 'checkbox')
    # existing usernames can't be changed (that would make a new account)
    for (i in seq_len(nrow(u))) h <- hot_cell(h, i, 1, readOnly = TRUE)   # (column 1: Username)
    h
  })

  # What Save changes would do, or the first problem found
  users_plan <- function() {
    d <- hot_to_r(input$users_hot)
    d[] <- lapply(d, function(x) if (is.logical(x)) x %in% TRUE else trimws(dplyr::coalesce(as.character(x), '')))
    u <- users()
    d$Username <- tolower(d$Username)
    d <- d[nzchar(d$Username) | nzchar(d$Name) | nzchar(d$`New password`), ]
    d$existing <- d$Username %in% u$username
    d$role <- ifelse(d$Role == 'Admin', 'admin', 'user')
    old <- u[match(d$Username, u$username), ]
    remove <- d$Username[d$existing & d$Remove]
    save <- d[!d$Remove & (!d$existing | d$Name != old$display_name | d$role != old$role | nzchar(d$`New password`)), ]
    admins_after <- base::union(setdiff(u$username[u$role == 'admin'], c(remove, save$Username[save$role != 'admin'])),
                                save$Username[save$role == 'admin'])
    problem <-
      if (any(bad <- !grepl('^[a-z0-9._-]{2,}$', save$Username))) sprintf('Username %s: at least 2 characters, letters/numbers/. _ - only, no spaces.', save$Username[bad][1])
      else if (any(dup <- duplicated(d$Username))) sprintf('There is already a user called %s.', d$Username[dup][1])
      else if (any(!nzchar(save$Name))) 'Please give every user a name.'
      else if (any(!save$existing & nchar(save$`New password`) < 8)) 'New users need a password of at least 8 characters.'
      else if (any(nzchar(save$`New password`) & nchar(save$`New password`) < 8)) 'Passwords need at least 8 characters.'
      else if (user() %in% remove) 'You can\'t remove yourself.'
      else if (length(admins_after) == 0) 'There must be at least one admin.'
      else NULL
    list(save = save, remove = remove, problem = problem)
  }

  apply_users <- function(plan) {
    ok <- tryCatch({
      for (i in seq_len(nrow(plan$save)))
        vb_save_user(plan$save$Username[i], plan$save$Name[i], plan$save$role[i],
                     if (nzchar(plan$save$`New password`[i])) plan$save$`New password`[i] else NULL)
      for (x in plan$remove) vb_delete_user(x)
      TRUE
    }, error = function(e) { showNotification(paste('Could not save:', conditionMessage(e)), type = 'error'); FALSE })
    users_changed(users_changed() + 1)
    if (ok) showNotification(sprintf('Saved: %d added or changed, %d removed.', nrow(plan$save), length(plan$remove)), type = 'message')
  }

  pending_users <- reactiveVal(NULL)
  observeEvent(input$u_save, {
    req(is_admin(), input$users_hot)
    plan <- users_plan()
    if (!is.null(plan$problem)) return(showNotification(plan$problem, type = 'error'))
    if (nrow(plan$save) == 0 && length(plan$remove) == 0) return(showNotification('Nothing has changed.'))
    if (length(plan$remove) == 0) return(apply_users(plan))
    pending_users(plan)
    showModal(modalDialog(title = 'Remove users?',
                          sprintf('Remove %s? They will no longer be able to sign in.', paste(plan$remove, collapse = ', ')),
                          footer = tagList(modalButton('Cancel'), actionButton('u_remove_ok', 'Save and remove', class = 'btn btn-danger'))))
  })
  observeEvent(input$u_remove_ok, {
    req(is_admin(), pending_users())
    removeModal(); apply_users(pending_users()); pending_users(NULL)
  })

  # --- Analytics tab (R/ui_analytics.R) ----------------------------------------
  analytics_server(input, output, session, campaign_id, district, areas, gts)
}
