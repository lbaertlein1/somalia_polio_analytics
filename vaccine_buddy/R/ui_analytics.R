# =============================================================================
# ui_analytics.R -- Analytics tab: a dashboard of the daily team checks
#
# Levels: the round (every district) > district > health area > team. Each
# level shows headline figures, a map, the problems ranked, a chart of the
# units one level down and coverage by day against plan; clicking a unit (map,
# chart, table or problem) opens it. The level's slides download as .pptx
# (R/analytics_slides.R). Data: ta_round() (R/team_analytics.R) over the
# round's GTS points (saved in the database after the first read, R/gts.R);
# what each level shows: ana_scope() (R/analytics_scope.R).
# =============================================================================

ANA_METRICS <- c('Population coverage vs plan' = 'pop', 'Geo coverage vs plan' = 'geo', 'Problems per team-day' = 'problems')

.ana_css <- "
  .ana-bar { display: flex; flex-wrap: wrap; align-items: center; gap: 10px 16px; padding: 10px 16px; background: #fff;
             border-bottom: 1px solid #e1e0d9; }
  .ana-bar .form-group { margin: 0; }
  .ana-bar select { height: 30px; font-size: 12px; padding: 2px 6px; }
  .ana-crumb { font-size: 16px; font-weight: 600; color: #0b0b0b; flex: 1 1 auto; }
  .ana-crumb a { color: #2a78d6; cursor: pointer; font-weight: 500; }
  .ana-crumb .sep { color: #898781; margin: 0 6px; font-weight: 400; }
  .ana-status { font-size: 11px; color: #52514e; }
  .ana-body { padding: 12px 16px; background: #f9f9f7; }
  .ana-kpis { display: grid; grid-template-columns: repeat(auto-fit, minmax(160px, 1fr)); gap: 10px; margin-bottom: 12px; }
  .ana-kpi { background: #fcfcfb; border: 1px solid #e1e0d9; border-radius: 6px; padding: 10px 12px; }
  .ana-kpi .lab { font-size: 12px; color: #52514e; }
  .ana-kpi .val { font-size: 26px; font-weight: 600; color: #0b0b0b; line-height: 1.2; margin-top: 2px; }
  .ana-kpi .sub { font-size: 11px; color: #898781; }
  .ana-kpi .st { font-size: 11px; font-weight: 600; margin-top: 4px; display: flex; align-items: center; gap: 4px; color: #52514e; }
  .ana-kpi .dot { width: 9px; height: 9px; border-radius: 50%; display: inline-block; }
  .ana-card { background: #fcfcfb; border: 1px solid #e1e0d9; border-radius: 6px; padding: 10px 12px; margin-bottom: 12px; }
  .ana-card h4 { font-size: 13px; font-weight: 600; color: #0b0b0b; margin: 0 0 8px; }
  .ana-card .note { font-size: 11px; color: #898781; margin-top: 4px; }
  .ana-probs { max-height: 470px; overflow-y: auto; }
  .ana-prob { display: flex; gap: 8px; align-items: flex-start; padding: 6px 4px; border-bottom: 1px solid #f0efec; font-size: 12px; color: #0b0b0b; }
  .ana-prob .tag { flex: none; font-size: 10px; font-weight: 600; color: #52514e; background: #f0efec; border-radius: 3px; padding: 1px 5px; margin-top: 1px; min-width: 78px; text-align: center; }
  .ana-prob a { cursor: pointer; color: #0b0b0b; }
  .ana-prob a:hover { color: #2a78d6; text-decoration: underline; }
  .ana-empty { font-size: 13px; color: #52514e; padding: 40px 16px; text-align: center; }
  .ana-legend { font-size: 11px; color: #52514e; display: flex; gap: 12px; flex-wrap: wrap; margin-top: 6px; }
  .ana-legend span { display: inline-flex; align-items: center; gap: 4px; }
  .ana-legend i { width: 12px; height: 12px; display: inline-block; border-radius: 2px; }
  .ana-scroll { max-height: 560px; overflow-y: auto; }
"

# The page's layout is fixed and only its contents change: a map output
# rebuilt by renderUI stops sending its clicks after the first one.
analytics_tab <- function(...) {
  card <- function(...) div(class = 'ana-card', ...)
  tabPanel('Analytics', value = 'analytics',
    tags$style(HTML(.ana_css)),
    div(class = 'ana-bar',
        selectInput('ana_f_district', NULL, choices = c('All districts' = ''), width = '170px'),
        selectInput('ana_f_ha', NULL, choices = c('All health areas' = ''), width = '190px'),
        selectInput('ana_f_team', NULL, choices = c('All teams' = ''), width = '190px'),
        selectInput('ana_day', NULL, choices = c('All days' = 'all'), width = '190px'),
        div(style = 'flex: 1 1 auto;'),
        downloadButton('ana_slides', 'Slides', class = 'btn btn-default btn-sm', icon = icon('file-powerpoint')),
        actionButton('ana_run', 'Refresh', class = 'btn btn-default btn-sm', icon = icon('rotate')),
        div(class = 'ana-status', uiOutput('ana_status', inline = TRUE))),
    div(class = 'ana-body',
        uiOutput('ana_msg'),
        shinyjs::hidden(div(id = 'ana_content',
          uiOutput('ana_kpis'),
          fluidRow(
            column(8, card(h4(textOutput('ana_map_title', inline = TRUE)), leafletOutput('ana_map', height = '470px'), uiOutput('ana_map_legend'))),
            column(4, card(h4(textOutput('ana_probs_title', inline = TRUE)), div(class = 'ana-probs', uiOutput('ana_probs'))))),
          # who and when: problems by unit and day | working hours of the teams
          fluidRow(
            column(6, card(h4(textOutput('ana_grid_title', inline = TRUE)),
                           div(class = 'ana-scroll', div(id = 'ana_grid_box', style = 'height: 240px;', plotly::plotlyOutput('ana_grid', height = '100%'))),
                           div(class = 'note', textOutput('ana_grid_note', inline = TRUE)))),
            column(6, card(h4(textOutput('ana_hours_title', inline = TRUE)),
                           div(class = 'ana-scroll', div(id = 'ana_hours_box', style = 'height: 240px;', plotly::plotlyOutput('ana_hours', height = '100%'))),
                           uiOutput('ana_hours_note')))),
          # coverage: by unit (visit classes) | by day (earlier + added that day) -- at team level, the team against the others
          fluidRow(
            column(6, div(id = 'ana_cu_card', card(h4(textOutput('ana_cu_title', inline = TRUE)),
                           div(class = 'ana-scroll', div(id = 'ana_cu_box', style = 'height: 240px;', plotly::plotlyOutput('ana_cov_units', height = '100%'))),
                           div(class = 'note', textOutput('ana_cu_note', inline = TRUE)))),
                   shinyjs::hidden(div(id = 'ana_vs_card', card(h4('This team against other teams'), uiOutput('ana_vs'))))),
            column(6, card(h4(textOutput('ana_cd_title', inline = TRUE)), plotly::plotlyOutput('ana_cov_days', height = '300px')))),
          card(h4(textOutput('ana_table_title', inline = TRUE)), DTOutput('ana_children'))))))
}

analytics_server <- function(input, output, session, campaign_id, district, areas, gts) {
  R_rv <- reactiveVal(NULL)                     # ta_round() result for the campaign
  nav <- reactiveValues(level = 'round', district = NULL, ha = NULL, team = NULL)
  loaded_for <- reactiveVal(NULL)

  # day 1 from rounds.csv (the app doesn't call GTS; the VM's cron job saves the points)
  round_info <- reactive({
    g <- gts(); req(g)
    g$end <- NA
    g
  })

  load_data <- function() {
    g <- round_info()
    if (is.null(g$day1)) return(showNotification('Campaign day 1 is not known for this round (rounds.csv: day1).', type = 'error'))
    to <- min(Sys.Date(), if (!is.na(g$end)) as.Date(g$end) + 1 else Sys.Date())
    withProgress(message = 'Team checks', value = 0, tryCatch({
      # computed on the VM after each GTS sync (scripts/gts_analytics.R): just load them
      setProgress(0.3, detail = 'Loading')
      R <- tryCatch(vb_load_analytics(campaign_id()), error = function(e) { message('[analytics] ', conditionMessage(e)); NULL })
      if (is.null(R)) {
      # none saved yet (new campaign, VM job not run): compute here, ~4 min
      pts <- gts_points(g$round_id, g$day1, to, progress = function(i, n, day) setProgress(0.6 * i / n, detail = sprintf('GPS for %s', format(day, '%d %b'))))
      if (nrow(pts) == 0) stop('No team GPS saved for this round yet (the VM copies it from GTS every 15 minutes).')
      roles <- team_roles(pts$team_name, tryCatch(vb_get_team_roles(campaign_id()), error = function(e) NULL))
      R <- ta_round(pts, g$grid, areas(), g$day1, g$plan_days, roles,
                    progress = function(i, n, d) setProgress(0.6 + 0.4 * i / n, detail = d),
                    team_counts = tryCatch(vb_get_team_counts(campaign_id()), error = function(e) NULL))
      R$to <- to; R$campaign_id <- campaign_id()
      R$read_at <- lubridate::with_tz(tryCatch(vb_gts_last_pull(g$round_id), error = function(e) Sys.time()), ODK_TZ)   # when the VM last copied GTS
      }
      R_rv(R); loaded_for(campaign_id())
    }, error = function(e) showNotification(conditionMessage(e), type = 'error', duration = NULL)))
  }
  # first opening of the tab for a campaign; Refresh reads again
  observeEvent(list(input$main_tabs, campaign_id()), {
    req(identical(input$main_tabs, 'analytics'))
    if (!identical(loaded_for(), campaign_id())) { R_rv(NULL); nav$level <- 'round'; nav$district <- nav$ha <- nav$team <- NULL; load_data() }
  })
  observeEvent(input$ana_run, load_data())

  observeEvent(R_rv(), {
    R <- R_rv(); req(R)
    d <- R$days; last <- .ana_last_day(R)
    d <- d[d$day_no <= last, ]
    lab <- sprintf('Day %d – %s%s', d$day_no, format(d$day, '%a %d %b'), ifelse(is.na(d$target), ' (mop-up)', ''))
    keep <- isolate(input$ana_day)
    sel <- if (isTRUE(keep %in% c('all', d$day_no))) keep else as.character(min(last, R$plan_days))
    updateSelectInput(session, 'ana_day', choices = c('All days' = 'all', setNames(as.character(d$day_no), lab)), selected = sel)
  })

  output$ana_status <- renderUI({
    R <- R_rv(); g <- tryCatch(round_info(), error = function(e) NULL)
    if (is.null(g)) return(span('This campaign is not linked to a GTS tracking round.'))
    if (is.null(R)) return(span(sprintf('GTS round %d', g$round_id)))
    span(sprintf('GTS round %d · day 1 = %s · %d planned days · GPS copied from GTS %s%s', g$round_id, format(R$day1, '%d %b'), R$plan_days,
                 format(R$read_at, '%d %b %H:%M'),
                 if (is.null(R$computed_at)) '' else paste0(' · checks computed ', format(lubridate::with_tz(R$computed_at, ODK_TZ), '%d %b %H:%M'))))
  })

  day_no <- reactive({ req(input$ana_day); if (input$ana_day == 'all') NA_integer_ else as.integer(input$ana_day) })
  scope <- reactive({ list(level = nav$level, district = nav$district, ha = nav$ha, team = nav$team) })
  S <- reactive({ R <- R_rv(); req(R); ana_scope(R, scope(), day_no()) })

  # ---- navigation ----------------------------------------------------------------
  go <- function(level, key = NULL) {
    if (level == 'round') { nav$district <- nav$ha <- nav$team <- NULL }
    if (level == 'district') { if (!is.null(key)) nav$district <- key; nav$ha <- nav$team <- NULL }
    if (level == 'ha') { if (!is.null(key)) nav$ha <- key; nav$team <- NULL }
    if (level == 'team') { if (!is.null(key)) nav$team <- key }
    nav$level <- level
  }
  down <- function(key) {
    R <- R_rv(); s <- scope()
    if (s$level == 'round') { if (key %in% names(R$results)) go('district', key) else showNotification(sprintf('No team GPS in %s.', key), type = 'message') }
    else if (s$level == 'district') go('ha', key)
    else if (s$level == 'ha') go('team', key)
    else if (s$level == 'team') updateSelectInput(session, 'ana_day', selected = key)
  }
  observeEvent(input$ana_nav, go(input$ana_nav$level))
  observeEvent(input$ana_go, down(input$ana_go$key))
  # map clicks: a district / health area opens it; a route (id "team|...") opens its team; ids starting "_" are context
  observeEvent(input$ana_map_shape_click, {
    k <- input$ana_map_shape_click$id
    if (is.null(k) || startsWith(k, '_')) return()
    if (grepl('|', k, fixed = TRUE)) { if (identical(scope()$level, 'ha')) go('team', sub('\\|.*$', '', k)) } else down(k)
  })
  observeEvent(input$ana_children_rows_selected, { ch <- S()$children; i <- input$ana_children_rows_selected; if (length(i) == 1) down(ch$key[i]) })
  # chart clicks (all charts use source 'ana'): customdata "key|day" -- opens the unit, and the day if one is given
  observeEvent(plotly::event_data('plotly_click', source = 'ana'), {
    e <- plotly::event_data('plotly_click', source = 'ana'); cd <- e$customdata
    if (is.null(cd) || !nzchar(cd[1])) return()
    k <- strsplit(as.character(cd[1]), '|', fixed = TRUE)[[1]]
    if (length(k) > 1 && nzchar(k[2]) && !identical(input$ana_day, k[2])) updateSelectInput(session, 'ana_day', selected = k[2])
    if (nzchar(k[1]) && !identical(scope()$level, 'team')) down(k[1])
  })

  js_go <- function(id, ...) sprintf("Shiny.setInputValue('%s', %s, {priority: 'event'})", id, jsonlite::toJSON(list(...), auto_unbox = TRUE))

  # ---- filters (district / health area / team), kept in step with the level shown --------
  team_order <- function(x) x[order(suppressWarnings(as.integer(sub('.* T([0-9]+)$', '\\1', x))), x)]
  observe({
    R <- R_rv(); req(R); d <- nav$district; h <- nav$ha; t <- nav$team
    hs <- if (!is.null(d)) base::sort(base::unique(R$results[[d]]$summary$health_area)) else character(0)
    ts <- if (!is.null(h)) team_order(base::unique(.ana_in(R$reporting, list(district = d, ha = h))$team)) else character(0)
    updateSelectInput(session, 'ana_f_district', choices = c('All districts' = '', base::sort(names(R$results))), selected = d %||% '')
    updateSelectInput(session, 'ana_f_ha', choices = c('All health areas' = '', hs), selected = h %||% '')
    updateSelectInput(session, 'ana_f_team', choices = c('All teams' = '', setNames(ts, sub('^.* (T[0-9]+)$', '\\1', ts))), selected = t %||% '')
  })
  # a choice the page isn't already on opens it; "All ..." goes up a level
  observeEvent(input$ana_f_district, { v <- input$ana_f_district
    if (!identical(v, isolate(nav$district) %||% '')) if (nzchar(v)) go('district', v) else go('round') }, ignoreInit = TRUE)
  observeEvent(input$ana_f_ha, { v <- input$ana_f_ha
    if (!identical(v, isolate(nav$ha) %||% '') && !is.null(isolate(nav$district))) if (nzchar(v)) go('ha', v) else go('district') }, ignoreInit = TRUE)
  observeEvent(input$ana_f_team, { v <- input$ana_f_team
    if (!identical(v, isolate(nav$team) %||% '') && !is.null(isolate(nav$ha))) if (nzchar(v)) go('team', v) else go('ha') }, ignoreInit = TRUE)

  # ---- page -------------------------------------------------------------------------
  output$ana_msg <- renderUI(if (is.null(R_rv())) div(class = 'ana-empty', 'Reading the round\'s team GPS... (or click Refresh).'))
  # Shown / hidden in place (never rebuilt). A resize after showing, so the map and charts take their size.
  resize_js <- "setTimeout(function() { window.dispatchEvent(new Event('resize')); }, 100);"
  observe({ shinyjs::toggle('ana_content', condition = !is.null(R_rv())); shinyjs::runjs(resize_js) })
  observe({ team <- identical(nav$level, 'team')
    shinyjs::toggle('ana_cu_card', condition = !team); shinyjs::toggle('ana_vs_card', condition = team); shinyjs::runjs(resize_js) })
  child_name <- function(sc) c(district = 'district', ha = 'health area', team = 'team', day = 'day')[[sc$child_level]]
  output$ana_kpis <- renderUI(div(class = 'ana-kpis', lapply(S()$kpis, kpi_tile)))
  output$ana_map_title <- renderText(map_title(S()))
  output$ana_probs_title <- renderText(sprintf('Problems (%d)', nrow(S()$problems)))
  output$ana_probs <- renderUI(problem_list(S()))
  unit_name <- function(sc) c(district = 'district', ha = 'health area', team = 'team', day = 'kind of problem')[[sc$child_level]]
  cov_word <- function() 'Coverage'
  day_word <- function(sc) if (is.na(sc$day)) 'all days' else sprintf('day %d', sc$day)
  output$ana_grid_title <- renderText({ sc <- S(); sprintf('Problems by %s and day', unit_name(sc)) })
  output$ana_grid_note <- renderText({ sc <- S()
    if (sc$scope$level == 'team') 'Darker = more findings. Click a square to see that day.'
    else sprintf('Number of team-days with a problem (darker = more). Click a square to open that %s on that day.', unit_name(sc)) })
  output$ana_hours_title <- renderText({ sc <- S()
    sprintf('Working hours – %s', switch(sc$scope$level, round = 'each district by day (median of its teams)',
                                         district = if (is.na(sc$day)) 'each team by day' else sprintf('each team, day %d', sc$day),
                                         ha = if (is.na(sc$day)) 'each team by day' else sprintf('each team, day %d', sc$day), team = 'each day')) })
  output$ana_cu_title <- renderText({ sc <- S(); req(sc$scope$level != 'team')
    sprintf('%s by %s – %s%s', cov_word(), c(district = 'district', ha = 'health area', team = 'team area')[[sc$child_level]], day_word(sc),
            if (!is.na(sc$target)) sprintf(' (plan %.0f%%)', 100 * sc$target) else '') })
  output$ana_cu_note <- renderText({ sc <- S(); req(sc$scope$level != 'team'); sprintf('Share of %s. Click a bar to open it.',
    'under-5s (population, left) and of targeted areas (geo, right)') })
  output$ana_cd_title <- renderText({ sc <- S(); sprintf('%s by day against plan%s', cov_word(), if (sc$scope$level == 'team') ' – own team area' else '') })
  output$ana_table_title <- renderText(sprintf('%ss', tools::toTitleCase(child_name(S()))))
  # chart height follows the number of rows
  box_height <- function(id, px) shinyjs::runjs(sprintf("$('#%s').css('height', '%dpx'); %s", id, px, resize_js))

  kpi_tile <- function(k) {
    st <- list(good = c('On track', ANA_COL$good), warning = c('Watch', ANA_COL$warning), serious = c('Problem', ANA_COL$serious),
               critical = c('Behind', ANA_COL$critical), none = c('', '#c3c2b7'))[[k$status]]
    if (k$id %in% c('location', 'activity', 'route') && k$status == 'critical') st[1] <- 'Problem'
    div(class = 'ana-kpi', div(class = 'lab', k$label), div(class = 'val', k$value), div(class = 'sub', k$sub),
        if (nzchar(st[1])) div(class = 'st', span(class = 'dot', style = sprintf('background:%s;', st[2])), st[1]))
  }
  map_title <- function(sc) switch(sc$scope$level,
    round = 'Districts', district = 'Health areas',
    ha = sprintf('Targeted areas visited by the end of %s, and team routes', if (is.na(sc$day)) sprintf('day %d', sc$cov_day) else sprintf('day %d', sc$day)),
    team = sprintf('Route – %s', if (is.na(sc$day)) 'all days' else sprintf('day %d', sc$day)))
  problem_list <- function(sc) {
    pr <- sc$problems
    if (!nrow(pr)) return(div(style = 'font-size: 12px; color: #52514e;', 'No problems found.'))
    tags$div(lapply(seq_len(min(nrow(pr), 60)), function(i) div(class = 'ana-prob',
      span(class = 'tag', CHECKS[[pr$check[i]]] %||% pr$check[i]),
      if (!is.na(pr$key[i])) tags$a(onclick = js_go('ana_go', key = pr$key[i]), pr$text[i]) else span(pr$text[i]))))
  }

  # ---- map ---------------------------------------------------------------------------
  metric_value <- function(ch, metric) switch(metric,
    pop = 100 * (ch$pop - ch$target), geo = 100 * (ch$geo - ch$target), problems = ch$problem_rate)
  metric_pal <- function(metric) if (metric == 'problems') colorNumeric(ANA_COL$problems, c(0, 1.5), na.color = '#e1e0d9')
                                  else colorNumeric(ANA_COL$diverging, c(-50, 50), na.color = '#e1e0d9')
  metric_label <- function(ch, metric) if (metric == 'problems') sprintf('%.2f problems per team-day', ch$problem_rate) else {
    v <- if (metric == 'pop') ch$pop else ch$geo
    ifelse(is.na(v), 'no data', sprintf('%s coverage %.0f%%%s', if (metric == 'pop') 'Population' else 'Geo', 100 * v,
                                        ifelse(is.na(ch$target), '', sprintf(' (plan %.0f%%)', 100 * ch$target))))
  }

  # (keyless basemaps, as on the app's other maps)
  base_map <- function() leaflet(options = leafletOptions(preferCanvas = TRUE, zoomControl = TRUE)) |>
    addProviderTiles(providers$OpenStreetMap, group = 'Streets', options = providerTileOptions(opacity = 0.6)) |>
    addProviderTiles(providers$Esri.WorldImagery, group = 'Satellite') |>
    addLayersControl(baseGroups = c('Streets', 'Satellite'), options = layersControlOptions(collapsed = TRUE))

  output$ana_map <- renderLeaflet({
    sc <- S(); R <- R_rv(); a <- areas(); lvl <- sc$scope$level; metric <- 'pop'   # areas coloured by population coverage vs plan
    m <- base_map()
    fit <- function(m, x) { bb <- sf::st_bbox(x); fitBounds(m, bb[['xmin']], bb[['ymin']], bb[['xmax']], bb[['ymax']]) }
    if (lvl %in% c('round', 'district')) {
      if (lvl == 'round' && is.null(a$districts)) return(m)
      shapes <- if (lvl == 'round') { x <- a$districts; x$key <- x$district_name; x }
                else { x <- ana_dissolve(a$health_areas[a$health_areas$district_name == sc$scope$district, ], 'health_area'); x$key <- x$health_area; x }
      shapes <- shapes[shapes$key %in% sc$children$key | lvl == 'district', ]
      ch <- sc$children[match(shapes$key, sc$children$key), ]
      v <- metric_value(ch, metric); pal <- metric_pal(metric)
      lab <- sprintf('<b>%s</b><br>%s', htmltools::htmlEscape(shapes$key), ifelse(ch$no_data %in% TRUE, 'No team GPS',
                     sprintf('Population coverage %.0f%%, geo %.0f%%%s<br>Teams reported %s<br>Problems: %d outside own area, %d short or late, %d route',
                             100 * ch$pop, 100 * ch$geo, ifelse(is.na(ch$target), '', sprintf(' (plan %.0f%%)', 100 * ch$target)),
                             ifelse(ch$teams_expected > 0, sprintf('%d / %d', ch$teams_reported, ch$teams_expected), '–'), ch$outside, ch$short, ch$route)))
      m <- m |> fit(shapes) |>
        addPolygons(data = shapes, layerId = shapes$key, group = 'units', fillColor = pal(pmax(pmin(v, if (metric == 'problems') 1.5 else 50), if (metric == 'problems') 0 else -50)),
                    fillOpacity = 0.75, color = '#ffffff', weight = 1.5, label = lapply(lab, htmltools::HTML),
                    highlightOptions = highlightOptions(weight = 3, color = '#0b0b0b', bringToFront = TRUE))
      return(m)
    }
    r <- R$results[[sc$scope$district]]
    # outlines from merged shapes (stored areas can be mosaics of grid squares)
    ha <- ana_dissolve(a$health_areas[a$health_areas$district_name == sc$scope$district, ], 'health_area')
    ta <- a$team_areas; if (!is.null(ta)) ta <- ana_dissolve(ta[ta$district_name == sc$scope$district & ta$health_area == sc$scope$ha, ], 'team_area')
    this <- ha[ha$health_area == sc$scope$ha, ]
    # framed on the health area and where its teams (or the team) went
    pp <- r$points[!is.na(r$points$team) & (is.na(sc$day) | r$points$day_no == sc$day) &
                     (if (lvl == 'ha') r$points$health_area %in% sc$scope$ha else r$points$team %in% sc$scope$team), ]
    fit <- function(m, x) { bb <- sf::st_bbox(x)
      if (nrow(pp)) bb <- c(min(bb[['xmin']], pp$lon), min(bb[['ymin']], pp$lat), max(bb[['xmax']], pp$lon), max(bb[['ymax']], pp$lat))
      fitBounds(m, bb[[1]], bb[[2]], bb[[3]], bb[[4]]) }
    # the selected place (a team: its own team area, else its health area), widened only to take in the routes
    place <- this
    if (lvl == 'team' && !is.null(ta) && nrow(ta)) {
      own_ta <- ta[.ta_no(ta$team_area) %in% r$teams$team_no[r$teams$team == sc$scope$team][1], ]
      if (nrow(own_ta)) place <- own_ta
    }
    m <- m |> fit(place) |> addPolygons(data = ha, layerId = paste0('_ha_', ha$health_area), color = '#52514e', weight = 1, fill = FALSE, label = ~health_area)
    if (lvl == 'ha') {
      cells <- r$cells[r$cells$health_area == sc$scope$ha, ]
      g <- R_grid()[match(cells$tgt_id, R_grid()$tgt_id), ]
      st <- unname(ana_cell_state(cells, r$cell_days, sc$day, sc$cov_day, r$cell_time, R$under_rate))
      mins <- ana_cell_minutes(cells, r$cell_time, if (is.na(sc$day)) sc$cov_day else sc$day)
      m <- m |> addPolygons(data = g, layerId = paste0('_c_', g$tgt_id), stroke = FALSE, fillOpacity = 0.55,
                            # (USE.NAMES = FALSE: a named vector reaches leaflet as an object, and every cell draws grey)
                            fillColor = vapply(st, function(k) ANA_CELL[[k]]$col, '', USE.NAMES = FALSE),
                            label = sprintf('%s%s – %s, ~%.0f under-5s, %.0f min spent so far (enough: %.0f min)', vapply(st, function(k) ANA_CELL[[k]]$label, '', USE.NAMES = FALSE),
                                            ifelse(is.na(cells$first_day), '', sprintf(' (first visit day %d)', cells$first_day)), cells$team_area %|0% '', cells$u5_pop,
                                            mins, R$under_rate * cells$u5_pop))
      if (!is.null(ta) && nrow(ta)) m <- addPolylines(m, data = sf::st_cast(ta, 'MULTILINESTRING'), color = '#0b0b0b', weight = 1.2, dashArray = '4 3', label = ~team_area)
      m <- addPolylines(m, data = sf::st_cast(this, 'MULTILINESTRING'), color = '#0b0b0b', weight = 3)
      p <- map_points(r$points[r$points$health_area %in% sc$scope$ha & !is.na(r$points$team) & (is.na(sc$day) | r$points$day_no == sc$day), ])
      for (k in base::unique(paste(p$team, p$device_id, p$day_no))) {
        q <- p[paste(p$team, p$device_id, p$day_no) == k, ]; q <- q[order(q$ts), ]
        m <- addPolylines(m, lng = q$lon, lat = q$lat, layerId = paste0(q$team[1], '|', k), group = 'routes', color = ANA_COL$route, weight = 2, opacity = 0.75,
                          label = sprintf('%s – day %d (click to open)', q$team[1], q$day_no[1]), highlightOptions = highlightOptions(color = ANA_COL$route_sel, weight = 4))
      }
      return(m)
    }
    # team
    tr <- ana_team_track(R, sc$scope$district, sc$scope$team, if (is.na(sc$day)) R$days$day_no else sc$day)
    if (!is.null(ta) && nrow(ta)) {
      own <- ta[.ta_no(ta$team_area) %in% r$teams$team_no[r$teams$team == sc$scope$team][1], ]
      m <- addPolylines(m, data = sf::st_cast(ta, 'MULTILINESTRING'), color = '#52514e', weight = 1, dashArray = '4 3', label = ~team_area)
      if (nrow(own)) m <- addPolygons(m, data = own, layerId = '_own_ta', color = '#0b0b0b', weight = 2.5, fillColor = ANA_COL$blue_light, fillOpacity = 0.25, label = ~team_area)
    }
    m <- addPolylines(m, data = sf::st_cast(this, 'MULTILINESTRING'), color = '#0b0b0b', weight = 3)
    if (is.null(tr)) return(m)
    s <- tr$segments
    act <- s[s$kind == 'active', ]; lg <- s[s$kind == 'long gap', ]
    if (nrow(act)) for (dn in base::unique(act$day_no)) { a1 <- act[act$day_no == dn, ]
      m <- addPolylines(m, lng = as.vector(rbind(a1$lon0, a1$lon1, NA)), lat = as.vector(rbind(a1$lat0, a1$lat1, NA)), color = ANA_COL$route, weight = 2.5, opacity = 0.8,
                        label = sprintf('Day %d', dn)) }
    if (nrow(lg)) m <- addPolylines(m, lng = as.vector(rbind(lg$lon0, lg$lon1, NA)), lat = as.vector(rbind(lg$lat0, lg$lat1, NA)), color = ANA_COL$critical, weight = 2.5, dashArray = '6 5',
                                    label = 'Long gap with no GPS')
    pt <- tr$points
    m <- addCircleMarkers(m, lng = pt$lon, lat = pt$lat, radius = 3.5, stroke = TRUE, color = '#ffffff', weight = 1, fillOpacity = 1,
                          fillColor = ifelse(pt$own_ha, ANA_COL$route, ANA_COL$outside),
                          label = sprintf('Day %d %s%s', pt$day_no, format(pt$ts, '%H:%M', tz = ODK_TZ), ifelse(pt$own_ha, '', ' – outside own health area')))
    st <- tr$stops[tr$stops$minutes >= R$params$stop_max_min / 2, ]
    if (nrow(st)) m <- addCircleMarkers(m, lng = st$lon, lat = st$lat, radius = 9 + st$minutes / 30, color = '#0b0b0b', weight = 2, fill = FALSE,
                                        label = sprintf('Day %d: stayed here %.0f min (%s–%s)', st$day_no, st$minutes, format(st$from, '%H:%M', tz = ODK_TZ), format(st$to, '%H:%M', tz = ODK_TZ)))
    m
  })
  R_grid <- reactive({ g <- round_info(); g$grid })

  output$ana_map_legend <- renderUI({
    sc <- S(); lvl <- sc$scope$level; metric <- 'pop'
    sw <- function(col, txt, extra = '') span(tags$i(style = sprintf('background:%s;%s', col, extra)), txt)
    if (lvl %in% c('round', 'district')) {
      if (metric == 'problems') div(class = 'ana-legend', sw(ANA_COL$problems[1], 'none'), sw(ANA_COL$problems[3], 'some'), sw(ANA_COL$problems[6], '1.5+ per team-day'), sw('#e1e0d9', 'no data'))
      else div(class = 'ana-legend', span(tags$b('Population coverage vs plan:')), sw(ANA_COL$diverging[1], '50+ points behind'), sw(ANA_COL$diverging[4], 'on plan'),
               sw(ANA_COL$diverging[7], '50+ points ahead'), sw('#e1e0d9', 'no data'), span('Hover for geo coverage and problems.'))
    } else if (lvl == 'ha') {
      ks <- if (is.na(sc$day)) ANA_CELL_ALL else ANA_CELL_DAY
      div(class = 'ana-legend', lapply(ks, function(k) sw(ANA_CELL[[k]]$col, ANA_CELL[[k]]$label)),
          sw(ANA_COL$route, 'team routes (click one to open the team)', 'height:3px;'))
    }
    else div(class = 'ana-legend', sw(ANA_COL$route, 'GPS in own health area', 'border-radius:50%;'), sw(ANA_COL$outside, 'outside own health area', 'border-radius:50%;'),
             sw(ANA_COL$critical, 'long gap with no GPS', 'height:3px;'), sw('transparent', 'long stop (ring)', 'border:2px solid #0b0b0b;border-radius:50%;'))
  })

  # ---- charts -------------------------------------------------------------------------
  pl_layout <- function(p, ...) plotly::layout(p, font = list(family = 'system-ui, Segoe UI, sans-serif', size = 11, color = ANA_COL$ink2),
                                               paper_bgcolor = ANA_COL$surface, plot_bgcolor = ANA_COL$surface, margin = list(t = 6, r = 10), ...) |>
    plotly::config(displayModeBar = FALSE)

  # Who and when: problems by unit (rows) and day (columns)
  output$ana_grid <- plotly::renderPlotly({
    sc <- S(); R <- R_rv(); g <- ana_problem_grid(R, sc$scope)
    validate(need(!is.null(g) && nrow(g) > 0, 'No problems at this level.'))
    rows <- base::unique(g$row); days <- base::sort(base::unique(g$day_no))
    box_height('ana_grid_box', max(200, 26 * length(rows) + 80))
    m <- function(v) matrix(v[order(match(g$row, rows), g$day_no)], nrow = length(rows), byrow = TRUE)
    z <- m(g$n); txt <- m(ifelse(g$what == '', 'no problems', g$what)); cd <- m(paste0(g$key, '|', g$day_no))
    zmax <- max(3, max(z))
    p <- plotly::plot_ly(source = 'ana', type = 'heatmap', x = sprintf('Day %d', days), y = rows, z = z, zmin = 0, zmax = zmax,
                         colorscale = list(c(0, '#f6f5f2'), c(0.0001, ANA_COL$problems[2]), c(0.5, ANA_COL$problems[4]), c(1, ANA_COL$problems[6])),
                         showscale = FALSE, xgap = 2, ygap = 2, customdata = cd, text = txt,
                         texttemplate = '%{z}', textfont = list(size = 10, color = ANA_COL$ink),
                         hovertemplate = '<b>%{y}, %{x}</b><br>%{text}<extra></extra>')
    shapes <- if (!is.na(sc$day)) list(list(type = 'rect', xref = 'x', yref = 'paper', x0 = which(days == sc$day) - 1.5, x1 = which(days == sc$day) - 0.5,
                                            y0 = 0, y1 = 1, line = list(color = ANA_COL$ink, width = 2), fillcolor = 'rgba(0,0,0,0)'))
    pl_layout(p, shapes = shapes, xaxis = list(title = '', side = 'top', fixedrange = TRUE, categoryorder = 'array', categoryarray = sprintf('Day %d', days)),
              yaxis = list(title = '', autorange = 'reversed', automargin = TRUE, fixedrange = TRUE))
  })

  # Working hours: each team's active stretches (rows: district / team / day)
  hours_grid_view <- reactive({ sc <- S(); sc$scope$level == 'round' || (is.na(sc$day) && sc$scope$level != 'team') })
  output$ana_hours <- plotly::renderPlotly({
    sc <- S(); R <- R_rv(); lvl <- sc$scope$level
    if (hours_grid_view()) {
      # more than one day: team (or district) x day grid of hours active, orange when flagged
      g <- ana_hours_grid(R, sc$scope)
      validate(need(!is.null(g) && nrow(g) > 0, 'No team GPS at this level.'))
      ord <- if (lvl == 'round') base::sort(base::unique(g$row)) else {
        o <- base::unique(g[order(g$district, g$health_area, suppressWarnings(as.integer(sub('.* T([0-9]+)$', '\\1', g$team)))), c('row', 'key')]); o$row }
      keys <- g$key[match(ord, g$row)]
      days <- base::sort(base::unique(g$day_no))
      box_height('ana_hours_box', max(200, 24 * length(ord) + 80))
      cell <- function(col) { m <- matrix(NA, length(ord), length(days)); m[cbind(match(g$row, ord), match(g$day_no, days))] <- g[[col]]; m }
      hrs <- cell('hours'); fl <- cell('flag'); hov <- cell('hover')
      cd <- outer(keys, days, function(k, d) paste0(k, '|', d))
      txt <- ifelse(is.na(hrs), '', sprintf('%.1f', hrs))
      hov[is.na(hov)] <- 'no GPS'
      z_blue <- ifelse(!is.na(fl) & fl, NA, hrs); z_flag <- ifelse(!is.na(fl) & fl, hrs, NA)
      hm <- function(p, z, scale, font) plotly::add_heatmap(p, x = sprintf('Day %d', days), y = ord, z = z, zmin = 0, zmax = 10, colorscale = scale, showscale = FALSE,
                                                            xgap = 2, ygap = 2, customdata = cd, text = hov, hovertemplate = '%{text}<extra></extra>', hoverongaps = FALSE)
      p <- plotly::plot_ly(source = 'ana') |>
        hm(z_blue, list(c(0, '#e8f0fb'), c(1, '#1c5cab'))) |>
        hm(z_flag, list(c(0, '#f9d3c0'), c(1, ANA_COL$serious)))
      ann <- which(!is.na(hrs), arr.ind = TRUE)
      shapes <- if (!is.na(sc$day)) list(list(type = 'rect', xref = 'x', yref = 'paper', x0 = which(days == sc$day) - 1.5, x1 = which(days == sc$day) - 0.5,
                                              y0 = 0, y1 = 1, line = list(color = ANA_COL$ink, width = 2), fillcolor = 'rgba(0,0,0,0)'))
      return(pl_layout(p, shapes = shapes,
        annotations = lapply(seq_len(nrow(ann)), function(i) list(x = sprintf('Day %d', days[ann[i, 2]]), y = ord[ann[i, 1]], text = txt[ann[i, 1], ann[i, 2]],
                                                                  showarrow = FALSE, font = list(size = 10, color = if (hrs[ann[i, 1], ann[i, 2]] > 6 && !isTRUE(fl[ann[i, 1], ann[i, 2]])) '#ffffff' else ANA_COL$ink))),
        xaxis = list(title = '', side = 'top', fixedrange = TRUE, categoryorder = 'array', categoryarray = sprintf('Day %d', days)),
        yaxis = list(title = '', autorange = 'reversed', automargin = TRUE, fixedrange = TRUE, categoryorder = 'array', categoryarray = ord)))
    }
    x <- ana_runs(R, sc$scope, sc$day)
    validate(need(!is.null(x) && nrow(x) > 0, 'No team GPS at this level on this day.'))
    rows <- if (lvl == 'team') sprintf('Day %d', base::sort(base::unique(x$day_no))) else {
      o <- base::unique(x[order(x$district, x$health_area, suppressWarnings(as.integer(sub('.* T([0-9]+)$', '\\1', x$team)))), 'row'])[[1]]; o }
    box_height('ana_hours_box', max(200, (if (lvl == 'round') 30 else 18) * length(rows) + 90))
    many <- lvl == 'round' || (is.na(sc$day) && lvl != 'team')
    x$y <- factor(x$row, levels = rev(rows))
    x$hover <- sprintf('%s, day %d: %s–%s%s', ifelse(lvl == 'round', paste0(.ana_short_ha(x$health_area), ' ', .ana_tno(x$team)), x$row), x$day_no,
                       format(x$from, '%H:%M', tz = ODK_TZ), format(x$to, '%H:%M', tz = ODK_TZ), ifelse(x$flagged, ' – late, early or short day', ''))
    x$cd <- paste0(if (lvl == 'round') x$district else x$team, '|', if (lvl == 'team' || is.na(sc$day)) x$day_no else '')
    seg <- function(p, d, col, op) if (nrow(d)) plotly::add_segments(p, data = d, x = ~from_h, xend = ~to_h, y = ~y, yend = ~y, customdata = ~cd, text = ~hover,
                                                                    line = list(color = col, width = if (lvl == 'round') 14 else 9), opacity = op,
                                                                    hovertemplate = '%{text}<extra></extra>', showlegend = FALSE) else p
    act <- R$activity[R$activity$enough & (is.na(sc$day) | R$activity$day_no == sc$day), ]
    m1 <- stats::median(act$first_min) / 60; m2 <- stats::median(act$last_min) / 60
    p <- plotly::plot_ly(source = 'ana') |> seg(x[!x$flagged, ], ANA_COL$blue, if (many) 0.25 else 0.9) |> seg(x[x$flagged, ], ANA_COL$serious, if (many) 0.6 else 1)
    pl_layout(p, xaxis = list(title = '', range = c(5, 21), dtick = 1, tickvals = 5:21, ticktext = sprintf('%02d:00', 5:21), gridcolor = ANA_COL$grid,
                              zeroline = FALSE, side = 'top', fixedrange = TRUE),
              yaxis = list(title = '', categoryorder = 'array', categoryarray = rev(rows), automargin = TRUE, fixedrange = TRUE),
              shapes = list(list(type = 'rect', xref = 'x', yref = 'paper', x0 = m1, x1 = m2, y0 = 0, y1 = 1, fillcolor = ANA_COL$grid, opacity = 0.45,
                                 line = list(width = 0), layer = 'below')))
  })
  output$ana_hours_note <- renderUI({
    sc <- S(); sw <- function(col, txt, op = 1) span(tags$i(style = sprintf('background:%s;opacity:%s;', col, op)), txt)
    if (hours_grid_view()) return(div(class = 'ana-legend',
      sw('#1c5cab', if (sc$scope$level == 'round') 'hours active (median of the district\'s teams; darker = longer)' else 'hours active that day (darker = longer)'),
      sw(ANA_COL$serious, if (sc$scope$level == 'round') 'some teams started late, stopped early or had a short day' else 'started late, stopped early or short day'),
      span('Hover for start and end times. Click a square to open it on that day.')))
    div(class = 'ana-legend', sw(ANA_COL$blue, 'active (GPS at most 10 min apart)'), sw(ANA_COL$serious, 'started late, stopped early or short day'),
        sw(ANA_COL$grid, 'typical hours (median start to end, all teams)'),
        span(if (sc$scope$level == 'team') 'Click a day to see it.' else 'Click a bar to open the team.'))
  })

  # Coverage by unit: visit classes, stacked (share of under-5s or targeted areas)
  output$ana_cov_units <- plotly::renderPlotly({
    sc <- S(); R <- R_rv(); req(sc$scope$level != 'team')
    vp <- ana_visits_by_unit(R, sc$scope, sc$day, 'pop'); vg <- ana_visits_by_unit(R, sc$scope, sc$day, 'geo')
    validate(need(!is.null(vp) && nrow(vp) > 0, if (sc$scope$level == 'ha') 'No team areas drawn for this health area, so coverage can\'t be split by team.' else 'No targeted areas at this level.'))
    ks_plot <- if (is.na(sc$day)) ANA_CELL_ALL else c('before', 'again', 'new', 'under', 'not')   # visited from the left, then inadequate coverage, then not visited
    vis <- dplyr::summarise(dplyr::group_by(vp[!vp$class %in% c('not', 'under'), ], key), s = sum(share), .groups = 'drop')
    units <- base::unique(vp$key); units <- units[order(vis$s[match(units, vis$key)] %|0% 0)]   # least covered (population) at the top
    lab <- switch(sc$child_level, ha = .ana_short_ha(units), team = .ana_tno(units), units)
    box_height('ana_cu_box', max(220, 24 * length(units) + 110))
    # population (left) and geo (right), same units and visit classes
    panel <- function(v, legend) {
      p <- plotly::plot_ly(source = 'ana')
      for (k in ks_plot) {
        s <- v$share[match(paste(units, k), paste(v$key, v$class))] %|0% 0
        p <- plotly::add_bars(p, y = factor(lab, levels = lab), x = 100 * s, orientation = 'h', name = ANA_CELL[[k]]$label, legendgroup = k, showlegend = legend,
                              customdata = paste0(units, '|'), marker = list(color = ANA_CELL[[k]]$col, line = list(color = ANA_COL$surface, width = 1)),
                              hovertemplate = paste0('%{y}: %{x:.0f}% ', tolower(ANA_CELL[[k]]$label), '<extra></extra>'))
      }
      p
    }
    p <- plotly::subplot(panel(vp, TRUE), panel(vg, FALSE), nrows = 1, shareY = TRUE, margin = 0.03)
    plan <- function(xref) list(type = 'line', xref = xref, x0 = 100 * sc$target, x1 = 100 * sc$target, yref = 'paper', y0 = 0, y1 = 1,
                                line = list(color = ANA_COL$ink, width = 2, dash = 'dash'))
    ax <- list(title = '', range = c(0, 100), ticksuffix = '%', gridcolor = ANA_COL$grid, zeroline = FALSE, side = 'top', fixedrange = TRUE)
    pl_layout(p, barmode = 'stack', bargap = 0.3, shapes = if (!is.na(sc$target)) list(plan('x'), plan('x2')),
              xaxis = c(ax, list(title = list(text = 'Population (under-5s)', standoff = 2))), xaxis2 = c(ax, list(title = list(text = 'Geo (targeted areas)', standoff = 2))),
              yaxis = list(title = '', automargin = TRUE, fixedrange = TRUE), legend = list(orientation = 'h', y = -0.02, yanchor = 'top', traceorder = 'normal'))
  })

  # Coverage by day: what earlier days covered + what each day added, against plan
  output$ana_cov_days <- plotly::renderPlotly({
    sc <- S(); R <- R_rv()
    b <- ana_visits_by_day(R, sc$scope, 'pop'); bg <- ana_visits_by_day(R, sc$scope, 'geo')
    validate(need(!is.null(b) && nrow(b) > 0, if (sc$scope$level == 'team') 'No team area drawn for this team, so its coverage can\'t be shown.' else 'No targeted areas at this level.'))
    sel <- if (is.na(sc$day)) rep(TRUE, nrow(b)) else b$day_no == sc$day
    p <- plotly::plot_ly(source = 'ana', x = sprintf('Day %d', b$day_no)) |>
      plotly::add_bars(y = 100 * b$before, name = 'Population: covered by earlier days', customdata = paste0('|', b$day_no),
                       marker = list(color = ANA_CELL$before$col, line = list(color = ifelse(sel & !is.na(sc$day), ANA_COL$ink, ANA_CELL$before$col), width = 2)),
                       hovertemplate = '%{x}: %{y:.0f}% covered before<extra></extra>') |>
      plotly::add_bars(y = 100 * b$new, name = 'Population: added this day', customdata = paste0('|', b$day_no),
                       marker = list(color = ANA_CELL$new$col, line = list(color = ifelse(sel & !is.na(sc$day), ANA_COL$ink, ANA_CELL$new$col), width = 2)),
                       hovertemplate = '%{x}: population +%{y:.0f}% (first visits)<extra></extra>') |>
      plotly::add_trace(x = sprintf('Day %d', bg$day_no), y = 100 * (bg$before + bg$new), type = 'scatter', mode = 'lines+markers', name = 'Geo coverage',
                        line = list(color = ANA_COL$orange, width = 2), marker = list(size = 7, color = ANA_COL$orange), customdata = paste0('|', bg$day_no),
                        hovertemplate = '%{x}: geo %{y:.0f}%<extra></extra>')
    plan <- b[!is.na(b$target), ]
    if (nrow(plan)) p <- plotly::add_trace(p, x = sprintf('Day %d', plan$day_no), y = 100 * plan$target, type = 'scatter', mode = 'lines+markers', name = 'Plan',
                                           line = list(color = ANA_COL$ink, dash = 'dash', width = 2), marker = list(size = 8, color = ANA_COL$ink),
                                           hovertemplate = '%{x}: plan %{y:.0f}%<extra></extra>')
    pl_layout(p, barmode = 'stack', bargap = 0.35,
              xaxis = list(title = '', fixedrange = TRUE, categoryorder = 'array', categoryarray = sprintf('Day %d', b$day_no)),   # (not alphabetical: Day 10 after Day 9)
              yaxis = list(title = '', range = c(0, 105), ticksuffix = '%', gridcolor = ANA_COL$grid, zeroline = FALSE, fixedrange = TRUE),
              legend = list(orientation = 'h', y = 1.12, x = 0))
  })

  output$ana_vs <- renderUI({
    sc <- S(); R <- R_rv(); d <- sc$day; req(sc$scope$level == 'team')
    me_a <- R$activity[R$activity$team == sc$scope$team & (is.na(d) | R$activity$day_no == d), ]
    me_r <- R$route[R$route$team == sc$scope$team & (is.na(d) | R$route$day_no == d), ]
    me_l <- R$location[R$location$team == sc$scope$team & (is.na(d) | R$location$day_no == d), ]
    all_a <- R$activity[R$activity$enough & (is.na(d) | R$activity$day_no == d), ]
    all_r <- R$route[R$route$enough & (is.na(d) | R$route$day_no == d), ]
    all_l <- R$location[is.na(d) | R$location$day_no == d, ]
    row <- function(lab, me, med, fmt) tags$tr(tags$td(lab), tags$td(style = 'font-weight:600;', if (length(me) && !all(is.na(me))) sprintf(fmt, mean(me, na.rm = TRUE)) else '–'),
                                               tags$td(style = 'color:#52514e;', if (length(med)) sprintf(fmt, stats::median(med, na.rm = TRUE)) else '–'))
    tags$table(class = 'table table-condensed', style = 'font-size: 12px; margin: 0;',
      tags$thead(tags$tr(tags$th(''), tags$th(if (is.na(d)) 'This team (per day)' else 'This team'), tags$th('All teams (median)'))),
      tags$tbody(
        row('Active (h)', me_a$active_min / 60, all_a$active_min / 60, '%.1f'),
        row('First GPS', me_a$first_min / 60, all_a$first_min / 60, '%.1f h'),
        row('Last GPS', me_a$last_min / 60, all_a$last_min / 60, '%.1f h'),
        row('In own health area', 100 * me_l$own_ha, 100 * all_l$own_ha, '%.0f%%'),
        row('Targeted areas visited', me_r$cells_visited, all_r$cells_visited, '%.0f'),
        row('Walked (km)', me_r$walk_km, all_r$walk_km, '%.1f'),
        row('Longest stop (min)', me_r$longest_stop_min, all_r$longest_stop_min, '%.0f'),
        row('Longest gap (min)', me_r$max_gap_min, all_r$max_gap_min, '%.0f')))
  })

  # ---- table of the units one level down -------------------------------------------------
  output$ana_children <- renderDT({
    sc <- S(); ch <- sc$children
    pc <- function(x) ifelse(is.na(x), '–', sprintf('%.0f%%', 100 * x))
    # problem counts shaded (orange, darker = more) so the worst rows stand out
    shade <- colorNumeric(ANA_COL$problems[2:6], c(1, max(3, ch$outside, ch$short, ch$route, na.rm = TRUE)))
    cnt <- function(x, show) ifelse(!show, '–', ifelse(x == 0, '<span style="color:#898781;">0</span>',
      sprintf('<span style="display:inline-block;min-width:30px;padding:1px 6px;border-radius:3px;font-weight:600;background:%s;color:%s;">%d</span>',
              shade(pmax(x, 1)), ifelse(x >= 0.6 * max(3, x), '#ffffff', ANA_COL$ink), x)))
    has <- !ch$no_data
    tb <- data.frame(Name = ch$name,
                     `Teams reported` = ifelse(has & ch$teams_expected > 0, sprintf('%d / %d', ch$teams_reported, ch$teams_expected), '–'),
                     `Population coverage` = pc(ch$pop), `Geo coverage` = pc(ch$geo),
                     `Outside own area` = cnt(ch$outside, has), `Short or late` = cnt(ch$short, has), `Route problems` = cnt(ch$route, has),
                     check.names = FALSE)
    if (sc$child_level == 'district') tb$Name <- ifelse(ch$no_data, paste(ch$name, '<span style="color:#898781;">(no GPS)</span>'), ch$name)
    datatable(tb, escape = FALSE, rownames = FALSE, selection = 'single', class = 'compact hover',
              options = list(dom = 't', paging = FALSE, ordering = TRUE, columnDefs = list(list(className = 'dt-center', targets = 1:6))))
  })

  # ---- slides --------------------------------------------------------------------------------
  output$ana_slides <- downloadHandler(
    filename = function() {
      s <- scope(); nm <- c(s$district, s$ha, if (!is.null(s$team)) sub('^.* (T[0-9]+)$', '\\1', s$team))
      sprintf('team_checks_%s_%s.pptx', gsub('[^A-Za-z0-9]+', '_', paste(c(if (!length(nm)) 'all_districts', nm), collapse = '_')),
              if (is.na(day_no())) 'all_days' else sprintf('day%d', day_no()))
    },
    content = function(file) {
      R <- R_rv(); req(R)
      withProgress(message = 'Making the slides...', value = 0,
        analytics_slides(R, scope(), day_no(), areas(), R_grid(), file, metric = 'pop',
                         progress = function(i, n, what) setProgress(i / n, detail = what)))
    })
}
