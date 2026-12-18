# =============================================================================
# Missed places review -- Shiny app (shinyapps.io)
#
# Reviewers across districts go through the map of missed places and mark
# each one Truly Missed / Team Likely Visited / No Under 5 Population /
# Inaccessible, add places the teams missed, and comment.
#
# Missed places: the mop-up target areas (scripts/gts_mopup_target_areas.R)
# joined once into review blocks of <= 500 U5 (make_review_blocks.R), in
# app_data.rds (prep_app_data.R), plus places reviewers add by drawing a
# polygon on the map.
#
# Review data (vaccine_buddy database, tables created here on start):
#   mp_marks     each place's current mark; anyone can change it
#   mp_log       every change -- marks, places added / taken off -- with who
#                and when (shown when hovering over a place, and in its panel)
#   mp_comments  comments on a place, with who and when
#   mp_added     places reviewers drew (outline as WKT, estimated U5); the
#                person who added one can take it off again while unmarked
# Reviewers type their name (kept in their browser); no password.
#
# Always the latest: every POLL_MS the app checks for changes (marks,
# comments, added places) and redraws only what changed; clicking a place
# reads it fresh from the database (with the valid GTS points inside it so
# far); and a mark is only saved if no one changed the place since the
# reviewer last saw it.
#
# GTS tracks layer (off by default): valid team routes and points, all days
# of the round up to when app_data.rds was built; only what is on screen is
# sent (lines from ~district zoom, points at street zoom).
#
# Run locally (from vaccine_buddy/, DB tunnel on localhost:15432):
#   Sys.setenv(VB_DB_HOST = 'localhost', VB_DB_PORT = '15432'); shiny::runApp('missed_places_review')
# Deploy: source('missed_places_review/deploy.R') from vaccine_buddy/
# =============================================================================

library(shiny)
library(shinyjs)
library(leaflet)
library(leaflet.extras)   # polygon drawing
library(sf)
library(pool)
library(DBI)
library(RPostgres)
sf_use_s2(FALSE)

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

# Settings from .env (this folder's on shinyapps.io, else vaccine_buddy/.env).
# Variables already set (e.g. the local tunnel) win over the file.
local({
  f <- c('.env', '../.env')[file.exists(c('.env', '../.env'))][1]
  if (is.na(f)) return()
  for (ln in readLines(f, warn = FALSE)) {
    m <- regmatches(ln, regexec('^\\s*([A-Za-z_][A-Za-z0-9_]*)\\s*=\\s*(.*?)\\s*$', ln))[[1]]
    if (length(m) == 3 && !nzchar(Sys.getenv(m[2]))) do.call(Sys.setenv, stats::setNames(list(gsub('^["\']|["\']$', '', m[3])), m[2]))
  }
})

TZ            <- 'Africa/Mogadishu'
POLL_MS       <- 10000   # how often each open app checks the database for changes
HOVER_LOG_MAX <- 6       # latest log lines shown when hovering over a place
TRACK_LINE_ZOOM  <- 15   # GTS track lines shown from this zoom in...
TRACK_POINT_ZOOM <- 17   # ...and points from this one
TRACK_COLOR   <- '#38bdf8'
MAX_ACCURACY_M <- 50     # GPS points worse than this aren't counted (as Vaccine Buddy)

# Marks, in the order the buttons and cards show them, with their neon colours
STATUS <- data.frame(
  key   = c('unreviewed', 'truly_missed', 'team_visited', 'no_u5', 'inaccessible'),
  label = c('Not reviewed', 'Truly Missed', 'Team Likely Visited', 'No Under 5 Population', 'Inaccessible'),
  color = c('#ff00e6', '#ff3d00', '#39ff14', '#00e5ff', '#fff200'),
  stringsAsFactors = FALSE)
MARKS <- STATUS$key[-1]
st_label <- function(k) STATUS$label[match(k, STATUS$key)]
st_color <- function(k) STATUS$color[match(k, STATUS$key)]

# --- Data bundle ----------------------------------------------------------------
dat    <- readRDS('app_data.rds')
ROUND  <- dat$round_id
PLACES <- dat$places                 # the review blocks
CELLS  <- dat$cells                  # GTS grid, for adding places
HA     <- dat$health_areas
DIST   <- dat$districts
TRK_L  <- dat$track_lines
TRK_P  <- dat$track_points
UTM    <- 32600 + floor((mean(CELLS$lon) + 180) / 6) + 1
PLACES$has <- strsplit(PLACES$ha_names, '; ', fixed = TRUE)   # health areas each block touches

# Added places: outline (drawn, WKT; or grid cells joined, for the first
# test ones), the health areas it touches and its district -- kept per app
# process (an added place never changes shape)
.added_cache <- new.env()
added_info <- function(id, cells, geom) {
  if (!is.null(.added_cache[[id]])) return(.added_cache[[id]])
  g <- if (!is.na(geom) && nzchar(geom)) st_as_sfc(geom, crs = 4326)
       else st_union(st_geometry(CELLS)[CELLS$tgt_id %in% strsplit(cells %||% '', ',', fixed = TRUE)[[1]]])
  h <- HA[lengths(st_intersects(HA, g)) > 0, ]
  .added_cache[[id]] <- list(geom = g, has = sort(unique(h$health_area)),
                             district = if (nrow(h)) names(sort(table(h$district), decreasing = TRUE))[1] else NA_character_)
}

#' Children under 5 in a drawn outline: the GTS grid's estimate of each cell
#' it overlaps, times the share of the cell inside it.
estimate_u5 <- function(g) {
  i <- which(lengths(st_intersects(CELLS, g)) > 0)
  if (!length(i)) return(0)
  cu <- st_sf(k = seq_along(i), geometry = st_transform(st_geometry(CELLS)[i], UTM))
  part <- suppressWarnings(st_intersection(cu, st_transform(g, UTM)))
  share <- as.numeric(st_area(part)) / as.numeric(st_area(cu))[part$k]
  sum(CELLS$u5_pop[i][part$k] * share, na.rm = TRUE)
}

# --- Database ---------------------------------------------------------------------
env1 <- function(keys, default = '') { for (k in keys) { v <- Sys.getenv(k); if (nzchar(v)) return(v) }; default }
db <- tryCatch(pool::dbPool(
  drv = RPostgres::Postgres(),
  host = env1(c('VB_DB_HOST', 'DB_HOST')), port = as.integer(env1(c('VB_DB_PORT', 'DB_PORT'), '5432')),
  dbname = env1('VB_DB_NAME', 'vaccine_buddy'), user = env1(c('VB_DB_USER', 'DB_USER')),
  password = env1(c('VB_DB_PASSWORD', 'DB_PASSWORD')), sslmode = env1(c('VB_DB_SSL', 'DB_SSL'), 'require'),
  minSize = 1L, maxSize = 5L, idleTimeout = 300000L), error = function(e) { message('DB connection failed: ', conditionMessage(e)); NULL })
onStop(function() if (!is.null(db)) pool::poolClose(db))
q <- function(sql, params = NULL) DBI::dbGetQuery(db, sql, params = params)
x <- function(sql, params = NULL) DBI::dbExecute(db, sql, params = params)

if (!is.null(db)) tryCatch(for (s in c(
  "CREATE TABLE IF NOT EXISTS mp_marks (
     round_id INTEGER NOT NULL, place_id TEXT NOT NULL,
     mark TEXT NOT NULL CHECK (mark IN ('truly_missed', 'team_visited', 'no_u5', 'inaccessible')),
     marked_by TEXT NOT NULL, marked_at TIMESTAMPTZ NOT NULL DEFAULT NOW(),
     PRIMARY KEY (round_id, place_id))",
  "CREATE TABLE IF NOT EXISTS mp_log (
     log_id SERIAL PRIMARY KEY, round_id INTEGER NOT NULL, place_id TEXT NOT NULL,
     action TEXT NOT NULL CHECK (action IN ('mark', 'added', 'removed')),
     value TEXT, previous TEXT,            -- mark: new and previous mark key; added: the note
     changed_by TEXT NOT NULL, changed_at TIMESTAMPTZ NOT NULL DEFAULT NOW())",
  "CREATE INDEX IF NOT EXISTS idx_mp_log ON mp_log(round_id, place_id)",
  "CREATE TABLE IF NOT EXISTS mp_comments (
     comment_id SERIAL PRIMARY KEY, round_id INTEGER NOT NULL, place_id TEXT NOT NULL,
     author TEXT NOT NULL, body TEXT NOT NULL, created_at TIMESTAMPTZ NOT NULL DEFAULT NOW())",
  "CREATE INDEX IF NOT EXISTS idx_mp_comments ON mp_comments(round_id, place_id)",
  "CREATE TABLE IF NOT EXISTS mp_added (
     added_id SERIAL PRIMARY KEY, round_id INTEGER NOT NULL,
     cells TEXT,                           -- (first test places: GTS grid cells, comma-separated)
     note TEXT, added_by TEXT NOT NULL, added_at TIMESTAMPTZ NOT NULL DEFAULT NOW(),
     removed_by TEXT, removed_at TIMESTAMPTZ)",                 # place_id = 'ADD-' || added_id
  "ALTER TABLE mp_added ALTER COLUMN cells DROP NOT NULL",
  "ALTER TABLE mp_added ADD COLUMN IF NOT EXISTS geom TEXT",     # drawn outline, WKT (EPSG:4326)
  "ALTER TABLE mp_added ADD COLUMN IF NOT EXISTS u5 NUMERIC"
)) x(s), error = function(e) message('Could not create review tables: ', conditionMessage(e)))

LOG_SQL <- 'SELECT log_id, place_id, action, value, previous, changed_by, changed_at FROM mp_log WHERE round_id = $1'
db_review <- function() list(
  marks = q('SELECT place_id, mark, marked_by, marked_at FROM mp_marks WHERE round_id = $1', list(ROUND)),
  added = q("SELECT 'ADD-' || added_id AS place_id, cells, geom, u5, note, added_by, added_at FROM mp_added
              WHERE round_id = $1 AND removed_at IS NULL ORDER BY added_id", list(ROUND)),
  log   = q(paste(LOG_SQL, 'ORDER BY log_id'), list(ROUND)),
  ncom  = q('SELECT place_id, count(*)::int AS n FROM mp_comments WHERE round_id = $1 GROUP BY place_id', list(ROUND)))

#' One place, read fresh: its mark, log and comments.
db_place <- function(id) list(
  mark     = q('SELECT mark, marked_by, marked_at FROM mp_marks WHERE round_id = $1 AND place_id = $2', list(ROUND, id)),
  log      = q(paste(LOG_SQL, 'AND place_id = $2 ORDER BY log_id'), list(ROUND, id)),
  comments = q('SELECT author, body, created_at FROM mp_comments WHERE round_id = $1 AND place_id = $2 ORDER BY created_at', list(ROUND, id)))
last_log_id <- function(id) q('SELECT max(log_id) AS m FROM mp_log WHERE round_id = $1 AND place_id = $2', list(ROUND, id))$m %||% NA

#' Valid GTS points (accuracy <= MAX_ACCURACY_M) inside a place so far,
#' read fresh: list(n, teams, last).
db_points_in <- function(geom) {
  bb <- st_bbox(geom)
  p <- q('SELECT team_name, ts, lon, lat FROM gts_points WHERE round_id = $1 AND valid
            AND (accuracy_m IS NULL OR accuracy_m <= $6)
            AND lon BETWEEN $2 AND $3 AND lat BETWEEN $4 AND $5',
         list(ROUND, bb[['xmin']], bb[['xmax']], bb[['ymin']], bb[['ymax']], MAX_ACCURACY_M))
  if (nrow(p)) p <- p[lengths(st_intersects(st_as_sf(p, coords = c('lon', 'lat'), crs = 4326), geom)) > 0, ]
  list(n = nrow(p), teams = sort(unique(stats::na.omit(p$team_name))), last = if (nrow(p)) max(p$ts))
}

# Cheap "has anything changed?" check, run every POLL_MS
tok_review <- function() tryCatch(q(
  "SELECT concat_ws('|',
     (SELECT coalesce(max(log_id), 0) FROM mp_log WHERE round_id = $1),
     (SELECT coalesce(max(comment_id), 0) FROM mp_comments WHERE round_id = $1)) AS t", list(ROUND))$t, error = function(e) NA)

fmt_t <- function(t) format(t, '%d %b %H:%M', tz = TZ)
fmt_n <- function(n) format(round(n), big.mark = ',')
esc   <- htmltools::htmlEscape

#' Log rows as readable lines (newest first).
log_lines <- function(lg) {
  if (is.null(lg) || nrow(lg) == 0) return(character(0))
  lg <- lg[order(-lg$log_id), ]
  what <- ifelse(lg$action == 'mark',
                 paste0(st_label(lg$value), ifelse(is.na(lg$previous), '', paste0(' (was ', st_label(lg$previous), ')'))),
                 ifelse(lg$action == 'added', paste0('added as missed', ifelse(is.na(lg$value), '', paste0(': ', lg$value))),
                        'taken off the map'))
  sprintf('%s – %s: %s', fmt_t(lg$changed_at), lg$changed_by, what)
}

# --- UI ------------------------------------------------------------------------------
ha_choices <- function(district = '') {
  h <- HA[if (nzchar(district)) HA$district == district else TRUE, ]
  h <- h[order(h$district, h$health_area), ]
  ch <- stats::setNames(paste(h$district, h$health_area, sep = '||'), h$health_area)
  if (nzchar(district)) c('All health areas' = '', ch) else c('All health areas' = '', split(ch, h$district))
}

ui <- fillPage(
  title = 'Missed places review',
  useShinyjs(),
  tags$head(tags$link(rel = 'stylesheet', href = 'styles.css'), tags$script(src = 'app.js'),
            tags$meta(name = 'viewport', content = 'width=device-width, initial-scale=1')),
  div(id = 'app',
    div(id = 'topbar',
      span(id = 'title', 'Missed places review'),
      div(class = 'sel', selectInput('district', NULL, c('All districts' = '', sort(DIST$district)), width = '170px')),
      div(class = 'sel', selectInput('ha', NULL, ha_choices(), width = '210px')),
      actionButton('add_mode', 'Add missed place', icon = icon('plus'), class = 'tb-btn'),
      div(class = 'tb-right',
        actionButton('refresh', NULL, icon = icon('rotate'), class = 'tb-btn', title = 'Refresh data now'),
        actionButton('who', textOutput('me_label', inline = TRUE), icon = icon('user'), class = 'tb-btn', title = 'Change your name'))),
    uiOutput('cards', class = 'cards'),
    div(id = 'map-wrap',
      leafletOutput('map', height = '100%'),
      uiOutput('track_hint'),
      # the comment box stays outside uiOutput, so a refresh doesn't clear what is being typed
      hidden(div(id = 'panel', actionLink('panel_close', icon('xmark'), class = 'panel-close'), uiOutput('panel_body'),
                 textAreaInput('comment_text', NULL, placeholder = 'Add a comment', width = '100%', rows = 2, resize = 'vertical'),
                 actionButton('comment_add', 'Comment', class = 'btn-sm'))))))

# --- Server ----------------------------------------------------------------------------
server <- function(input, output, session) {
  if (is.null(db)) {
    showModal(modalDialog(title = 'No database connection', 'The review database could not be reached. Please try again later.', footer = NULL))
    return()
  }

  # Who is reviewing: typed once, kept in the browser (app.js)
  me <- reactiveVal('')
  name_modal <- function(why = NULL) showModal(modalDialog(
    title = 'Your name', easyClose = nzchar(me()),
    if (!is.null(why)) p(why),
    p('Your name is saved with every mark, comment and place you add.'),
    textInput('name_in', NULL, me(), placeholder = 'First and last name', width = '100%'),
    footer = actionButton('name_ok', 'Continue', class = 'btn-primary')))
  observeEvent(input$stored_name, {
    n <- trimws(input$stored_name %||% '')
    if (nchar(n) >= 2) me(n) else name_modal()
  }, once = TRUE)   # app.js sends it on connect ('' if none saved)
  observeEvent(input$who, name_modal())
  observeEvent(input$name_ok, {
    n <- trimws(input$name_in %||% '')
    if (nchar(n) < 2 || nchar(n) > 60) return(showNotification('Please type your name (2 to 60 letters).', type = 'warning'))
    me(n); session$sendCustomMessage('store_name', list(name = n)); removeModal()
  })
  output$me_label <- renderText(if (nzchar(me())) me() else 'Your name')
  need_name <- function() { if (nzchar(me())) return(FALSE); name_modal('Please add your name first.'); TRUE }

  # --- Review data, refreshed automatically -----------------------------------------
  rbump <- reactiveVal(0)   # refresh button, own changes, clicking a place
  observeEvent(input$refresh, { rbump(rbump() + 1); showNotification('Data refreshed.', duration = 2) })
  review_tok <- reactivePoll(POLL_MS, session, tok_review, function() tok_review())
  review <- reactive({ review_tok(); rbump(); db_review() })

  # Every place: the review blocks, then the places reviewers added
  places <- reactive({
    r <- review()
    ad <- r$added
    info <- lapply(seq_len(nrow(ad)), function(i) added_info(ad$place_id[i], ad$cells[i], ad$geom[i]))
    ad_u5 <- vapply(seq_len(nrow(ad)), function(i) if (!is.na(ad$u5[i])) as.numeric(ad$u5[i]) else estimate_u5(info[[i]]$geom), 0)
    p <- data.frame(
      place_id = c(PLACES$place_id, ad$place_id),
      district = c(PLACES$district, vapply(info, function(z) z$district, '')),
      ha_names = c(PLACES$ha_names, vapply(info, function(z) paste(z$has, collapse = '; '), '')),
      u5 = c(PLACES$u5, ad_u5),
      added = c(rep(FALSE, nrow(PLACES)), rep(TRUE, nrow(ad))),
      added_by = c(rep(NA_character_, nrow(PLACES)), ad$added_by),
      stringsAsFactors = FALSE)
    p$has <- c(PLACES$has, lapply(info, `[[`, 'has'))
    mk <- match(p$place_id, r$marks$place_id)
    p$status <- ifelse(is.na(mk), 'unreviewed', r$marks$mark[mk])
    ll <- rep(NA_integer_, nrow(p))
    if (nrow(r$log)) ll <- as.integer(tapply(r$log$log_id, r$log$place_id, max)[p$place_id])
    p$last_log <- ifelse(is.na(ll), 0L, ll)
    k <- r$ncom$n[match(p$place_id, r$ncom$place_id)]; p$n_comments <- ifelse(is.na(k), 0L, k)
    p
  })
  place_geom <- function(p) st_sfc(lapply(seq_len(nrow(p)), function(i)   # outlines of places() rows
    if (p$added[i]) .added_cache[[p$place_id[i]]]$geom[[1]] else st_geometry(PLACES)[[match(p$place_id[i], PLACES$place_id)]]), crs = 4326)

  # --- Map -------------------------------------------------------------------------------
  output$map <- renderLeaflet({
    bb <- st_bbox(DIST)
    leaflet(options = leafletOptions(preferCanvas = TRUE, zoomSnap = 0.5, zoomDelta = 0.5, maxZoom = 20)) |>
      addMapPane('bounds', 405) |> addMapPane('tracks', 410) |> addMapPane('places', 420) |> addMapPane('sel', 430) |>
      addProviderTiles(providers$Esri.WorldImagery, group = 'Satellite', options = providerTileOptions(maxNativeZoom = 18, maxZoom = 20)) |>
      addProviderTiles(providers$OpenStreetMap, group = 'Street', options = providerTileOptions(maxNativeZoom = 19, maxZoom = 20)) |>
      # boundaries: a dark line under a light one, visible on both basemaps
      addPolygons(data = HA, group = 'Health areas', fill = FALSE, color = '#000', weight = 3, opacity = 0.35, options = pathOptions(pane = 'bounds', interactive = FALSE)) |>
      addPolygons(data = HA, group = 'Health areas', fill = FALSE, color = '#fff', weight = 1, opacity = 0.9, dashArray = '4 3', options = pathOptions(pane = 'bounds', interactive = FALSE)) |>
      addPolygons(data = DIST, group = 'Districts', fill = FALSE, color = '#000', weight = 5, opacity = 0.5, options = pathOptions(pane = 'bounds', interactive = FALSE)) |>
      addPolygons(data = DIST, group = 'Districts', fill = FALSE, color = '#fff', weight = 2.5, opacity = 1, options = pathOptions(pane = 'bounds', interactive = FALSE)) |>
      addLayersControl(baseGroups = c('Satellite', 'Street'), overlayGroups = c('Districts', 'Health areas', 'Vaccine Buddy tracks'),
                       options = layersControlOptions(collapsed = FALSE), position = 'topleft') |>
      # polygon drawing only (the "Add missed place" button starts it too)
      addDrawToolbar(targetGroup = 'draw', position = 'topleft', polylineOptions = FALSE, rectangleOptions = FALSE,
                     circleOptions = FALSE, markerOptions = FALSE, circleMarkerOptions = FALSE, editOptions = FALSE,
                     polygonOptions = drawPolygonOptions(showArea = FALSE, repeatMode = FALSE,
                       shapeOptions = drawShapeOptions(color = '#ffffff', weight = 2, fillColor = '#ffffff', fillOpacity = 0.3))) |>
      hideGroup('Vaccine Buddy tracks') |>
      addControl(className = 'mp-legend-wrap', html = paste0('<div class="mp-legend">',
                               paste0('<div><i style="background:', STATUS$color, '"></i>', STATUS$label, '</div>', collapse = ''),
                               '<div><i class="dashed"></i>Added by a reviewer</div></div>'), position = 'bottomleft') |>
      fitBounds(bb[['xmin']], bb[['ymin']], bb[['xmax']], bb[['ymax']])
  })

  # Hover text: the place, its mark and its latest log lines
  hover <- function(u) {
    lg <- isolate(review())$log
    lg <- split(lg, lg$place_id)
    lapply(seq_len(nrow(u)), function(j) {
      ln <- log_lines(lg[[u$place_id[j]]])
      more <- length(ln) - HOVER_LOG_MAX
      htmltools::HTML(paste0(
        '<b>', esc(u$place_id[j]), '</b> · ', esc(u$ha_names[j]), '<br>~', fmt_n(u$u5[j]), ' U5 · ',
        '<span style="color:', st_color(u$status[j]), ';text-shadow:0 0 1px #000">&#9632;</span> ', st_label(u$status[j]),
        if (u$n_comments[j] > 0) sprintf(' · %d comment%s', u$n_comments[j], if (u$n_comments[j] == 1) '' else 's'),
        if (length(ln)) paste0('<div class="hover-log">', paste(esc(utils::head(ln, HOVER_LOG_MAX)), collapse = '<br>'),
                               if (more > 0) sprintf('<br><i>… %d earlier</i>', more), '</div>')
        else '<div class="hover-log"><i>No changes yet</i></div>'))
    })
  }

  # Places drawn incrementally: only those that appeared, went, or changed
  # (mark, log, comments) are sent to the browser (layerId replaces a shape).
  drawn <- character(0)   # place_id -> drawn signature
  map_ready <- reactiveVal(FALSE)
  observeEvent(input$map_zoom, map_ready(TRUE), once = TRUE)
  observe({
    req(map_ready())
    p <- places()
    sig <- stats::setNames(paste(p$status, p$last_log, p$n_comments), p$place_id)
    gone <- setdiff(names(drawn), names(sig))
    upd <- names(sig)[is.na(drawn[names(sig)]) | drawn[names(sig)] != sig]
    proxy <- leafletProxy('map')
    if (length(gone)) removeShape(proxy, gone)
    u <- p[match(upd, p$place_id), ]
    for (k in base::unique(paste(u$status, u$added))) {
      j <- which(paste(u$status, u$added) == k)
      col <- st_color(u$status[j][1]); add <- u$added[j][1]
      proxy <- addPolygons(proxy, data = st_sf(id = u$place_id[j], geometry = place_geom(u[j, ])), layerId = u$place_id[j],
                           group = 'places', label = hover(u[j, ]), labelOptions = labelOptions(className = 'place-label', direction = 'auto'),
                           color = col, weight = if (add) 2.5 else 1.5, opacity = 1, dashArray = if (add) '5 4' else NULL,
                           fillColor = col, fillOpacity = 0.4, options = pathOptions(pane = 'places'),
                           highlightOptions = highlightOptions(weight = 4, fillOpacity = 0.6))
    }
    drawn <<- sig
  })

  # GTS tracks layer: what's on screen, redrawn after the map stops moving
  tracks_on <- reactive('Vaccine Buddy tracks' %in% input$map_groups)
  view <- debounce(reactive(list(b = input$map_bounds, z = input$map_zoom)), 400)
  observe({
    proxy <- leafletProxy('map') |> clearGroup('Vaccine Buddy tracks')
    v <- view(); req(tracks_on(), v$b, v$z)
    if (v$z < TRACK_LINE_ZOOM) return()
    ln <- TRK_L[TRK_L$xmax >= v$b$west & TRK_L$xmin <= v$b$east & TRK_L$ymax >= v$b$south & TRK_L$ymin <= v$b$north, ]
    if (nrow(ln)) proxy <- addPolylines(proxy, data = ln, group = 'Vaccine Buddy tracks', color = TRACK_COLOR, weight = 1.5, opacity = 0.85,
                                        label = ~team_name, options = pathOptions(pane = 'tracks'))
    if (v$z >= TRACK_POINT_ZOOM) {
      pt <- TRK_P[TRK_P$lon >= v$b$west & TRK_P$lon <= v$b$east & TRK_P$lat >= v$b$south & TRK_P$lat <= v$b$north, ]
      if (nrow(pt)) addCircleMarkers(proxy, data = pt, lng = ~lon, lat = ~lat, group = 'Vaccine Buddy tracks', radius = 2.5,
                                     color = '#0b1020', weight = 0.8, opacity = 0.9, fillColor = TRACK_COLOR, fillOpacity = 1,
                                     label = ~sprintf('%s · %s', team, fmt_t(ts)), options = pathOptions(pane = 'tracks'))
    }
  })
  output$track_hint <- renderUI({
    req(tracks_on()); z <- view()$z; req(z)
    msg <- if (z < TRACK_LINE_ZOOM) 'Zoom in to see Vaccine Buddy tracks'
           else if (z < TRACK_POINT_ZOOM) 'Zoom in further to see Vaccine Buddy points'
    tagList(if (!is.null(msg)) div(class = 'track-hint', msg),
            div(class = 'track-note', sprintf('Vaccine Buddy tracks (valid points), all days, to %s', fmt_t(dat$tracks_to))))
  })

  # Zoom to a district or health area (outlined)
  zoom_to <- function(shape) {
    proxy <- leafletProxy('map') |> clearGroup('zoom_hl')
    if (is.null(shape)) { bb <- st_bbox(DIST); return(flyToBounds(proxy, bb[['xmin']], bb[['ymin']], bb[['xmax']], bb[['ymax']])) }
    bb <- st_bbox(shape)
    proxy |> addPolygons(data = shape, group = 'zoom_hl', fill = FALSE, color = '#fff', weight = 4, opacity = 1,
                         options = pathOptions(pane = 'bounds', interactive = FALSE)) |>
      flyToBounds(bb[['xmin']], bb[['ymin']], bb[['xmax']], bb[['ymax']])
  }
  observeEvent(input$district, {
    updateSelectInput(session, 'ha', choices = ha_choices(input$district), selected = '')
    zoom_to(if (nzchar(input$district)) DIST[DIST$district == input$district, ])
  }, ignoreInit = TRUE)
  observeEvent(input$ha, {
    if (nzchar(input$ha)) zoom_to(HA[paste(HA$district, HA$health_area, sep = '||') == input$ha, ])
    else zoom_to(if (nzchar(input$district)) DIST[DIST$district == input$district, ])
  }, ignoreInit = TRUE)

  # --- Summary cards (for the district / health area chosen) ------------------------------
  output$cards <- renderUI({
    p <- places()
    h <- input$ha %||% ''; d <- input$district %||% ''
    keep <- if (nzchar(h)) { hd <- strsplit(h, '||', fixed = TRUE)[[1]]; p$district == hd[1] & vapply(p$has, function(x) hd[2] %in% x, TRUE) }
            else if (nzchar(d)) p$district == d else rep(TRUE, nrow(p))
    p <- p[keep, ]
    card <- function(label, i, color = NULL) div(class = 'card',
      if (!is.null(color)) tags$i(class = 'swatch', style = paste0('background:', color)),
      div(class = 'card-n', fmt_n(sum(i))), div(class = 'card-l', label),
      div(class = 'card-u5', sprintf('~%s U5', fmt_n(sum(p$u5[i])))))
    tagList(card('Missed places', rep(TRUE, nrow(p))),
            lapply(seq_len(nrow(STATUS)), function(s) card(STATUS$label[s], p$status == STATUS$key[s], STATUS$color[s])),
            card('Added by reviewers', p$added))
  })

  # --- Place panel: read fresh from the database on every click ---------------------------
  sel <- reactiveVal(NULL)   # selected place_id
  clicked <- reactiveVal(0)
  observeEvent(input$map_shape_click, {
    id <- input$map_shape_click$id
    if (isTRUE(drawing()) || is.null(id) || !id %in% isolate(places()$place_id)) return()
    sel(id); clicked(clicked() + 1)
    rbump(rbump() + 1)   # and bring the whole map up to date too
  })
  observeEvent(input$panel_close, sel(NULL))
  observeEvent(sel(), updateTextAreaInput(session, 'comment_text', value = ''))
  sel_row <- reactive({ id <- sel(); req(id); p <- places(); p[p$place_id == id, ] })
  observe({
    id <- sel(); proxy <- leafletProxy('map') |> clearGroup('sel')
    shinyjs::toggle('panel', condition = !is.null(id))
    if (is.null(id)) return()
    r <- isolate(sel_row()); req(nrow(r) == 1)
    proxy |> addPolygons(data = st_sf(geometry = place_geom(r)), group = 'sel', fill = FALSE, color = '#fff', weight = 5, opacity = 1,
                         options = pathOptions(pane = 'sel', interactive = FALSE))
  })
  detail <- reactive({ id <- sel(); req(id); clicked(); review_tok(); rbump(); db_place(id) })
  gts_in <- reactive({ id <- sel(); req(id); clicked(); r <- isolate(sel_row()); req(nrow(r) == 1); db_points_in(place_geom(r)) })

  output$panel_body <- renderUI({
    id <- sel(); req(id); r <- sel_row()
    if (nrow(r) == 0) return(div(h4('No longer on the map'), p('This added place was taken off the map.')))
    d <- detail(); g <- gts_in()
    status <- if (nrow(d$mark)) d$mark$mark else 'unreviewed'
    ln <- log_lines(d$log); cm <- d$comments
    ctr <- st_coordinates(suppressWarnings(st_point_on_surface(place_geom(r))))
    tagList(
      div(class = 'p-head', tags$i(class = 'swatch', style = paste0('background:', st_color(status))),
          div(div(class = 'p-title', id), div(class = 'p-sub', sprintf('%s · %s', r$ha_names, r$district)))),
      div(class = 'p-facts',
        div(sprintf('~%s children under 5', fmt_n(r$u5)),
            if (!r$added) sprintf(' · %d mop-up target area%s', PLACES$n_tas[PLACES$place_id == id], if (PLACES$n_tas[PLACES$place_id == id] == 1) '' else 's')),
        div(if (g$n == 0) 'No valid Vaccine Buddy GPS points inside so far'
            else sprintf('%s valid Vaccine Buddy GPS point%s inside so far (latest %s; %s)', fmt_n(g$n), if (g$n == 1) '' else 's',
                         fmt_t(g$last), paste(g$teams, collapse = ', '))),
        if (r$added) div(sprintf('Added by %s', r$added_by)),
        tags$a(href = sprintf('https://www.google.com/maps/dir/?api=1&destination=%.6f,%.6f', ctr[1, 2], ctr[1, 1]), target = '_blank', 'Directions')),
      if (status != 'unreviewed') div(class = 'p-marked', style = paste0('--c:', st_color(status)),
        tags$b(st_label(status)), div(class = 'p-sub', sprintf('Marked by %s, %s', d$mark$marked_by, fmt_t(d$mark$marked_at)))),
      div(class = 'p-marks',
        div(class = 'p-label', if (status == 'unreviewed') 'Mark this place' else 'Change the mark'),
        lapply(MARKS, function(k) tags$button(class = paste('mark-btn', if (k == status) 'current'), style = paste0('--c:', st_color(k)),
          disabled = if (k == status) NA,
          onclick = sprintf("Shiny.setInputValue('mark_req', {id: %s, mark: '%s', n: Math.random()}, {priority: 'event'})",
                            jsonlite::toJSON(id, auto_unbox = TRUE), k),
          st_label(k))),
        if (r$added && status == 'unreviewed' && identical(r$added_by, me()))
          actionLink('remove_added', 'Take this added place off the map', class = 'p-remove')),
      div(class = 'p-label', sprintf('Log (%d)', length(ln))),
      div(class = 'p-log', if (length(ln)) lapply(ln, div) else div(class = 'p-sub', 'No changes yet')),
      div(class = 'p-label', sprintf('Comments (%d)', nrow(cm))),
      div(class = 'p-comments', lapply(seq_len(nrow(cm)), function(i) div(class = 'cmt',
        div(class = 'cmt-h', tags$b(cm$author[i]), span(fmt_t(cm$created_at[i]))), div(cm$body[i])))))
  })

  # Marking: read the place again, confirm, and save only if nobody changed
  # it in between (else show the change and ask again)
  pending_mark <- reactiveVal(NULL)
  observeEvent(input$mark_req, {
    if (need_name()) return()
    m <- input$mark_req; req(m$mark %in% MARKS)
    cur <- q('SELECT mark, marked_by, marked_at FROM mp_marks WHERE round_id = $1 AND place_id = $2', list(ROUND, m$id))
    m$seen <- last_log_id(m$id)
    pending_mark(m)
    showModal(modalDialog(title = 'Mark this place', easyClose = TRUE,
      p(HTML(sprintf('Mark <b>%s</b> as <b style="color:%s;text-shadow:0 0 1px #000">%s</b>?', esc(m$id), st_color(m$mark), st_label(m$mark)))),
      p(class = 'muted', if (nrow(cur)) sprintf('Now: %s (by %s, %s). The change is logged with your name.',
                                                 st_label(cur$mark), cur$marked_by, fmt_t(cur$marked_at))
                         else 'Not marked yet. The mark is logged with your name.'),
      footer = tagList(modalButton('Cancel'), actionButton('mark_ok', 'Mark', class = 'btn-primary'))))
  })
  observeEvent(input$mark_ok, {
    m <- pending_mark(); removeModal(); pending_mark(NULL); req(m)
    ok <- pool::poolWithTransaction(db, function(con) {
      DBI::dbExecute(con, 'SELECT pg_advisory_xact_lock(hashtext($1))', list(paste(ROUND, m$id)))   # one change at a time per place
      now <- DBI::dbGetQuery(con, 'SELECT max(log_id) AS m FROM mp_log WHERE round_id = $1 AND place_id = $2', list(ROUND, m$id))$m
      if (!identical(as.numeric(now %||% NA), as.numeric(m$seen %||% NA))) return(FALSE)
      prev <- DBI::dbGetQuery(con, 'SELECT mark FROM mp_marks WHERE round_id = $1 AND place_id = $2', list(ROUND, m$id))$mark
      DBI::dbExecute(con, 'INSERT INTO mp_marks (round_id, place_id, mark, marked_by) VALUES ($1, $2, $3, $4)
                           ON CONFLICT (round_id, place_id) DO UPDATE SET mark = EXCLUDED.mark, marked_by = EXCLUDED.marked_by, marked_at = NOW()',
                     list(ROUND, m$id, m$mark, me()))
      DBI::dbExecute(con, "INSERT INTO mp_log (round_id, place_id, action, value, previous, changed_by) VALUES ($1, $2, 'mark', $3, $4, $5)",
                     list(ROUND, m$id, m$mark, if (length(prev)) prev else NA_character_, me()))
      TRUE
    })
    if (!ok) showNotification('Someone changed this place a moment ago – its latest state is shown now. Mark it again if needed.',
                              type = 'warning', duration = 8)
    rbump(rbump() + 1)
  })

  observeEvent(input$comment_add, {
    if (need_name()) return()
    txt <- trimws(input$comment_text %||% ''); id <- sel(); req(id)
    if (!nzchar(txt)) return()
    x('INSERT INTO mp_comments (round_id, place_id, author, body) VALUES ($1, $2, $3, $4)', list(ROUND, id, me(), substr(txt, 1, 2000)))
    updateTextAreaInput(session, 'comment_text', value = ''); rbump(rbump() + 1)
  })

  observeEvent(input$remove_added, {
    id <- sel(); req(id, startsWith(id, 'ADD-'))
    n <- pool::poolWithTransaction(db, function(con) {
      n <- DBI::dbExecute(con, 'UPDATE mp_added SET removed_by = $3, removed_at = NOW()
               WHERE round_id = $1 AND added_id = $2 AND added_by = $3 AND removed_at IS NULL
                 AND NOT EXISTS (SELECT 1 FROM mp_marks m WHERE m.round_id = $1 AND m.place_id = $4)',
               list(ROUND, as.integer(sub('ADD-', '', id)), me(), id))
      if (n) DBI::dbExecute(con, "INSERT INTO mp_log (round_id, place_id, action, changed_by) VALUES ($1, $2, 'removed', $3)", list(ROUND, id, me()))
      n
    })
    if (n == 0) showNotification('It could not be taken off: it has been marked.', type = 'warning')
    sel(NULL); rbump(rbump() + 1)
  })

  # --- Adding missed places: draw a polygon -------------------------------------------------
  # Tap / click the corners, then the first corner (or Finish) to close it.
  drawing <- reactiveVal(FALSE)   # while drawing, clicks on places don't open them
  observeEvent(input$map_draw_start, drawing(TRUE))
  observeEvent(input$map_draw_stop, drawing(FALSE))
  observeEvent(input$add_mode, {
    if (need_name()) return()
    sel(NULL)
    shinyjs::runjs("var b = document.querySelector('#map .leaflet-draw-draw-polygon'); if (b) b.click();")
  })

  pending_add <- reactiveVal(NULL)
  observeEvent(input$map_draw_new_feature, {
    f <- input$map_draw_new_feature
    g <- tryCatch({
      g <- st_geometry(st_read(as.character(jsonlite::toJSON(f, auto_unbox = TRUE, digits = NA)), quiet = TRUE))
      st_make_valid(st_set_crs(st_zm(g), 4326))
    }, error = function(e) NULL)
    if (is.null(g) || length(g) != 1 || !all(st_geometry_type(g) %in% c('POLYGON', 'MULTIPOLYGON')) ||
        as.numeric(st_area(st_transform(g, UTM))) < 1) {
      leafletProxy('map') |> clearGroup('draw')
      return(showNotification('That shape could not be used – please draw the place again.', type = 'warning'))
    }
    if (need_name()) return(leafletProxy('map') |> clearGroup('draw'))
    u5 <- estimate_u5(g)
    has <- sort(unique(HA$health_area[lengths(st_intersects(HA, g)) > 0]))
    pending_add(list(geom = g, u5 = u5))
    showModal(modalDialog(title = 'Add a missed place', easyClose = FALSE,
      p(sprintf('Add this place%s as missed (~%s children under 5, from the population grid)?',
                if (length(has)) paste0(' in ', paste(has, collapse = ', ')) else '', fmt_n(u5))),
      textInput('add_note', NULL, placeholder = 'Note (optional): why it was missed', width = '100%'),
      footer = tagList(actionButton('add_cancel', 'Cancel'), actionButton('add_ok', 'Add', class = 'btn-primary'))))
  })
  end_add <- function() { removeModal(); pending_add(NULL); leafletProxy('map') |> clearGroup('draw') }
  observeEvent(input$add_cancel, end_add())
  observeEvent(input$add_ok, {
    a <- pending_add(); req(a)
    note <- trimws(input$add_note %||% ''); note <- if (nzchar(note)) substr(note, 1, 500) else NA_character_
    pool::poolWithTransaction(db, function(con) {
      id <- DBI::dbGetQuery(con, 'INSERT INTO mp_added (round_id, geom, u5, note, added_by) VALUES ($1, $2, $3, $4, $5) RETURNING added_id',
                            list(ROUND, st_as_text(a$geom[[1]], digits = 7), round(a$u5, 1), note, me()))$added_id
      DBI::dbExecute(con, "INSERT INTO mp_log (round_id, place_id, action, value, changed_by) VALUES ($1, $2, 'added', $3, $4)",
                     list(ROUND, paste0('ADD-', id), note, me()))
    })
    end_add(); rbump(rbump() + 1)
  })
}

shinyApp(ui, server)
