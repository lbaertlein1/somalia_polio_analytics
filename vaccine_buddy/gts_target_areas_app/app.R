# Banadir targeted areas -- Shiny app (SIA 2026 Round 1)
# Swipe comparison of two targeted-area grids (chosen in the sidebar: GTS v1,
# GTS v2, revised, simple 100 m clipped to health areas), one each side
# of a draggable divider, over settlement extents, gridded U5 and area borders,
# with the methods and per-district U5 totals for the two grids in the sidebar.
#
# Data: app_data.rds, built by scripts/prep_target_areas_app.R (run from vaccine_buddy/).
# Run locally:  shiny::runApp("gts_target_areas_app")
# Deploy:       rsconnect::deployApp("gts_target_areas_app", appName = "banadir-target-areas")

library(shiny)
library(bslib)
library(leaflet)
library(leaflet.extras2)
library(sf)
library(terra)

dat <- readRDS("app_data.rds")
pop_ha <- unwrap(dat$pop_ha)
OPTS <- dat$opts                     # key -> label
DEFAULT <- c(left = "gts_v9", right = "revised_v9")

dens_bins <- c(0, 1, 5, 10, 25, 50, 100, 200, Inf)
dens_pal  <- colorBin("YlOrRd", bins = dens_bins, na.color = "transparent")
cell_hl   <- highlightOptions(color = "#00bcd4", weight = 3, opacity = 1, fillOpacity = 0.85, bringToFront = TRUE)

BLANK_TILE <- "data:image/gif;base64,R0lGODlhAQABAIAAAAAAAP///yH5BAEAAAAALAAAAAABAAEAAAIBRAA7"   # 1 px transparent

G <- c(set = "Settlement extents", pop = "Gridded U5 population", ta = "Team areas", ha = "Health areas",
       dist = "Districts")

css <- "
  .bslib-sidebar-layout > .sidebar { font-size: 12px; }
  .main-map { padding: 0 !important; }
  table.rt, table.pt { width: 100%; border-collapse: collapse; }
  table.rt td, table.rt th { border-top: 1px solid #eee; padding: 4px 5px; vertical-align: top; text-align: left; }
  table.rt th { font-weight: 600; border-top: none; }
  table.rt td:first-child { color: #555; width: 24%; }
  table.pt th { font-weight: 600; text-align: right; padding: 3px 4px; border-bottom: 1px solid #ccc; vertical-align: bottom; }
  table.pt td { padding: 2px 4px; border-bottom: 1px solid #f0f0f0; font-variant-numeric: tabular-nums; }
  table.pt tfoot td { border-top: 2px solid #999; border-bottom: none; }
  .note { color: #666; margin-top: 6px; line-height: 1.35; }
  .side-pick .form-group { margin-bottom: 0; }
  .side-pick label { font-weight: 600; }
  .swipe-lab { background: rgba(255,255,255,0.9); padding: 3px 8px; border-radius: 4px; font-weight: 600; font-size: 13px; }
"

choices <- setNames(names(OPTS), unname(OPTS))
ui <- page_sidebar(
  title = "Banadir targeted areas — SIA 2026 Round 1",
  theme = bs_theme(version = 5, preset = "shiny"),
  fillable = TRUE,
  sidebar = sidebar(
    position = "right", width = 460, open = "always",
    div(class = "side-pick", layout_columns(
      selectInput("left",  "◀ Left of divider",  choices, DEFAULT[["left"]]),
      selectInput("right", "Right of divider ▶", choices, DEFAULT[["right"]]))),
    card(card_header("Methods"), uiOutput("methods")),
    card(card_header("Under-5 population per district"), uiOutput("table")),
    tags$div(class = "note", paste("Data built", dat$built))
  ),
  tags$head(tags$style(HTML(css))),
  card(full_screen = TRUE, class = "main-map", leafletOutput("map"))
)

# ---- Map ----------------------------------------------------------------------
# Each grid sits in its own pane ("left" / "right"); the side-by-side control clips
# each pane at the divider. Each pane is anchored by an invisible tile layer, which
# is how the control finds it. Changing a dropdown redraws only that side's grid.
add_grid <- function(map, key, side) {
  addPolygons(map, data = dat$grids[[key]], group = paste0(side, "_grid"), fillColor = ~dens_pal(dens),
              fillOpacity = 0.65, color = "#222222", weight = 0.9, opacity = 0.85, popup = ~popup,
              highlightOptions = cell_hl, options = pathOptions(pane = side))
}
side_label <- function(map, key, side) {
  txt <- if (side == "left") paste("&#9664;", OPTS[[key]]) else paste(OPTS[[key]], "&#9654;")
  addControl(map, HTML(sprintf("<div class='swipe-lab'>%s</div>", txt)), layerId = paste0(side, "_lab"),
             position = if (side == "left") "topleft" else "topright")
}

# Built once per R process (not per page load) with the default pair
the_map <- local({
  bb <- st_bbox(dat$districts)
  leaflet(options = leafletOptions(preferCanvas = TRUE)) |>
    addProviderTiles(providers$Esri.WorldGrayCanvas, group = "Light") |>
    addProviderTiles(providers$Esri.WorldImagery, group = "Satellite") |>
    addProviderTiles(providers$Esri.WorldStreetMap, group = "Streets") |>
    addMapPane("left",  zIndex = 390) |>
    addMapPane("right", zIndex = 391) |>
    addTiles(urlTemplate = BLANK_TILE, layerId = "left_anchor", options = tileOptions(pane = "left", opacity = 0)) |>
    addTiles(urlTemplate = BLANK_TILE, layerId = "right_anchor", options = tileOptions(pane = "right", opacity = 0)) |>
    add_grid(DEFAULT[["left"]], "left") |>
    add_grid(DEFAULT[["right"]], "right") |>
    addSidebyside(layerId = "swipe", leftId = "left_anchor", rightId = "right_anchor") |>
    side_label(DEFAULT[["left"]], "left") |>
    side_label(DEFAULT[["right"]], "right") |>
    addRasterImage(pop_ha, colors = dens_pal, opacity = 0.75, group = G[["pop"]], method = "ngb") |>
    addPolygons(data = dat$settle, group = G[["set"]], color = "#6a3d9a", weight = 1.2, opacity = 0.9,
                fillColor = "#6a3d9a", fillOpacity = 0.12, popup = ~popup) |>
    addPolylines(data = dat$ta_lines, group = G[["ta"]], color = "#666666", weight = 1, dashArray = "3 3",
                 opacity = 0.9, label = ~label) |>
    addPolylines(data = dat$ha_lines, group = G[["ha"]], color = "#08519c", weight = 2, opacity = 0.9, label = ~label) |>
    addPolylines(data = dat$dist_lines, group = G[["dist"]], color = "#000000", weight = 3.5, opacity = 0.9,
                 label = ~district) |>
    addLabelOnlyMarkers(data = dat$dist_pts, group = G[["dist"]], label = ~district,
                        labelOptions = labelOptions(noHide = TRUE, direction = "center", textOnly = TRUE,
                                                    style = list("font-weight" = "600", "font-size" = "12px",
                                                                 "text-shadow" = "0 0 3px #fff, 0 0 3px #fff"))) |>
    addLegend("bottomleft", pal = dens_pal, values = c(0.5, 300), title = "U5 per hectare",
              labFormat = labelFormat(between = "–"), opacity = 0.9) |>
    addLayersControl(baseGroups = c("Light", "Satellite", "Streets"), overlayGroups = unname(G),
                     options = layersControlOptions(collapsed = FALSE)) |>
    hideGroup(c(G[["set"]], G[["pop"]], G[["ta"]])) |>
    addScaleBar("bottomright") |>
    fitBounds(bb[["xmin"]], bb[["ymin"]], bb[["xmax"]], bb[["ymax"]])
})

# ---- Sidebar tables ---------------------------------------------------------------
fmt <- function(x) format(round(x), big.mark = ",", scientific = FALSE, trim = TRUE)

methods_html <- function(l, r) {
  m <- dat$methods
  rows <- sprintf("<tr><td>%s</td><td>%s</td><td>%s</td></tr>", m$rule, m[[l]], m[[r]])
  HTML(paste0("<table class='rt'><thead><tr><th></th><th>", OPTS[[l]], "</th><th>", OPTS[[r]], "</th></tr></thead><tbody>",
              paste(rows, collapse = ""), "</tbody></table>"))
}

table_html <- function(l, r) {
  t <- dat$tab
  tot <- data.frame(district = "Banadir total", bra = sum(t$bra), lapply(t[names(OPTS)], sum, na.rm = TRUE))
  vs <- function(a, b) {
    if (is.na(a)) return("<td></td>")
    sprintf("<td style='text-align:right;color:%s'>%+.0f%%</td>", if (abs(a / b - 1) > 0.1) "#b2182b" else "#666",
            100 * (a / b - 1))
  }
  row <- function(d, bold = FALSE) {
    st <- if (bold) ";font-weight:600" else ""
    paste0("<tr><td style='text-align:left", st, "'>", htmltools::htmlEscape(d$district), "</td>",
           sprintf("<td style='text-align:right%s'>%s</td>", st, fmt(d$bra)),
           sprintf("<td style='text-align:right%s'>%s</td>", st, fmt(d[[l]])), vs(d[[l]], d$bra),
           sprintf("<td style='text-align:right%s'>%s</td>", st, fmt(d[[r]])), vs(d[[r]], d$bra), "</tr>")
  }
  HTML(paste0(
    "<table class='pt'><thead><tr><th style='text-align:left'>District</th><th>BRA</th>",
    "<th>", OPTS[[l]], "</th><th>", OPTS[[l]], " vs BRA</th><th>", OPTS[[r]], "</th><th>", OPTS[[r]], " vs BRA</th>",
    "</tr></thead><tbody>",
    paste(vapply(seq_len(nrow(t)), function(i) row(t[i, ]), ""), collapse = ""),
    "</tbody><tfoot>", row(tot, bold = TRUE), "</tfoot></table>",
    "<div class='note'>Red: more than 10% from BRA.</div>"))
}

# ---- Server -------------------------------------------------------------------------
server <- function(input, output, session) {
  output$map <- renderLeaflet(the_map)
  output$methods <- renderUI(methods_html(input$left, input$right))
  output$table   <- renderUI(table_html(input$left, input$right))
  for (side in c("left", "right")) local({
    s <- side
    observeEvent(input[[s]], {
      leafletProxy("map") |> clearGroup(paste0(s, "_grid")) |> add_grid(input[[s]], s) |>
        removeControl(paste0(s, "_lab")) |> side_label(input[[s]], s)
    }, ignoreInit = TRUE)
  })
}

shinyApp(ui, server)
