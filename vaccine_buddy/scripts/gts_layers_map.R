# gts_layers_map.R
# Demonstration map: how the GTS targeted areas and populations for Banadir
# (SIA 2026 Round 1) were built, compared with OSM buildings and WorldPop.
#
# Layers, in build order (each can be toggled and has an opacity slider):
#   A  OSM buildings per 100 m pixel           (comparison)
#   B  WorldPop 2026 U5, raw                   (comparison)
#   C  Novel-T U5 / WorldPop U5 ratio          (comparison)
#   1  Novel-T settlements (buffered building clusters), coloured by OSM overlap
#   2  Novel-T U5 population raster (population_v1)
#   3  GTS targeted-area grid, by cell type
#   4  Derived grid, U5 scaled to district u5_pop (scripts/gts_targeted_areas.R)
#   Team areas / health areas / districts (district popups compare totals)
#
# Inputs: data/gts_data/ (Novel-T files, boundary zips, derived/ from
# gts_targeted_areas.R), data/som_u5_population_2026_100m.tif (WorldPop) and
# the OSM Geofabrik cache in health_area_adjuster (optional; skipped if absent).
#
# Usage (from vaccine_buddy/):  Rscript scripts/gts_layers_map.R
# Output: data/gts_data/gts_layers_map.html (+ _files folder without pandoc)

suppressPackageStartupMessages({
  library(sf)
  library(terra)
  library(dplyr)
  library(leaflet)
  library(htmlwidgets)
})
sf_use_s2(FALSE)

# ---- Paths ------------------------------------------------------------------
root <- c(".", "..")[file.exists(file.path(c(".", ".."), "data/gts_data"))][1]
if (is.na(root)) stop("Run from vaccine_buddy/ or vaccine_buddy/scripts/.")
DATA_DIR  <- file.path(root, "data/gts_data")
WP_FILE   <- file.path(root, "data/som_u5_population_2026_100m.tif")
OSM_FILE  <- file.path(root, "../health_area_adjuster/modular_health_area_app/data/osm_inputs/cache/geofabrik_somalia-latest.gpkg")
DERIVED   <- file.path(DATA_DIR, "derived/banadir_targeted_grid_derived.gpkg")
U5_ZIP    <- file.path(DATA_DIR, "Banadir_boundaries_U5_2026-11-17.zip")
OUT_HTML  <- file.path(DATA_DIR, "gts_layers_map.html")

read_zip <- function(f, layer = NULL) {
  p <- paste0("/vsizip/", if (file.exists(f)) f else file.path(DATA_DIR, f), if (!is.null(layer)) paste0("/", layer))
  st_make_valid(st_zm(st_transform(st_read(p, quiet = TRUE), 4326)))
}
esc <- htmltools::htmlEscape
fmt <- function(x, d = 0) format(round(x, d), big.mark = ",", nsmall = d, scientific = FALSE)

# ---- Read -------------------------------------------------------------------
message("Reading layers")
districts <- read_zip(U5_ZIP, "banadir_districts.shp")          # has u5_pop (BRA)
health    <- read_zip("banadir_health_areas_2026-11-20_cleaned.zip")
teams     <- read_zip("banadir_team_areas_2026-11-20_cleaned.zip")
grid      <- read_zip("SOM_2026_BANADIR_Polio_round2_grid_v1.zip")
settle    <- st_make_valid(st_zm(st_read(file.path(DATA_DIR, "2026-11 Banadir - settlements.gpkg"), quiet = TRUE)))
nt_pop    <- rast(file.path(DATA_DIR, "2026-11 Banadir - population_v1_under5.tif"))
derived   <- if (file.exists(DERIVED)) st_read(DERIVED, layer = "grid", quiet = TRUE) else NULL
DERIVED_NM <- sub("[.]gpkg$", "_nomerge.gpkg", DERIVED)
nomerge   <- if (file.exists(DERIVED_NM)) st_read(DERIVED_NM, layer = "grid", quiet = TRUE) else NULL
DERIVED_GR <- sub("[.]gpkg$", "_gtsrules.gpkg", DERIVED)
gtsrules  <- if (file.exists(DERIVED_GR)) st_read(DERIVED_GR, layer = "grid", quiet = TRUE) else NULL
scaled_tif <- file.path(DATA_DIR, "derived/population_v1_under5_u5pop_scaled.tif")
nt_scaled <- if (file.exists(scaled_tif)) rast(scaled_tif) else NULL
if (is.null(derived)) message("  derived grid not found; run scripts/gts_targeted_areas.R to add layer 4")

wp_pop <- NULL
if (file.exists(WP_FILE)) {
  wp_pop <- crop(rast(WP_FILE), nt_pop, snap = "near")
  if (!compareGeom(wp_pop, nt_pop, stopOnError = FALSE)) wp_pop <- resample(wp_pop, nt_pop, "near")
} else message("  WorldPop raster not found; skipping layers B and C")

# ---- OSM buildings: per-pixel count and per-settlement count ----------------
osm_cnt <- NULL
settle$osm_bldg <- NA_integer_
if (file.exists(OSM_FILE)) {
  message("Reading OSM buildings (a few minutes)")
  wkt <- st_as_text(st_as_sfc(st_bbox(nt_pop)))
  b <- st_read(OSM_FILE, layer = "multipolygons", wkt_filter = wkt, quiet = TRUE)
  b <- b[!is.na(b$building), ]
  bp <- suppressWarnings(st_point_on_surface(st_geometry(b)))
  osm_cnt <- rasterize(vect(bp), nt_pop, fun = "count")
  si <- sapply(st_intersects(bp, settle), function(i) if (length(i)) i[1] else NA)
  settle$osm_bldg <- tabulate(si[!is.na(si)], nrow(settle))
  n_osm <- length(bp); n_osm_out <- sum(is.na(si))
  rm(b, bp)
} else message("  OSM cache not found; skipping layer A")

# ---- District comparison table ----------------------------------------------
message("Summarising by district")
xsum <- function(r, p) terra::extract(r, vect(p), fun = sum, exact = TRUE, na.rm = TRUE)[[2]]
districts$nt_raster <- xsum(nt_pop, districts)
districts$wp_raw    <- if (!is.null(wp_pop)) xsum(wp_pop, districts) else NA
gc <- suppressWarnings(st_point_on_surface(grid))
grid$dist_id <- health$dist_id[sapply(st_intersects(gc, health), function(i) if (length(i)) i[1] else NA)]
districts <- districts |>
  left_join(st_drop_geometry(grid) |> group_by(dist_id) |> summarise(gts_grid = sum(est_pop, na.rm = TRUE)), by = "dist_id")
districts$popup <- sprintf(paste0(
  "<b>%s</b> (%s)<table style='font-size:12px'>",
  "<tr><td>u5_pop (BRA, shared with Novel-T)</td><td align=right><b>%s</b></td></tr>",
  "<tr><td>Novel-T raster, sum in district</td><td align=right>%s</td><td>(%s%%)</td></tr>",
  "<tr><td>GTS grid cells, sum</td><td align=right>%s</td><td>(%s%%)</td></tr>",
  "<tr><td>WorldPop 2026 U5, raw</td><td align=right>%s</td><td>(%s%%)</td></tr>",
  "<tr><td>Derived grid (scaled)</td><td align=right>%s</td><td>(100%%)</td></tr></table>"),
  esc(districts$district), districts$dist_id, fmt(districts$u5_pop),
  fmt(districts$nt_raster), round(100 * districts$nt_raster / districts$u5_pop),
  fmt(districts$gts_grid), round(100 * districts$gts_grid / districts$u5_pop),
  fmt(districts$wp_raw), round(100 * districts$wp_raw / districts$u5_pop),
  fmt(districts$u5_pop))

# ---- Display prep -----------------------------------------------------------
settle <- rmapshaper::ms_simplify(settle, keep = 0.08, keep_shapes = TRUE)   # display only
settle$osm_class <- factor(ifelse(is.na(settle$osm_bldg), "OSM not checked",
                           ifelse(settle$osm_bldg == 0, "No OSM buildings (only in Novel-T)", "OSM buildings present")),
                           levels = c("OSM buildings present", "No OSM buildings (only in Novel-T)", "OSM not checked"))
settle$popup <- sprintf("<b>Novel-T settlement %s</b><br>Novel-T buildings: <b>%s</b><br>OSM buildings inside: <b>%s</b><br>Area: %s ha<br>Level: %s<br><i>Outline = buildings buffered ~35-40 m and merged</i>",
                        settle$orig_fid, fmt(settle$bldg_count), ifelse(is.na(settle$osm_bldg), "n/a", fmt(settle$osm_bldg)),
                        fmt(settle$area_m2 / 1e4, 1), settle$level)
grid$popup <- sprintf("<b>GTS grid cell %s</b><br>Type: <b>%s</b><br>U5 (Novel-T raster sum): %s<br>Cell: %s x %s m; merged cells: %s<br>%s",
                      grid$id, grid$aggregatio, ifelse(is.na(grid$est_pop), "NA", fmt(grid$est_pop, 1)),
                      grid$cell_width, grid$cell_heigh, grid$parent_cel, esc(grid$locality))
teams$label  <- sprintf("%s | %s | %s", teams$district, teams$ha_name, teams$ta_name)
health$label <- sprintf("%s | %s", health$district, health$ha_name)

# Shared population colour scale (U5 per ~90 m pixel) so rasters compare directly
pop_bins <- c(0, 1, 5, 10, 20, 40, 80, 150, Inf)
pop_pal  <- colorBin("YlOrRd", bins = pop_bins, na.color = "transparent")
blank <- function(r, thr = 0.05) { r[r <= thr] <- NA; r }
ratio <- NULL
if (!is.null(wp_pop)) {
  ratio <- nt_pop / wp_pop
  ratio[(nt_pop < 0.5 & wp_pop < 0.5) | is.na(nt_pop)] <- NA
  ratio[wp_pop <= 0.05 & nt_pop >= 0.5] <- 100                    # Novel-T has people, WorldPop ~none
  ratio[nt_pop < 0.05 & wp_pop >= 0.5] <- 0.001                   # WorldPop has people, Novel-T none
}
ratio_bins <- c(0, 0.01, 0.25, 0.5, 0.8, 1.25, 2, 4, 50, Inf)
ratio_pal  <- colorBin(c("#053061", "#2166ac", "#4393c3", "#92c5de", "#f7f7f7", "#f4a582", "#d6604d", "#b2182b", "#67001f"),
                       bins = ratio_bins, na.color = "transparent")
ratio_labels <- c("Novel-T 0 (WorldPop has U5)", "< 0.25", "0.25-0.5", "0.5-0.8", "0.8-1.25 (similar)", "1.25-2", "2-4", "> 4",
                  "WorldPop 0 (Novel-T has U5)")
osm_pal <- colorBin("Purples", bins = c(1, 2, 5, 10, 20, 40, Inf), na.color = "transparent")
grid_types <- c("base", "dense", "rural_merged", "settlement_island")
grid_pal <- colorFactor(c("#1f78b4", "#e31a1c", "#33a02c", "#ff7f00"), levels = grid_types)
settle_pal <- colorFactor(c("#7570b3", "#d95f02", "#999999"), levels = levels(settle$osm_class))
dens_pal <- colorBin("YlOrRd", bins = c(0, 1, 5, 10, 20, 40, 80, 150, Inf), na.color = "transparent")

prep_derived <- function(x, title) {
  if (is.null(x)) return(NULL)
  x <- st_make_valid(st_zm(st_transform(x, 4326)))
  x$dens <- x$pop_u5 / (as.numeric(st_area(st_transform(x, 32638))) / 1e4) * 0.69   # per ~90 m pixel
  x$popup <- sprintf("<b>%s cell %s</b><br>Type: %s<br>U5 raw (Novel-T raster): %s<br>U5 scaled to district u5_pop: <b>%s</b> (x%s)<br>%s | %s | %s",
                     title, x$id, x$aggregatio, fmt(x$est_pop, 1), fmt(x$pop_u5, 1), round(x$scale, 3),
                     esc(x$district), esc(x$ha_name), esc(x$ta_name))
  x
}
derived  <- prep_derived(derived, "Proposed-rules")
nomerge  <- prep_derived(nomerge, "Unmerged")
gtsrules <- prep_derived(gtsrules, "GTS-rules")

# ---- Groups -----------------------------------------------------------------
G <- list(osm = "A. OSM buildings per pixel", wp = "B. WorldPop 2026 U5 (raw)", ratio = "C. Novel-T / WorldPop ratio",
          set = "1. Novel-T settlements", nt = "2. Novel-T U5 raster", gts = "3. GTS targeted-area grid",
          sc = "4. U5 raster rescaled to u5_pop", gr = "5a. Derived grid, GTS rules", der = "5b. Derived grid, proposed rules",
          nm = "5c. Derived grid, no merge",
          ta = "Team areas", ha = "Health areas", dist = "Districts", lab = "District names")
have <- c(osm = !is.null(osm_cnt), wp = !is.null(wp_pop), ratio = !is.null(ratio), der = !is.null(derived),
          nm = !is.null(nomerge), gr = !is.null(gtsrules), sc = !is.null(nt_scaled))
G <- G[!names(G) %in% names(have)[!have]]

# ---- Map --------------------------------------------------------------------
message("Building map")
m <- leaflet(options = leafletOptions(preferCanvas = TRUE)) |>
  addProviderTiles(providers$Esri.WorldGrayCanvas, group = "Light") |>
  addProviderTiles(providers$Esri.WorldImagery, group = "Satellite") |>
  addProviderTiles(providers$Esri.WorldStreetMap, group = "Streets")

if (have["osm"]) m <- m |>
  addRasterImage(osm_cnt, colors = osm_pal, opacity = 0.8, group = G$osm, method = "ngb") |>
  addLegend("bottomright", pal = osm_pal, values = c(1, 100), title = "OSM buildings / pixel", group = G$osm)
if (have["wp"]) m <- addRasterImage(m, blank(wp_pop), colors = pop_pal, opacity = 0.75, group = G$wp, method = "ngb")
if (have["ratio"]) m <- m |>
  addRasterImage(ratio, colors = ratio_pal, opacity = 0.8, group = G$ratio, method = "ngb") |>
  addLegend("bottomright", colors = ratio_pal(c(0.001, 0.1, 0.3, 0.6, 1, 1.5, 3, 10, 100)), labels = ratio_labels,
            title = "Novel-T / WorldPop", group = G$ratio, opacity = 0.9)
m <- m |>
  addPolygons(data = settle, group = G$set, fillColor = ~settle_pal(osm_class), fillOpacity = 0.35,
              color = ~settle_pal(osm_class), weight = 1, opacity = 0.9, popup = ~popup) |>
  addLegend("bottomleft", pal = settle_pal, values = levels(settle$osm_class)[table(settle$osm_class) > 0],
            title = "Novel-T settlements", group = G$set, opacity = 0.9) |>
  addRasterImage(blank(nt_pop), colors = pop_pal, opacity = 0.75, group = G$nt, method = "ngb") |>
  addLegend("bottomright", pal = pop_pal, values = c(0.1, 200), title = "U5 per ~90 m pixel<br>(layers B, 2, 4)",
            group = unname(unlist(G[intersect(c("nt", "wp", "sc", "gr", "der", "nm"), names(G))])), opacity = 0.9,
            labFormat = labelFormat(between = "-")) |>
  addPolygons(data = grid, group = G$gts, fillColor = ~grid_pal(aggregatio), fillOpacity = 0.3,
              color = ~grid_pal(aggregatio), weight = 0.5, opacity = 0.8, popup = ~popup) |>
  addLegend("bottomright", pal = grid_pal, values = grid_types, title = "GTS grid cell type", group = G$gts, opacity = 0.9)
if (have["der"]) m <- addPolygons(m, data = derived, group = G$der, fillColor = ~dens_pal(dens), fillOpacity = 0.6,
                                  color = "#444444", weight = 0.3, opacity = 0.6, popup = ~popup)
if (have["nm"]) m <- addPolygons(m, data = nomerge, group = G$nm, fillColor = ~dens_pal(dens), fillOpacity = 0.6,
                                 color = "#444444", weight = 0.3, opacity = 0.6, popup = ~popup)
if (have["gr"]) m <- addPolygons(m, data = gtsrules, group = G$gr, fillColor = ~dens_pal(dens), fillOpacity = 0.6,
                                 color = "#444444", weight = 0.3, opacity = 0.6, popup = ~popup)
if (have["sc"]) m <- addRasterImage(m, blank(nt_scaled), colors = pop_pal, opacity = 0.75, group = G$sc, method = "ngb")
m <- m |>
  addPolylines(data = st_cast(teams, "MULTILINESTRING"), group = G$ta, color = "#555555", weight = 1,
               opacity = 0.9, dashArray = "3 3", label = ~label) |>
  addPolylines(data = st_cast(health, "MULTILINESTRING"), group = G$ha, color = "#08519c", weight = 2.5,
               opacity = 0.9, label = ~label) |>
  addPolygons(data = districts, group = G$dist, fill = TRUE, fillOpacity = 0, color = "#000000", weight = 4,
              opacity = 0.9, popup = ~popup, label = ~sprintf("%s: click for population comparison", district)) |>
  addLabelOnlyMarkers(data = suppressWarnings(st_point_on_surface(districts)), group = G$lab, label = ~district,
                      labelOptions = labelOptions(noHide = TRUE, direction = "center", textOnly = TRUE,
                                                  style = list("font-weight" = "bold", "font-size" = "12px",
                                                               "text-shadow" = "0 0 3px #fff, 0 0 3px #fff"))) |>
  addLayersControl(baseGroups = c("Light", "Satellite", "Streets"), overlayGroups = unname(unlist(G)),
                   options = layersControlOptions(collapsed = FALSE)) |>
  hideGroup(unname(unlist(G[!names(G) %in% c("nt", "dist", "lab")]))) |>
  addScaleBar("bottomleft")

# ---- Explanation panel ------------------------------------------------------
tot <- function(x) fmt(sum(x, na.rm = TRUE))
panel <- paste0(
  "<details open style='max-width:340px;font:12px/1.4 sans-serif'><summary style='cursor:pointer;font-weight:bold;font-size:13px'>",
  "How the Banadir targeted areas were built</summary>",
  "<ol style='padding-left:18px;margin:6px 0'>",
  "<li><b>Settlements (1)</b>: Novel-T buildings, buffered ~35-40 m and merged into ", fmt(nrow(settle)), " settlements (",
  tot(settle$bldg_count), " buildings). Individual footprints are not in the file.",
  if (have["osm"]) paste0(" OSM has ", fmt(n_osm), " buildings here; ", fmt(sum(settle$osm_bldg == 0, na.rm = TRUE)),
                         " settlements have no OSM buildings (orange)."), "</li>",
  "<li><b>U5 raster (2)</b>: population spread over the settlements on the WorldPop 100 m grid. Total ",
  fmt(global(nt_pop, "sum", na.rm = TRUE)[[1]]), " = BRA total, but district sums differ from u5_pop by up to &plusmn;27%",
  " (click a district). Not a scaled WorldPop: compare layers B and C.</li>",
  "<li><b>GTS grid (3)</b>: 100 m cells whose centre is in a settlement; cells &gt; 300 U5 split to 50 m (red); ",
  "neighbouring cells &lt; 30 U5 merged up to 10 (green); settlements without a cell centre kept whole (orange). ",
  "Cell U5 = raster sum (", tot(grid$est_pop), " in cells).</li>",
  if (have["sc"]) paste0("<li><b>Rescaled raster (4)</b>: layer 2 multiplied per district so each district sums to ",
                         "u5_pop (BRA, ", tot(districts$u5_pop), ").</li>"),
  if (have["der"]) paste0("<li><b>Derived grids (5)</b>: rebuilt from layer 4 on the 20 Nov cleaned areas; every district sums to u5_pop.",
                          if (have["gr"]) paste0(" <b>5a</b> GTS rules (split &gt; 300 U5, merge &lt; 30 U5 up to 10 cells): ",
                                                 fmt(nrow(gtsrules)), " cells."),
                          " <b>5b</b> proposed (split &gt; 150, merge &lt; 10 U5 up to 6 cells / 30 U5): ", fmt(nrow(derived)), " cells.",
                          if (have["nm"]) paste0(" <b>5c</b> no merge: ", fmt(nrow(nomerge)), " cells."), "</li>"),
  "</ol><div>Comparison: <b>A</b> OSM buildings, <b>B</b> WorldPop 2026 U5, <b>C</b> Novel-T / WorldPop ratio.</div>",
  "<div style='color:#666;margin-top:4px'>Toggle layers top right; opacity sliders below.</div></details>")
m <- addControl(m, htmltools::HTML(panel), position = "topleft")

# ---- Opacity sliders --------------------------------------------------------
kind <- c(osm = "raster", wp = "raster", ratio = "raster", set = "fill", nt = "raster", gts = "fill", sc = "raster",
          gr = "fill", der = "fill", nm = "fill", ta = "line", ha = "line", dist = "line")
start <- c(osm = 0.8, wp = 0.75, ratio = 0.8, set = 0.35, nt = 0.75, gts = 0.3, sc = 0.75, gr = 0.6, der = 0.6, nm = 0.6,
           ta = 0.9, ha = 0.9, dist = 0.9)
slider_cfg <- lapply(intersect(names(kind), names(G)), function(k) list(group = G[[k]], kind = kind[[k]], value = start[[k]]))
m <- onRender(m, "
function(el, x, cfg) {
  var map = this;
  var div = L.DomUtil.create('div', 'leaflet-bar');
  div.style.background = 'white'; div.style.padding = '6px 8px'; div.style.font = '12px sans-serif';
  div.style.maxHeight = '45vh'; div.style.overflowY = 'auto';
  div.innerHTML = '<b>Layer opacity</b>';
  function styleOne(l, kind, v) {
    if (kind === 'raster' && l.setOpacity) l.setOpacity(v);
    else if (kind === 'fill' && l.setStyle) l.setStyle({fillOpacity: v, opacity: Math.min(1, v * 2.5)});
    else if (kind === 'line' && l.setStyle) l.setStyle({opacity: v});
    else if (l.eachLayer) l.eachLayer(function(s) { styleOne(s, kind, v); });
  }
  cfg.forEach(function(c) {
    var row = L.DomUtil.create('div', '', div); row.style.marginTop = '4px';
    var lab = L.DomUtil.create('div', '', row); lab.textContent = c.group;
    var s = L.DomUtil.create('input', '', row);
    s.type = 'range'; s.min = 0; s.max = 1; s.step = 0.05; s.value = c.value; s.style.width = '170px';
    s.addEventListener('input', function() {
      var lg = map.layerManager.getLayerGroup(c.group);
      if (lg) lg.eachLayer(function(l) { styleOne(l, c.kind, parseFloat(s.value)); });
    });
  });
  L.DomEvent.disableClickPropagation(div); L.DomEvent.disableScrollPropagation(div);
  var ctrl = L.control({position: 'topleft'}); ctrl.onAdd = function() { return div; }; ctrl.addTo(map);
}", data = slider_cfg)

bb <- st_bbox(districts)
m <- fitBounds(m, bb[["xmin"]], bb[["ymin"]], bb[["xmax"]], bb[["ymax"]])

has_pandoc <- nzchar(Sys.which("pandoc")) || nzchar(Sys.getenv("RSTUDIO_PANDOC"))
saveWidget(m, normalizePath(OUT_HTML, mustWork = FALSE), selfcontained = has_pandoc, title = "Banadir GTS layers")
if (!has_pandoc) message("pandoc not found: map saved with a '_files' folder next to it; keep them together.")
message("Map: ", normalizePath(OUT_HTML))
