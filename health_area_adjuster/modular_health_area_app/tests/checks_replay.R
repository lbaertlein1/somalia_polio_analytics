# Replays what a user does, through the app's own code, and measures the map
# the app would save today.
canvas_of <- function(h) read_shape(h$canvas)
cell_deg <- function(g) { b <- sf::st_bbox(g[which.min(as.numeric(sf::st_area(g))), ]); as.numeric(b$xmax - b$xmin) }

# Paint -> refine -> save, from the district's painted cells
check_paint_replay <- function(h) { ctx <- make_app_js(); canvas <- canvas_of(h); g <- ha_grid(canvas, h$paint_grid_spec); cells <- js_vec(h$current_assignments)
  if (length(cells) != nrow(g)) return(result('Paint and save - grid can be rebuilt', h$district_name, FALSE, sprintf('%d cells stored, grid has %d', length(cells), nrow(g)), 3L))
  map_results('Paint and save', h$district_name, measure(replay_paint(ctx, g, cells, canvas), canvas, read_sites(h$sites))) }

# Refine again on an already refined map (where the overlaps came from): it
# must not make overlaps or gaps worse, with no edits made by the user.
check_refine_again <- function(h, label = h$district_name) { ctx <- make_app_js(); canvas <- canvas_of(h); g <- ha_grid(canvas, h$paint_grid_spec)
  b <- measure(read_shape(h$outline), canvas); a <- measure(replay_continue(ctx, h$outline, cell_deg(g), canvas), canvas)
  rbind(result('Refine again - adds no overlap', label, a$overlap <= b$overlap + TOL_M2, sprintf('%.0f -> %.0f m2', b$overlap, a$overlap), 2L),
        result('Refine again - adds no gap', label, a$gap <= b$gap + a$edge_tol, sprintf('%.0f -> %.0f m2', b$gap, a$gap), 2L),
        result('Refine again - splits no area', label, a$split_areas <= b$split_areas, sprintf('%d -> %d', b$split_areas, a$split_areas), 2L)) }

# The drafts users saved with the app, before any clean-up script
check_draft <- function(h) map_results('Draft saved in November', sprintf('%s v%d', h$district_name, h$version_id), measure(read_shape(h$outline), canvas_of(h), read_sites(h$sites)))
