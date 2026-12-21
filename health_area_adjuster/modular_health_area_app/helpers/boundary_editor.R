# =============================================================================
# The one boundary editor behind Campaign Scope, Health Areas and Team Areas:
# Save, Submit, Undo, Reset, Refine Boundaries, clean-up, and drafts that save
# themselves. Each tab passes in only what differs (sites, streets, what a
# Submit writes), so the same painting gives the same borders in all three.
#
# Three separate steps, in every tab:
#   Save    stores the borders for this session (and in the draft)
#   Submit  writes them to the version in the database
#   Publish makes a submitted version the current one (asked after Submit)
#
# Drafts: a couple of seconds after each change the work is written to the
# table map_autosaves, per person and version. Opening that version again with
# a draft newer than the last Submit offers to continue from it.
#
# rv must have grid_sf, current_assignments, initial_assignments and the two
# outline fields named in `fields`.
# =============================================================================

#' New outline after painting on a map that was already refined. Each painted
#' patch, with the smoothed edge it has in `traced` (drawn from the cells), goes
#' over to its new area; every other border stays exactly as it is in `prev`.
#' before / now: area of each grid cell for `prev`, and after painting.
keep_unpainted <- function(prev, traced, before, now, grid_sf) {
  if (is.null(prev) || !nrow(prev) || length(before) != length(now)) return(traced)
  changed <- which(is.na(before) != is.na(now) | (before != now) %in% TRUE)
  if (!length(changed)) return(prev)
  old_s2 <- suppressMessages(sf::sf_use_s2(FALSE)); on.exit(suppressMessages(sf::sf_use_s2(old_s2)))
  suppressWarnings(suppressMessages({
    ctr <- colMeans(matrix(sf::st_bbox(sf::st_transform(grid_sf, 4326)), 2, byrow = TRUE))
    crs <- (if (ctr[2] < 0) 32700L else 32600L) + as.integer(floor((ctr[1] + 180) / 6) + 1)
    utm <- function(g) { g <- sf::st_geometry(sf::st_transform(g, crs)); sf::st_crs(g) <- NA_crs_; g }
    nms <- unique(c(as.character(prev$dfa_name), as.character(traced$dfa_name)))
    of <- function(x) { g <- utm(x); lapply(stats::setNames(nms, nms), function(nm) .be_polys(g[as.character(x$dfa_name) == nm])) }
    P <- of(prev); Tr <- of(traced)
    for (to in unique(stats::na.omit(now[changed]))) {
      k <- changed[now[changed] %in% to]; cells <- utm(grid_sf[k, ])
      # Reaches a little past the painted cells, as smoothing moves borders off the cell edges
      zone <- sf::st_union(sf::st_buffer(cells, 0.75 * sqrt(as.numeric(sf::st_area(cells))), joinStyle = 'MITRE', mitreLimit = 2))
      new <- .be_polys(sf::st_intersection(.be_union(Tr[[to]]), zone)); if (!length(new)) next
      for (from in setdiff(unique(stats::na.omit(before[k])), to)) { if (!length(P[[from]])) next
        got  <- .be_polys(sf::st_intersection(.be_union(P[[from]]), .be_union(new)))
        rest <- .be_polys(sf::st_difference(.be_union(P[[from]]), .be_union(new)))
        # Slivers left inside the painted zone, cut off from the rest, go along
        cut <- if (length(rest)) lengths(sf::st_covered_by(rest, sf::st_buffer(zone, 1))) > 0 & as.numeric(sf::st_area(rest)) < max(as.numeric(sf::st_area(rest))) else logical()
        P[[to]] <- c(P[[to]], got, rest[cut]); P[[from]] <- rest[!cut] } }
    P <- P[lengths(P) > 0]
    sf::st_transform(sf::st_sf(dfa_name = names(P), geometry = sf::st_set_crs(do.call(c, unname(lapply(P, .be_union))), crs)), 4326)
  }))
}

# Identifies a paint grid, so a draft only goes back on the grid it was made on
.paint_grid_sig <- function(grid_sf) if (!is.null(grid_sf)) sprintf('%d:%.4f:%.4f', nrow(grid_sf), sum(grid_sf$centroid_lon), sum(grid_sf$centroid_lat))

#' controls, map_mod: the tab's two sub-modules. send: send_paint_message().
#' active(): this tab is open and ready. scene_ready(): the browser has the map.
#' canvas(), sites(), streets(): see clean_edited_boundary(). streets = NULL if
#' the tab never follows streets. area_names(): names cells may have.
#' after_auto(outline): once a generated map is tidied, before it is shown.
#' on_change(): something was painted or refined.
#' on_final(act, outline, before): 'save' or 'submit'; for a submit, return
#' FALSE if the database write failed.
#' untouched(cells): an outline to use as it is for a map nobody changed, or NULL.
#' resend(): send the whole map to the browser again.
#' draft_key(): list(kind, version_id, username), NULL = no drafts.
#' draft_extra(), draft_apply(extra): other things of this tab to keep in a draft.
boundary_editor <- function(session, controls, map_mod, rv, in_vertex_mode, send, active, scene_ready,
                            fields, canvas, kind = 'ha', sites = function() NULL, streets = function() NULL, river = function() NULL,
                            area_names, recompute, final_name = 'Boundaries', on_reset = function() NULL,
                            before_submit = NULL, untouched = function(cells) NULL, after_auto = function(outline) NULL,
                            on_change = function() NULL, on_final, resend, settled = function() TRUE,
                            draft_key = function() NULL, draft_extra = function() NULL, draft_apply = function(x) NULL) {
  ed <- new.env()          # what the editor is in the middle of; nothing here redraws anything
  ed$act <- NULL           # what the next reply from the browser is for: refresh, save, submit, refine_save
  ed$tidy <- NULL          # a clean-up inside Refine is on its way: list(streets, reason)
  ed$auto <- FALSE         # tidying a generated map
  ed$leave <- FALSE        # leave Refine once the refinements are stored
  ed$silent <- FALSE       # the browser is tracing for a Save, without the user being in Refine
  ed$base <- NULL          # Refine: the map before the drag in progress
  ed$edited <- FALSE       # Refine: something was moved and not stored yet
  ed$epoch <- 0            # the browser's paint counter, and its value when the outline was made
  ed$outline_epoch <- NA_real_
  ed$outline_cells <- NULL # the cells that belong to the outline
  ed$offer <- NULL         # a draft waiting for Continue or Discard
  ed$answered <- ''        # version whose draft was dealt with
  ed$drafts_ok <- TRUE
  ed$smoothness <- NULL    # what the borders in Refine were drawn with

  outline <- function() rv[[fields[['refined']]]]
  is_current <- function() !is.null(outline()) && isTRUE(ed$epoch == ed$outline_epoch)
  smooth <- function() { ed$smoothness <- isolate(controls$vertex_smoothness()) %||% 2
    list(smoothness = ed$smoothness, stiffness = isolate(controls$vertex_stiffness()) %||% 17) }
  show_outline <- function() send('paint_show_saved', list(geojson = as_geojson_text(outline()), refined = TRUE, epoch = ed$outline_epoch))
  clean <- function(x, on_streets, prev = NULL) clean_edited_boundary(x, canvas(), sites(), streets = if (on_streets) streets(), kind = kind, prev = prev, river = river())

  # Stores a finished outline, and makes the painted cells follow it.
  set_outline <- function(x, epoch, tell = TRUE) {
    rv[[fields[['saved']]]] <- x; rv[[fields[['refined']]]] <- x
    ed$epoch <- ed$outline_epoch <- as.numeric(epoch)
    cells <- cells_from_outline(rv$grid_sf, x, rv$current_assignments)
    if (!is.null(cells)) rv$current_assignments <- cells
    ed$outline_cells <- unname(rv$current_assignments); ed$edited <- FALSE
    if (tell) send('paint_sync_assignments', list(assignments = setNames(as.list(unname(rv$current_assignments)), as.character(rv$grid_sf$cell_id))))
  }

  # An outline traced from the cells, finished: only what was painted since the
  # last outline is redrawn, cleaned and moved onto streets.
  finish_traced <- function(traced) {
    prev <- if (!is.null(ed$outline_cells)) outline()
    if (is.null(prev)) return(clean(traced, TRUE))
    x <- tryCatch(keep_unpainted(prev, traced, ed$outline_cells, unname(rv$current_assignments), rv$grid_sf),
                  error = function(e) { cat('[editor] could not keep the unpainted borders:', conditionMessage(e), '\n'); NULL })
    if (is.null(x)) clean(traced, TRUE) else clean(x, TRUE, prev = prev)
  }

  leave_refine <- function() { ed$base <- NULL; send('paint_exit_vertex_mode'); in_vertex_mode(FALSE); controls$set_vertex_mode_ui(FALSE) }
  ask_outline <- function(trace = TRUE) { if (trace) send('paint_save_vertex_edits'); send('paint_request_vertex_geojson') }
  tidy_in_refine <- function(on_streets, reason) { ed$tidy <- list(streets = on_streets, reason = reason); send('show_loading'); ask_outline(FALSE) }
  ask_cells <- function(act) { ed$act <- act; send('paint_request_assignments') }

  # ── Painting ───────────────────────────────────────────────────────────────
  observeEvent(controls$paint_undo_click(), { req(active(), !isTRUE(in_vertex_mode())); send('paint_undo'); ask_cells('refresh') }, ignoreInit = TRUE)
  observeEvent(controls$save_click(), { req(active(), !isTRUE(in_vertex_mode())); ask_cells('save') }, ignoreInit = TRUE)
  submit <- function() { req(!is.null(rv$grid_sf)); ask_cells('submit') }
  observeEvent(controls$submit_click(), { req(active(), !is.null(rv$grid_sf)); if (is.null(before_submit)) submit() else before_submit() }, ignoreInit = TRUE)
  observeEvent(controls$reset_click(), {
    req(active(), !isTRUE(in_vertex_mode()), !is.null(rv$initial_assignments))
    rv$current_assignments <- rv$initial_assignments
    rv[[fields[['saved']]]] <- NULL; rv[[fields[['refined']]]] <- NULL
    ed$act <- NULL; ed$outline_cells <- NULL; ed$outline_epoch <- NA_real_
    send('paint_reset'); on_reset(); recompute(rv$initial_assignments)
  }, ignoreInit = TRUE)

  # Cells from the browser. A name that no longer exists means the reply is
  # for an earlier map.
  take_cells <- function(cells, epoch) {
    if (is.null(rv$grid_sf) || length(cells) != nrow(rv$grid_sf) || length(setdiff(stats::na.omit(unique(cells)), area_names()))) return(FALSE)
    names(cells) <- names(rv$current_assignments); rv$current_assignments <- cells; ed$epoch <- as.numeric(epoch %||% NA); TRUE
  }

  observeEvent(map_mod$assignments(), {
    p <- map_mod$assignments(); req(!is.null(p$assignments), !is.null(rv$grid_sf), !is.null(rv$initial_assignments))
    act <- ed$act; ed$act <- NULL
    ids <- as.character(rv$grid_sf$cell_id)
    val <- p$assignments[match(ids, names(p$assignments))]
    cells <- vapply(val, function(v) if (is.null(v) || !nzchar(v)) NA_character_ else as.character(v), '', USE.NAMES = FALSE)
    miss <- is.na(cells); cells[miss] <- unname(rv$initial_assignments)[as.integer(ids[miss])]
    if (!take_cells(cells, p$epoch)) return()
    recompute(rv$current_assignments)
    if (!isTRUE(act %in% c('save', 'submit'))) return()
    if (!isTRUE(in_vertex_mode())) {
      exact <- if (is.null(outline())) untouched(rv$current_assignments)
      if (!is.null(exact)) return(finalize(act, exact, ed$epoch))
      # Nothing painted since the borders were made: they stay as they are
      if (is_current()) return(finalize(act, clean(outline(), FALSE), ed$epoch))
      ed$silent <- TRUE; send('paint_enter_vertex_mode', smooth())
    }
    ed$act <- act; ask_outline()
  }, ignoreInit = TRUE)

  finalize <- function(act, x, epoch) {
    before <- rv[[fields[['saved']]]]
    set_outline(x, epoch); show_outline()
    if (ed$silent) { ed$silent <- FALSE; send('paint_exit_vertex_mode') }
    recompute(rv$current_assignments)
    if (act == 'save') { draft_store(); on_final(act, outline(), before); showNotification(paste(final_name, 'saved.'), type = 'message', duration = 2); return(invisible()) }
    key <- draft_key()   # submitting a published version opens a new one
    if (isFALSE(on_final(act, outline(), before))) draft_store() else draft_clear(key)
    invisible()
  }

  # ── Refine Boundaries ──────────────────────────────────────────────────────
  save_refinements <- function() { ed$act <- 'refine_save'; ask_outline() }
  observeEvent(controls$refine_boundaries_click(), {
    req(active(), !is.null(rv$grid_sf))
    if (isTRUE(in_vertex_mode())) {
      # Back to Painting stores the refinements, then leaves once they are in.
      # Clicked again while still waiting: leave now rather than stay stuck.
      if (ed$leave) { ed$leave <- FALSE; leave_refine() } else { ed$leave <- TRUE; save_refinements() }
      return()
    }
    if (!isTRUE(scene_ready())) { showNotification('Boundaries are still loading -- try Refine Boundaries again in a moment.', type = 'warning', duration = 4); return() }
    ed$base <- NULL; ed$edited <- FALSE
    send('paint_enter_vertex_mode', smooth()); in_vertex_mode(TRUE); controls$set_vertex_mode_ui(TRUE)
    tidy_in_refine(TRUE, 'enter')
  }, ignoreInit = TRUE)

  # Smoothness redraws every border from the cells, so clean-up and streets run
  # again. The slider appears with Refine and reports its value then: no change.
  settled_smooth <- debounce(controls$vertex_smoothness, 400)
  observeEvent(settled_smooth(), { 
    req(isTRUE(in_vertex_mode()), !is.null(settled_smooth()), !isTRUE(settled_smooth() == ed$smoothness))
    ed$smoothness <- settled_smooth(); send('paint_set_vertex_smoothness', list(value = ed$smoothness)); tidy_in_refine(TRUE, 'start')
  }, ignoreInit = TRUE)
  observeEvent(controls$vertex_stiffness(), { req(isTRUE(in_vertex_mode())); send('paint_set_vertex_stiffness', list(value = controls$vertex_stiffness())) }, ignoreInit = TRUE)
  observeEvent(controls$save_refinements_click(), { req(isTRUE(in_vertex_mode())); save_refinements() }, ignoreInit = TRUE)
  observeEvent(controls$refine_undo_click(), { req(isTRUE(in_vertex_mode())); send('paint_vertex_undo') }, ignoreInit = TRUE)
  observeEvent(controls$refine_reset_click(), { req(isTRUE(in_vertex_mode())); send('paint_reset_vertex_edits') }, ignoreInit = TRUE)
  observeEvent(controls$cleanup_boundaries_click(), { req(isTRUE(in_vertex_mode())); tidy_in_refine(FALSE, 'cleanup') }, ignoreInit = TRUE)

  read_outline <- function(text) {
    x <- tryCatch(geojsonsf::geojson_sf(text), error = function(e) { cat('[editor] unreadable outline:', conditionMessage(e), '\n'); NULL })
    if (is.null(x) || !nrow(x)) return(NULL)
    sf::st_crs(x) <- 4326; x
  }

  # After each drag: clean the map and put the stretch that moved on a street.
  # After an undo or reset the map is only noted, not changed.
  observeEvent(map_mod$refine_edit(), {
    e <- map_mod$refine_edit(); req(isTRUE(in_vertex_mode()), !is.null(e$geojson))
    x <- read_outline(e$geojson); req(!is.null(x))
    if (!isTRUE(e$undo)) {
      x <- clean(x, !is.null(ed$base), prev = ed$base)
      send('paint_load_vertex_model', list(geojson = as_geojson_text(x), reason = 'edit', editSeq = e$editSeq))
    }
    ed$base <- x; ed$edited <- TRUE; on_change(); draft_store(x)
  }, ignoreInit = TRUE)

  # ── The outline, back from the browser ─────────────────────────────────────
  observeEvent(map_mod$vertex_geojson(), {
    p <- map_mod$vertex_geojson()
    act <- ed$act; ed$act <- NULL
    tidy <- ed$tidy; ed$tidy <- NULL; if (!is.null(tidy)) on.exit(send('hide_loading'), add = TRUE)
    auto <- ed$auto; ed$auto <- FALSE
    if (auto) on.exit({ removeNotification(session$ns('auto_tidy')); send('paint_exit_vertex_mode') }, add = TRUE)
    # Also when something below fails, rather than leaving the button stuck
    if (ed$leave) { ed$leave <- FALSE; on.exit(leave_refine(), add = TRUE) }
    x <- if (!is.null(p$geojson)) read_outline(p$geojson)
    if (is.null(x)) {
      if (ed$silent) { ed$silent <- FALSE; send('paint_exit_vertex_mode') }
      showNotification(paste('The boundaries could not be read, so nothing was saved.', p$error %||% ''), type = 'error', duration = 8)
      return()
    }
    traced <- !isTRUE(p$tidied)
    if (!is.null(tidy)) {
      if (tidy$reason == 'enter' && !traced) { ed$base <- x; return() }   # already tidy
      x <- if (tidy$reason == 'enter') finish_traced(x) else clean(x, tidy$streets)
      ed$base <- x; ed$edited <- TRUE; draft_store(x)
      send('paint_load_vertex_model', list(geojson = as_geojson_text(x), reason = if (tidy$reason == 'enter') 'start' else tidy$reason))
      if (tidy$reason == 'cleanup') showNotification('Boundaries cleaned up. Undo puts them back.', type = 'message', duration = 4)
      return()
    }
    if (auto) {
      set_outline(clean(x, TRUE), p$epoch); after_auto(outline()); ed$outline_cells <- unname(rv$current_assignments)
      show_outline(); recompute(rv$current_assignments); offer_draft()
      return()
    }
    # Borders placed in Refine stay where the user put them
    x <- if (traced) finish_traced(x) else clean(x, FALSE)
    if (identical(act, 'refine_save')) {
      set_outline(x, p$epoch); ed$base <- outline(); show_outline(); recompute(rv$current_assignments); draft_store()
      showNotification('Boundary refinements saved.', type = 'message', duration = 2)
    } else if (isTRUE(act %in% c('save', 'submit'))) finalize(act, x, p$epoch)
  }, ignoreInit = TRUE)

  # Right after areas are generated
  auto_tidy <- function() {
    if (isTRUE(in_vertex_mode())) return(invisible())
    ed$auto <- TRUE
    showNotification('Tidying borders...', id = session$ns('auto_tidy'), type = 'message', duration = NULL, closeButton = FALSE)
    send('paint_enter_vertex_mode', smooth()); ask_outline()
  }

  # ── Drafts ─────────────────────────────────────────────────────────────────
  draft_try <- function(expr) if (ed$drafts_ok) tryCatch(expr, error = function(e) {
    cat('[draft]', conditionMessage(e), '\n')
    if (grepl('map_autosaves', conditionMessage(e))) ed$drafts_ok <- FALSE   # table not there: go on without
    NULL })
  key_text <- function(k) paste(unlist(k), collapse = '|')

  # refining: the outline on the map in Refine, not stored yet
  draft_store <- function(refining = NULL) {
    k <- isolate(draft_key()); if (is.null(k) || !is.null(ed$offer) || is.null(rv$grid_sf)) return(invisible())
    cells <- unname(rv$current_assignments); own <- ed$outline_cells
    if (!is.null(refining)) { new <- cells_from_outline(rv$grid_sf, refining, cells); own <- cells <- unname(new %||% cells) }
    draft_try({
      at <- db_put_autosave(pool, k, list(v = 1L, grid = .paint_grid_sig(rv$grid_sf), names = area_names(), cells = factor(cells),
                                          outline = refining %||% outline(), outline_cells = factor(own),
                                          current = !is.null(refining) || is_current(), extra = draft_extra()))
      ed$answered <- key_text(k); send('paint_autosave_note', list(at = at))
    })
    invisible()
  }
  draft_clear <- function(k) { if (!is.null(k)) draft_try(db_delete_autosave(pool, k)); ed$offer <- NULL; send('paint_autosave_note'); invisible() }

  # Called whenever a map has just appeared. Offers a draft once per version.
  offer_draft <- function() {
    k <- isolate(draft_key()); if (is.null(k) || ed$auto || !isTRUE(settled()) || is.null(rv$grid_sf)) return(invisible())
    if (identical(ed$answered, key_text(k))) return(invisible())
    if (!identical(ed$offer$key, k)) { ed$offer <- NULL; d <- draft_try(db_get_autosave(pool, k)); if (is.null(d)) { ed$answered <- key_text(k); return(invisible()) }
      ed$offer <- c(d, list(key = k)) }
    s <- ed$offer$state
    # Different sites or scope since: the areas were drawn again
    if (!identical(s$grid, .paint_grid_sig(rv$grid_sf)) || (kind == 'ha' && length(setdiff(s$names, area_names())))) {
      showNotification('Unsaved work on this map was found, but the coordination sites, area names or scope have changed since, so it cannot be put back.', type = 'warning', duration = 10)
      ed$offer <- NULL; ed$answered <- key_text(k); return(invisible())
    }
    send('paint_offer_autosave', list(at = ed$offer$at))
  }
  observeEvent(map_mod$autosave_choice(), {
    o <- ed$offer; req(!is.null(o)); ed$offer <- NULL; ed$answered <- key_text(o$key)
    if (!identical(map_mod$autosave_choice()$choice, 'continue')) { draft_clear(o$key); return() }
    s <- o$state
    draft_apply(s$extra)
    cells <- as.character(s$cells); names(cells) <- names(rv$current_assignments); rv$current_assignments <- cells
    rv[[fields[['refined']]]] <- s$outline; rv[[fields[['saved']]]] <- s$outline
    ed$outline_cells <- if (length(s$outline_cells)) as.character(s$outline_cells)
    ed$epoch <- 0; ed$outline_epoch <- if (isTRUE(s$current)) 0 else NA_real_
    on_change(); recompute(rv$current_assignments); resend()
    showNotification('Your unsaved work is back. Submit to keep it.', type = 'message', duration = 5)
  }, ignoreInit = TRUE)

  # Sent by the browser shortly after each brush stroke, undo or reset. Runs
  # before anything else in the same message (priority), so Save and Refine
  # always work from the latest painting.
  observeEvent(map_mod$painted(), {
    p <- map_mod$painted(); req(!is.null(p$runs), !is.null(rv$grid_sf))
    r <- matrix(as.integer(unlist(strsplit(unlist(strsplit(p$runs, ',', fixed = TRUE)), ':', fixed = TRUE))), 2)
    cells <- c(NA_character_, unlist(p$names))[rep(r[1, ] + 2L, r[2, ])]
    if (!take_cells(cells, p$epoch)) { cat(sprintf('[draft] painting not taken: %d cells for a grid of %d; names not on this map: %s\n', length(cells), nrow(rv$grid_sf), paste(setdiff(cells, area_names()), collapse = ', '))); return() }
    on_change(); draft_store()
  }, ignoreInit = TRUE, priority = 10)

  list(
    auto_tidy = auto_tidy, submit = submit,
    refresh = function() ask_cells('refresh'),
    # Call first when sending the whole map: the browser starts again in paint
    # mode with its paint counter at 0. Refining that wasn't saved is kept.
    # Returns whether the stored outline matches the painting.
    scene_start = function() {
      if (isTRUE(in_vertex_mode()) && ed$edited && !is.null(ed$base)) set_outline(ed$base, ed$epoch, tell = FALSE)
      cur <- is_current()
      ed$epoch <- 0; ed$outline_epoch <- if (cur) 0 else NA_real_
      ed$act <- NULL; ed$tidy <- NULL; ed$leave <- FALSE; ed$silent <- FALSE; ed$auto <- FALSE; ed$edited <- FALSE; ed$base <- NULL
      removeNotification(session$ns('auto_tidy')); send('paint_exit_vertex_mode')
      if (isTRUE(in_vertex_mode())) { in_vertex_mode(FALSE); controls$set_vertex_mode_ui(FALSE) }
      cur
    },
    scene_loaded = offer_draft,
    # A saved version was put in rv (its outline in both outline fields); the
    # painted cells are made to match its outline. NULL outline: a new map.
    opened = function() {
      ed$epoch <- 0; ed$outline_cells <- NULL; ed$outline_epoch <- NA_real_; ed$offer <- NULL
      if (!is.null(outline())) { set_outline(outline(), 0, tell = FALSE) }
    },
    # Areas were renamed in rv, c(old = new)
    renamed = function(map) {
      if (!is.null(ed$outline_cells)) { i <- match(ed$outline_cells, names(map)); ed$outline_cells <- ifelse(is.na(i), ed$outline_cells, unname(map)[i]) }
      if (identical(ed$answered, key_text(isolate(draft_key()))) && !ed$auto) draft_store()
    }
  )
}
