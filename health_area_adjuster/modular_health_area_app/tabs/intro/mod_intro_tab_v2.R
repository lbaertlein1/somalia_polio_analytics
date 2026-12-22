# =============================================================================
# mod_intro_tab_v2.R
#
# Complete redesign. The intro page is now the district-status table and its
# two drill-down pickers — the ONLY entry point into a district's work.
# There is no more silent auto-resume, no automatic branch/carry-forward/
# blank modal, and no linear region-then-district cascading selector. Region
# survives only as an informational column on the table.
#
# Two drill-downs per district row, each a modal:
#   - "Health Areas" — a single-step picker: current (pinned top, default
#     action) or a dropdown of the user's own drafts + "Start blank".
#     Landing tab after activation is always tab_orientation — a blank
#     draft has no landmarks/facilities yet, and a resumed draft's
#     already-completed stages just show as already done, same as the old
#     app's restore-a-snapshot behavior always worked.
#   - "Team Areas" — two steps: first pick a health area (from the
#     district's PUBLISHED health-area version's dfa_names — team areas are
#     unavailable entirely for a district with no published health-area
#     version yet), then the SAME current-or-draft picker one level down,
#     scoped to that health area. Landing tab is tab_team_area_mapping
#     directly — team areas don't depend on orientation/facilities being
#     revisited, only on the health-area version being available, which
#     this module activates silently in the background (the user never
#     sees a health-area picker for this path — it's always "whatever is
#     currently current district-wide", per the rule that team areas can
#     only ever be drawn against a district's published health-area map).
#
# This module doesn't call session-manager activation functions directly —
# those instances live in server.R, instantiated once per session alongside
# the health-area/team-area tabs, not owned by this module. Instead it
# exposes two request reactives (activate_health_area_request,
# activate_team_area_request) that server.R observes and acts on — actually
# calling activate_version_id()/activate_team_area_version_id() and
# switching tabs. Keeps this module decoupled from session-manager instances
# it has no other reason to know about.
# =============================================================================

introTabUI <- function(id) {
  ns <- NS(id)

  fluidRow(
    column(
      width = 12,
      div(
        style = 'padding: 20px 28px;',

        div(
          style = 'display:flex;align-items:center;gap:16px;margin-bottom:16px;',
          div(
            style = 'flex:1;',
            tags$h2(style = 'font-size: 20px; font-weight: 600; color: #0f172a; margin: 0 0 2px;',
                    'District Health Area Planning Tool'),
            tags$p(style = 'font-size: 13px; color: #64748b; margin: 0;',
                   'Select a campaign to see progress across its districts.')
          ),
          # Opens in a separate browser tab (target="_blank") rather than
          # navigating within the app, so it can be viewed side by side
          # with the tool -- a plain static page under www/guide/, not a
          # Shiny module, per that explicit requirement.
          tags$a(
            href = 'guide/index.html', target = '_blank',
            style = 'font-size: 13px; color: #0d9488; text-decoration: none; white-space: nowrap;',
            icon('book'), ' User Guide'
          ),
          div(
            style = 'width:260px;',
            div(class = 'mini-label', 'Campaign'),
            selectInput(ns('campaign'), NULL,
                       choices  = setNames('', 'Select campaign...'),
                       selected = '', width = '100%')
          )
        ),

        div(
          id = ns('intro_loading_overlay'),
          style = 'padding:24px;text-align:center;color:#64748b;font-size:13px;',
          icon('spinner', class = 'fa-spin'), ' Loading district data...'
        ),
        # Per-output spinners for the cards/table/map -- the overlay
        # above only covers the FIRST load (hidden as soon as
        # campaign_district_status() resolves); it says nothing about
        # how long the cards/table/map's own renderUI()/renderLeaflet()
        # calls then take to actually draw, which can be a further
        # visible delay (especially the leaflet map) with no indicator
        # at all previously. Each wrap below listens for Shiny's own
        # shiny:recalculating/shiny:recalculated events (fired on
        # document, event.name = the output's namespaced id) rather
        # than a new package dependency (shinycssloaders isn't used
        # anywhere else in this app) -- both events are part of
        # Shiny.js's public, documented API.
        tags$style(HTML(sprintf('
          .intro-loading-wrap { position: relative; min-height: 40px; }
          .intro-loading-wrap.intro-is-loading > *:not(.intro-spinner-overlay) { opacity: 0.35; transition: opacity 0.15s; }
          .intro-spinner-overlay {
            display: none; position: absolute; inset: 0; z-index: 5;
            align-items: center; justify-content: center;
            font-size: 13px; color: #64748b; background: rgba(255,255,255,0.5);
          }
          .intro-loading-wrap.intro-is-loading .intro-spinner-overlay { display: flex; }
        '))),
        tags$script(HTML(sprintf("
          (function() {
            var ids = ['%s', '%s', '%s'];
            function wrapId(id) { return '#' + $.escapeSelector(id) + '-wrap'; }
            $(document).on('shiny:recalculating', function(ev) {
              if (ids.indexOf(ev.name) > -1) $(wrapId(ev.name)).addClass('intro-is-loading');
            });
            $(document).on('shiny:recalculated', function(ev) {
              if (ids.indexOf(ev.name) > -1) $(wrapId(ev.name)).removeClass('intro-is-loading');
            });
          })();
        ", ns('campaign_map_cards'), ns('district_table_ui'), ns('campaign_map')))),
        # District list (output$district_table_ui): compact one-line rows
        # with a status colour bar, sized to sit level with the 520px map
        # (toolbar + scroll area ~= the map label + map).
        tags$style(HTML('
          .intro-dist-toolbar { display: flex; gap: 8px; margin-bottom: 6px; }
          .intro-dist-toolbar .intro-dist-search { flex: 1.4 1 0; min-width: 0; height: 32px; font-size: 13px; padding: 4px 10px; }
          .intro-dist-toolbar .intro-dist-region-filter { flex: 1 1 0; min-width: 0; height: 32px; font-size: 12px; padding: 4px 8px; }
          .intro-dist-toolbar .intro-dist-status { flex: 1.2 1 0; min-width: 0; height: 32px; font-size: 12px; padding: 4px 8px; }
          .intro-dist-scroll { height: 504px; overflow-y: auto; border: 1px solid #e2e8f0; border-radius: 6px; background: #fff; }
          /* Text columns may shrink to nothing (minmax(0, ...)) and truncate
             with an ellipsis -- fixed minimums made rows wider than the panel
             on a laptop and clipped the last button. The actions column is
             sized to the four buttons. */
          .intro-dist-row {
            display: grid;
            grid-template-columns: minmax(0, 1fr) minmax(0, 0.75fr) minmax(0, 1.1fr) minmax(0, 0.7fr) 248px;
            align-items: center; gap: 6px; padding: 4px 6px 4px 8px; font-size: 12.5px; color: #1e293b;
            border-left: 4px solid transparent; border-bottom: 1px solid #f1f5f9;
          }
          .intro-no-teams .intro-dist-row { grid-template-columns: minmax(0, 1fr) minmax(0, 0.75fr) minmax(0, 1.1fr) 248px; }
          .intro-dist-row > div { min-width: 0; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
          .intro-dist-row > div.intro-dist-actions { overflow: visible; }
          .intro-dist-row.intro-dist-head > div { white-space: normal; line-height: 1.2; }
          .intro-dist-row:hover { background: #f8fafc; }
          .intro-dist-head {
            position: sticky; top: 0; z-index: 2; background: #f1f5f9; font-size: 11px; font-weight: 600;
            color: #64748b; text-transform: uppercase; letter-spacing: 0.03em; border-bottom: 1px solid #e2e8f0;
          }
          .intro-dist-head:hover { background: #f1f5f9; }
          .intro-dist-sort { cursor: pointer; user-select: none; white-space: nowrap; }
          .intro-dist-sort:hover { color: #0f172a; }
          .intro-dist-arrow { margin-left: 3px; color: #0d9488; }
          .intro-dist-name { font-weight: 600; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
          .intro-dist-region-cell { color: #475569; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
          .intro-dist-muted { color: #94a3b8; }
          .intro-dist-actions { display: flex; gap: 3px; justify-content: flex-end; }
          .intro-dist-btn {
            padding: 1px 6px !important; font-size: 11.5px !important; line-height: 1.6 !important; white-space: nowrap;
            border: 1px solid #cbd5e1 !important; background: #fff !important; color: #334155 !important; border-radius: 4px !important;
          }
          .intro-dist-btn:hover:not(:disabled) { background: #f1f5f9 !important; }
          .intro-dist-btn:disabled { opacity: 0.4; }
          .intro-dist-btn.intro-dist-next { background: #0d9488 !important; border-color: #0d9488 !important; color: #fff !important; }
          .intro-dist-btn.intro-dist-next:hover { background: #0f766e !important; }
          .intro-dist-empty { padding: 16px; color: #64748b; font-size: 13px; }
        ')),
        # Client-side search / region / status filter and column sorting over
        # the rendered rows -- no server round trip. Search matches district
        # or region name. Clicking a column header sorts by it; clicking the
        # same header again reverses the order.
        tags$script(HTML(sprintf("window.introCampaignMapId = '%s';", ns('campaign_map')))),
        tags$script(HTML("
          function introFilterDistricts(el) {
            var panel = $(el).closest('.intro-dist-panel');
            var q  = (panel.find('.intro-dist-search').val() || '').trim().toLowerCase();
            var rg = panel.find('.intro-dist-region-filter').val() || '';
            var st = panel.find('.intro-dist-status').val() || '';
            var matchText = function(name, region) {
              return !q || name.indexOf(q) > -1 || region.toLowerCase().indexOf(q) > -1;
            };
            var shown = 0, byStatus = {}, matched = {};
            panel.find('.intro-dist-body .intro-dist-row').each(function() {
              var d = this.dataset;
              var ok = matchText(d.name, d.region) && (!rg || d.region === rg) && (!st || d.status === st);
              this.style.display = ok ? '' : 'none';
              if (ok) { shown++; byStatus[d.status] = (byStatus[d.status] || 0) + 1; matched[d.name] = true; }
            });
            panel.find('.intro-dist-empty').toggle(shown === 0);
            panel.find('.intro-dist-count').text(shown + ' district' + (shown === 1 ? '' : 's'));
            // Status cards above the list follow the same filters. Districts
            // outside the campaign aren't in the list; they're counted from
            // the cards' own data-unassoc list (and are 0 under a status filter).
            var cards = $('.intro-card-wrap');
            var unassoc = [];
            try { unassoc = JSON.parse(cards.attr('data-unassoc') || '[]'); } catch (e) {}
            var unassocShown = st ? [] : unassoc.filter(function(u) {
              return matchText(u.name, u.region || '') && (!rg || u.region === rg);
            });
            byStatus.not_associated = unassocShown.length;
            unassocShown.forEach(function(u) { matched[u.name] = true; });
            cards.find('.intro-card-val').each(function() {
              this.textContent = byStatus[this.dataset.key] || 0;
            });
            // Debounced so typing in the search box doesn't restart the
            // zoom animation on every keystroke.
            window.introMapFilter = { matched: matched, filtered: !!(q || rg || st) };
            clearTimeout(window.introMapTimer);
            window.introMapTimer = setTimeout(function() { introUpdateMap(matched, !!(q || rg || st)); }, 200);
          }
          function introGetCampaignMap() {
            var w = window.HTMLWidgets && HTMLWidgets.find('#' + $.escapeSelector(window.introCampaignMapId || ''));
            return w && w.getMap && w.getMap();
          }
          // The map is drawn while the intro content is still hidden, so
          // Leaflet measures it at the wrong size: the starting view is off
          // and fitBounds/flyToBounds compute the wrong zoom. Watch the map
          // element and, whenever its size changes (including when it's
          // first shown), re-measure and re-fit to the current filter.
          $(document).on('shiny:value', function(ev) {
            if (ev.name !== window.introCampaignMapId) return;
            window.introMapFilter = null;   // a fresh map draw shows every district
            setTimeout(function() {
              var el = document.getElementById(window.introCampaignMapId);
              if (!el || el.introResizeObserver || !window.ResizeObserver) return;
              el.introResizeObserver = new ResizeObserver(function() {
                var f = window.introMapFilter || { matched: {}, filtered: false };
                introUpdateMap(f.matched, f.filtered, true);
              });
              el.introResizeObserver.observe(el);
            }, 0);
          });
          // Campaign map follows the list filters: only the matching
          // districts are drawn (the rest are hidden outright -- no outline,
          // fill, hover label or click) and the map zooms to fit them; no
          // filter = every district, full extent. Polygons are found by
          // their leaflet layerId (the district name, see output$campaign_map).
          // instant = jump rather than animate (used when re-fitting after a resize).
          function introUpdateMap(matched, filtered, instant) {
            var map = introGetCampaignMap();
            var el = document.getElementById(window.introCampaignMapId);
            if (!map || !el || el.offsetWidth === 0) return;
            map.invalidateSize({ pan: false });
            // Bounds are kept as plain [[south, west], [north, east]] arrays,
            // not L.latLngBounds(): the page loads a second, newer Leaflet
            // (the paint maps) as the global L, while this map is R
            // leaflet's bundled 1.3.1 -- a bounds object from the other
            // copy fails its instanceof check, so fitBounds threw 'Bounds
            // are not valid' and the extent never changed.
            var grow = function(acc, b) {
              var s = b.getSouth(), w = b.getWest(), n = b.getNorth(), e = b.getEast();
              if (!acc) return [[s, w], [n, e]];
              return [[Math.min(acc[0][0], s), Math.min(acc[0][1], w)],
                      [Math.max(acc[1][0], n), Math.max(acc[1][1], e)]];
            };
            var hit = null, all = null;
            map.eachLayer(function(l) {
              var id = l.options && l.options.layerId;
              if (id == null || !l.getBounds) return;
              var ok = !filtered || matched[String(id).toLowerCase()] === true;
              l.setStyle({ fillOpacity: ok ? 0.55 : 0, opacity: ok ? 1 : 0 });
              var path = l.getElement && l.getElement();
              if (path) path.style.pointerEvents = ok ? '' : 'none';
              if (!ok && l.closeTooltip) l.closeTooltip();
              var b = l.getBounds();
              if (!b || !b.isValid()) return;
              all = grow(all, b);
              if (ok) hit = grow(hit, b);
            });
            var target = filtered ? hit : all;
            if (!target) return;
            // maxZoom 12: high enough for the smallest region (Banadir) to
            // fill the map, while a single small district doesn't zoom to
            // street level.
            var opts = { padding: [20, 20], maxZoom: 12 };
            if (instant) map.fitBounds(target, opts);
            else map.flyToBounds(target, $.extend({ duration: 0.6 }, opts));
          }
          function introSortDistricts(head) {
            var panel = $(head).closest('.intro-dist-panel');
            var key = head.dataset.sort, num = head.dataset.type === 'num';
            var dir = head.dataset.dir === 'asc' ? 'desc' : 'asc';
            panel.find('.intro-dist-sort').each(function() { this.dataset.dir = ''; $(this).find('.intro-dist-arrow').text(''); });
            head.dataset.dir = dir;
            $(head).find('.intro-dist-arrow').text(dir === 'asc' ? '\u25B2' : '\u25BC');
            var body = panel.find('.intro-dist-body');
            var rows = body.children('.intro-dist-row').get();
            rows.sort(function(a, b) {
              var x = a.dataset[key], y = b.dataset[key], c;
              if (num) c = parseFloat(x) - parseFloat(y);
              else c = x.localeCompare(y);
              // Ties fall back to district name, always A-Z.
              if (c === 0) return a.dataset.name.localeCompare(b.dataset.name);
              return dir === 'asc' ? c : -c;
            });
            body.append(rows);
          }
        ")),
        shinyjs::hidden(
          div(
            id = ns('intro_loaded_content'),
            div(id = paste0(ns('campaign_map_cards'), '-wrap'), class = 'intro-loading-wrap',
              div(class = 'intro-spinner-overlay', icon('spinner', class = 'fa-spin'), HTML('&nbsp;Loading...')),
              uiOutput(ns('campaign_map_cards'))
            ),
            fluidRow(
              column(width = 6,
                div(id = paste0(ns('district_table_ui'), '-wrap'), class = 'intro-loading-wrap',
                  div(class = 'intro-spinner-overlay', icon('spinner', class = 'fa-spin'), HTML('&nbsp;Loading...')),
                  uiOutput(ns('district_table_ui'))
                )
              ),
              column(width = 6,
                div(class = 'mini-label', style = 'margin-bottom: 4px;', 'Campaign map'),
                div(id = paste0(ns('campaign_map'), '-wrap'), class = 'intro-loading-wrap',
                  div(class = 'intro-spinner-overlay', icon('spinner', class = 'fa-spin'), HTML('&nbsp;Loading...')),
                  leaflet::leafletOutput(ns('campaign_map'), height = '520px')
                )
              )
            )
          )
        ),

        tags$hr(style = 'border-color: #e2e8f0; margin: 28px 0 20px;'),

        div(
          style = 'max-width: 1100px;',

        .intro_section('Objective',
                       tags$p(
                         style = 'font-size: 13px; color: #475569; line-height: 1.7; margin: 0;',
                         'This tool supports district teams in preparing for community outreach activities by ',
                         'designating coordination sites, drawing health area boundaries, and defining team ',
                         'territories within each health area for a given campaign.'
                       )
        ),

        .intro_section('Key concepts',
                       tagList(
                         .concept_block(
                           'Campaign',
                           paste0(
                             'The outreach round this planning work is for. A campaign only shows the ',
                             'districts an admin has assigned to it — each may have a published, ',
                             'campaign-specific set of health areas and team areas that other users can ',
                             'view and build on.'
                           )
                         ),
                         .concept_block(
                           'Health area',
                           paste0(
                             'A geographic sub-unit of a district, each overseen by one coordination site. ',
                             'Once coordination sites are selected, boundaries are drawn automatically by ',
                             'expanding outward from each site across the district, weighted by population ',
                             'and how easily areas can be reached. Boundaries can then be adjusted manually.'
                           )
                         ),
                         .concept_block(
                           'Team area',
                           paste0(
                             'A sub-division of a health area assigned to a single outreach team. Drawn the ',
                             'same way as health areas, but nested within a health area\u2019s boundary, and can ',
                             'only ever be drawn against that district\u2019s PUBLISHED health area map.'
                           )
                         ),
                         .concept_block(
                           'Coordination site',
                           paste0(
                             'A health facility designated as the base of operations for one outreach ',
                             'team. Coordination sites anchor the health area boundaries \u2014 each site is ',
                             'the centre of its surrounding area.'
                           )
                         )
                       )
        ),

        .intro_section('How it works',
                       div(
                         style = 'display: flex; flex-direction: column; gap: 10px;',
                         .intro_step('1', 'Pick a campaign, find your district',
                                     'The table above shows every district assigned to the selected campaign, and how far along each one is.'),
                         .intro_step('2', 'Open Health Areas or Team Areas',
                                     paste0('Each district row has two entry points. Health Areas covers landmarks, ',
                                            'facilities, and health-area boundaries. Team Areas covers outreach-team ',
                                            'territory within one health area at a time, and only opens once a ',
                                            'district has a published health-area map.')),
                         .intro_step('3', 'Choose the published version, or one of your own drafts',
                                     paste0('The published version is always the default choice. Your own past drafts ',
                                            '(if any) and "Start blank" are one click away in the dropdown below it.')),
                         .intro_step('4', 'Submit, and publish when ready',
                                     paste0('Submitting a health-area or team-area map offers the option to publish it ',
                                            'right there — no separate step later.'))
                       )
        )
        )
      )
    )
  )
}


# ── Helpers (unchanged from v1) ────────────────────────────────────────────────

.intro_section <- function(title, body) {
  div(
    style = 'margin-bottom: 28px;',
    tags$h4(
      style = paste0(
        'font-size: 13px; font-weight: 700; color: #475569; margin: 0 0 12px;',
        'text-transform: uppercase; letter-spacing: .06em;'
      ),
      title
    ),
    body,
    tags$hr(style = 'border-color: #e2e8f0; margin-top: 20px; margin-bottom: 0;')
  )
}

.concept_block <- function(term, defn) {
  div(
    style = paste0(
      'padding: 10px 14px; margin-bottom: 8px;',
      'border-left: 3px solid #0d9488; background: #f8fafc; border-radius: 0 6px 6px 0;'
    ),
    div(style = 'font-size: 13px; font-weight: 600; color: #0f172a; margin-bottom: 3px;', term),
    div(style = 'font-size: 13px; color: #475569; line-height: 1.6;', defn)
  )
}

.intro_step <- function(num, title, desc) {
  div(
    style = 'display: flex; align-items: flex-start; gap: 14px;',
    div(
      style = paste0(
        'width: 26px; height: 26px; border-radius: 50%; background: #e2e8f0; color: #94a3b8;',
        'display: flex; align-items: center; justify-content: center;',
        'font-size: 11px; font-weight: 700; flex-shrink: 0; margin-top: 1px;'
      ),
      num
    ),
    div(
      div(style = 'font-size: 13px; font-weight: 600; color: #0f172a; margin-bottom: 2px;', title),
      div(style = 'font-size: 12px; color: #64748b; line-height: 1.5;', desc)
    )
  )
}

# Single source of truth for the campaign map's 4-category district
# shading -- used both by the legend (UI) and by the server-side
# classification/coloring logic below, so the two can never drift out
# of sync with each other.
.CAMPAIGN_MAP_COLORS <- c(
  not_associated       = '#e2e8f0',  # neutral gray -- outside this campaign entirely
  ha_not_mapped        = '#fca5a5',  # light red -- assigned, nothing published yet
  ha_mapped_ta_pending = '#fcd34d',  # amber -- health areas published, team areas incomplete
  all_mapped           = '#86efac'   # light green -- every health area has published team areas
)
.CAMPAIGN_MAP_LABELS <- c(
  not_associated       = 'Not associated with this campaign',
  ha_not_mapped        = 'Associated \u2014 health areas not yet mapped',
  ha_mapped_ta_pending = 'Health areas mapped \u2014 team areas pending',
  all_mapped           = 'All team areas mapped'
)

# Status key (names of .CAMPAIGN_MAP_COLORS) for a district assigned to
# the campaign -- shared by the campaign map and the district list so the
# two always agree.
# With team areas off for the campaign, published health areas = complete.
.district_status_key <- function(has_current_ha, n_ha, n_ta, team_on = TRUE) {
  if (!isTRUE(has_current_ha)) return('ha_not_mapped')
  if (!isTRUE(team_on)) return('all_mapped')
  n_ha <- suppressWarnings(as.integer(n_ha))
  n_ta <- suppressWarnings(as.integer(n_ta))
  if (is.na(n_ha) || n_ha <= 0) return('ha_mapped_ta_pending')
  if (!is.na(n_ta) && n_ta >= n_ha) 'all_mapped' else 'ha_mapped_ta_pending'
}

# Labels of the statuses a campaign uses (no "team areas pending" when off).
.campaign_map_labels <- function(team_on = TRUE) {
  if (isTRUE(team_on)) return(.CAMPAIGN_MAP_LABELS)
  l <- .CAMPAIGN_MAP_LABELS[c('not_associated', 'ha_not_mapped', 'all_mapped')]
  l[['all_mapped']] <- 'Health areas mapped'
  l
}

# .campaign_map_legend() removed -- replaced by output$campaign_map_cards
# (live district counts per category), which now sits above the map
# instead of a static color-key legend beside it.


# =============================================================================
# Server
# =============================================================================

# username_r — reactive, logged-in user (needed for "your own drafts")
introTabServer <- function(id, districts_shp, username_r, active_tab) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Shown the moment a drill-down request actually starts firing --
    # replaces whichever picker modal was open. Deliberately no footer/
    # cancel button (the work is short and there's nothing sensible to
    # cancel mid-flight). Dismissed once the client reports the tab
    # switch has actually happened (server.R's own input$main_tabs
    # observer), or explicitly on any error path below that aborts
    # before a request ever fires (e.g. a failed db_create_*_version
    # call) -- otherwise those specific error paths would leave this
    # stuck open forever, since no tab switch ever happens to dismiss it.
    #
    # Needs session$onFlushed(..., once = TRUE) at every call site below,
    # not just calling showModal() then doing the work inline -- Shiny
    # batches an observer's outgoing messages into ONE flush sent to the
    # client only once the whole observer finishes, so showing this modal
    # and then immediately running the heavy work in the SAME observer
    # would mean the client never actually sees it until that work is
    # already done. onFlushed defers the real work to the NEXT flush,
    # after THIS one (showing the modal) has actually reached the browser.
    .show_loading_modal <- function(msg = 'Loading...') {
      showModal(modalDialog(
        title = NULL, size = 's', easyClose = FALSE, footer = NULL,
        tags$div(
          style = 'text-align:center;padding:6px 0;',
          tags$style(HTML(
            '@keyframes intro_loading_spin { to { transform: rotate(360deg); } }'
          )),
          tags$div(style = paste0(
            'display:inline-block;width:26px;height:26px;margin-bottom:10px;',
            'border:3px solid #e2e8f0;border-top-color:#0d9488;border-radius:50%;',
            'animation:intro_loading_spin 0.8s linear infinite;'
          )),
          tags$p(style = 'font-size:13px;color:#334155;font-weight:600;margin:0;', msg)
        )
      ))
    }

    # ── Campaign choices ──────────────────────────────────────────────────────
    # Read again each time this tab is shown, so a campaign an admin has just
    # created or renamed appears without reloading the page.
    observe({
      req(identical(active_tab(), 'tab_intro'))
      campaigns <- tryCatch(db_get_campaigns(pool, active_only = TRUE), error = function(e) NULL)
      if (is.null(campaigns) || nrow(campaigns) == 0) {
        updateSelectInput(session, 'campaign',
                          choices = setNames('', 'No active campaigns'), selected = '')
        return()
      }
      choices <- setNames(as.character(campaigns$campaign_id), campaigns$campaign_name)
      # Keeps the campaign already chosen; otherwise the top of the list,
      # the latest start date (the practice campaign, with none, is last).
      cur <- isolate(input$campaign) %||% ''
      updateSelectInput(session, 'campaign',
                        choices = c(setNames('', 'Select campaign...'), choices),
                        selected = if (nzchar(cur) && cur %in% choices) cur else unname(choices[1]))
    })

    campaign_id <- reactive({
      v <- input$campaign %||% ''
      if (!nzchar(v)) return(NULL)
      as.integer(v)
    })

    # Re-read on every return to this tab, like table_data().
    team_on <- reactive({ active_tab(); db_campaign_has_team_areas(pool, campaign_id()) })

    region_lookup <- reactive({
      districts_shp_for_campaign(campaign_id()) |> sf::st_drop_geometry() |>
        dplyr::distinct(district_name, region_name) |>
        dplyr::mutate(district_name = as.character(district_name), region_name = as.character(region_name))
    })

    # ── Table data: one row per district assigned to the selected campaign ────
    # Depends on active_tab() so navigating back to this tab always
    # re-queries current progress -- e.g. after submitting and marking a
    # health area current elsewhere, coming back here should show it
    # without needing to touch the campaign selector to force a refresh.
    table_data <- reactive({
      req(identical(active_tab(), 'tab_intro'))
      cid <- campaign_id()
      req(!is.null(cid))
      assigned <- tryCatch(db_get_campaign_districts(pool, cid), error = function(e) NULL)
      if (is.null(assigned) || nrow(assigned) == 0) return(NULL)

      progress <- tryCatch(db_get_campaign_progress(pool, cid), error = function(e) NULL)
      waiting  <- db_get_unpublished_health_areas(pool, cid)
      lookup   <- region_lookup()

      rows <- lapply(assigned$district_name, function(dname) {
        region <- lookup$region_name[match(dname, lookup$district_name)] %||% ''
        prog_row <- if (!is.null(progress)) progress[progress$district_name == dname, , drop = FALSE] else NULL
        has_current_ha <- !is.null(prog_row) && nrow(prog_row) > 0

        n_health_areas    <- NA_integer_
        ha_published_by   <- NA_character_
        ha_published_at   <- as.POSIXct(NA)
        n_teams_mapped    <- 0L
        w <- if (!is.null(waiting)) waiting[waiting$district_name == dname, , drop = FALSE] else NULL
        submitted_by      <- if (!is.null(w) && nrow(w)) w$submitted_by[1] else NA_character_
        submitted_at      <- if (!is.null(w) && nrow(w)) w$last_updated_at[1] else as.POSIXct(NA)

        if (has_current_ha) {
          dfa_names_parsed <- tryCatch(.from_json_vec_db(prog_row$dfa_names[1]), error = function(e) NULL)
          real_ha_names    <- setdiff(dfa_names_parsed, c('Inaccessible', 'Unpopulated'))
          n_health_areas   <- length(real_ha_names)
          ha_published_by  <- prog_row$submitted_by[1] %||% prog_row$owner_username[1]
          ha_published_at  <- prog_row$shared_at[1]
          n_teams_mapped   <- as.integer(prog_row$team_areas_mapped_count[1] %||% 0L)
        }

        data.frame(
          district_name    = dname,
          region_name       = region,
          has_current_ha     = has_current_ha,
          submitted_by       = submitted_by,
          submitted_at       = submitted_at,
          n_health_areas       = n_health_areas,
          ha_published_by        = ha_published_by,
          ha_published_at          = ha_published_at,
          n_teams_mapped              = n_teams_mapped,
          stringsAsFactors = FALSE
        )
      })
      do.call(rbind, rows)
    })

    # ── Campaign overview map: every district in Somalia, shaded by status
    # relative to the selected campaign, with health-area/team-area
    # boundaries drawn on top wherever they've been published. Reuses
    # table_data() (already computed above) for classification rather
    # than re-deriving the same has_current_ha/n_health_areas/
    # n_teams_mapped logic a second time -- one source of truth for
    # "what stage is this district at".
    campaign_district_status <- reactive({
      cid <- campaign_id()
      # District outlines from the selected campaign's boundary set
      all_districts <- districts_shp_for_campaign(cid) |>
        dplyr::group_by(district_name) |>
        dplyr::summarise(geometry = sf::st_union(geometry), .groups = 'drop') |>
        sf::st_as_sf() |> safe_make_valid() |> sf::st_transform(4326)
      cat("[campaign_map_debug] n districts after union:", nrow(all_districts), "\n")
      cat("[campaign_map_debug] geometry type distribution:",
         paste(capture.output(print(table(sf::st_geometry_type(all_districts)))), collapse = ' | '), "\n")

      if (is.null(cid)) {
        all_districts$status_key <- 'not_associated'
        all_districts$status_label <- .CAMPAIGN_MAP_LABELS[['not_associated']]
        all_districts$fill_color <- .CAMPAIGN_MAP_COLORS[['not_associated']]
        return(all_districts)
      }

      assigned <- tryCatch(db_get_campaign_districts(pool, cid), error = function(e) NULL)
      td <- table_data()  # NULL if nothing assigned yet -- handled below

      status_for <- function(dname) {
        if (is.null(assigned) || !(dname %in% assigned$district_name)) return('not_associated')
        row <- if (!is.null(td)) td[td$district_name == dname, , drop = FALSE] else NULL
        if (is.null(row) || nrow(row) == 0) return('ha_not_mapped')
        .district_status_key(row$has_current_ha[1], row$n_health_areas[1], row$n_teams_mapped[1], team_on())
      }

      all_districts$status_key   <- vapply(as.character(all_districts$district_name), status_for, character(1))
      all_districts$status_label <- unname(.campaign_map_labels(team_on())[all_districts$status_key])
      all_districts$fill_color   <- unname(.CAMPAIGN_MAP_COLORS[all_districts$status_key])
      cat("[campaign_map_debug] status_key table:", paste(capture.output(print(table(all_districts$status_key))), collapse = ' | '), "\n")
      cat("[campaign_map_debug] distinct fill_color values:", paste(unique(all_districts$fill_color), collapse = ', '), "\n")
      all_districts
    })

    # Loading overlay -- shown until campaign_district_status() (the
    # potentially-slow districts_shp union/classification) resolves for
    # the first time, then hidden for the rest of the session. This
    # reactive always returns a non-NULL sf object once it completes
    # (even with no campaign selected, per the not_associated branch
    # above), so a single successful evaluation is exactly "the table
    # and map are ready to show".
    observeEvent(campaign_district_status(), {
      shinyjs::hide('intro_loading_overlay')
      shinyjs::show('intro_loaded_content')
    }, once = TRUE)

    # ── Summary cards -- replaces the old static legend with LIVE district
    # counts per status category, same 4 categories/colors as the map
    # itself (.CAMPAIGN_MAP_COLORS/.CAMPAIGN_MAP_LABELS, so these can
    # never drift out of sync with what the map is actually showing).
    output$campaign_map_cards <- renderUI({
      status_sf <- campaign_district_status()
      counts <- table(factor(status_sf$status_key, levels = names(.CAMPAIGN_MAP_COLORS)))
      # Districts outside the campaign aren't rows in the district list, so
      # their names + regions ride along here (data-unassoc) for
      # introFilterDistricts() to apply the search/region filter to when it
      # recounts the cards. The other three cards are recounted from the
      # list's visible rows.
      lookup <- tryCatch(region_lookup(), error = function(e) NULL)
      unassoc_names <- as.character(status_sf$district_name[status_sf$status_key == 'not_associated'])
      unassoc_regions <- if (is.null(lookup)) rep('', length(unassoc_names)) else
        lookup$region_name[match(unassoc_names, lookup$district_name)]
      unassoc_regions[is.na(unassoc_regions)] <- ''
      unassoc <- lapply(seq_along(unassoc_names), function(k)
        list(name = tolower(unassoc_names[k]), region = unassoc_regions[k]))
      div(
        class = 'intro-card-wrap',
        `data-unassoc` = as.character(jsonlite::toJSON(unassoc, auto_unbox = TRUE, na = 'string')),
        style = 'display:flex;gap:10px;margin-bottom:12px;flex-wrap:wrap;',
        lapply(names(.campaign_map_labels(team_on())), function(key) {
          div(
            style = sprintf(
              'flex:1;min-width:150px;background:%s;border-radius:8px;padding:10px 12px;',
              .CAMPAIGN_MAP_COLORS[[key]]
            ),
            div(class = 'intro-card-val', `data-key` = key,
                style = 'font-size:22px;font-weight:700;color:#1e293b;', unname(counts[key])),
            div(style = 'font-size:11px;color:#334155;', .campaign_map_labels(team_on())[[key]])
          )
        })
      )
    })

    # Health-area/team-area boundary geometry for every district with a
    # current, published health-area version in this campaign --
    # separate from campaign_district_status() above since it needs an
    # actual DB fetch (and, for team areas, one more fetch per health
    # area) per mapped district, not just the summary counts table_data()
    # already has. Each district wrapped in its own tryCatch so one
    # failure doesn't blank the whole map.
    # ── On-demand, single-district fetch for the boundary-review popup
    # (map click or "View" button) -- NOT a bulk, every-district fetch.
    # The old campaign_boundaries() reactive fetched every mapped
    # district's health-area AND team-area boundaries (one DB round
    # trip per health area, per district) unconditionally, just to draw
    # them on the overview map -- exactly what made that map slow. The
    # overview map itself no longer needs boundary geometry at all (see
    # output$campaign_map below); this replaces that bulk fetch with a
    # single-district version, called only when the user actually asks
    # to see one district's detail.
    .fetch_district_boundaries_for_review <- function(cid, dname) {
      ver <- tryCatch(db_get_shared_version(pool, cid, dname), error = function(e) NULL)
      if (is.null(ver)) return(list(ha_sf = NULL, ta_sf = NULL, team_targets = list(), team_field_overrides_by_ha = list(), idp_sf = NULL, dfa_worldpop_pop = list(), team_worldpop_by_ha = list(), pop_scale = NA_real_))
      ha_geom <- ver$snap$smoothed_dfa_sf %||% ver$snap$saved_dfa_sf
      ha_sf <- if (!is.null(ha_geom) && nrow(ha_geom) > 0) sf::st_transform(safe_make_valid(ha_geom), 4326) else NULL
      # Computed-at-submit WorldPop per health area (mapping_versions.
      # dfa_worldpop_pop) -- read here so .build_health_area_summary_
      # table() can use it instead of re-extracting from the raster.
      dfa_worldpop_pop <- ver$snap$dfa_worldpop_pop %||% list()

      # IDP settlements, same source and construction as printable_
      # export.R's .prepare_export_context() -- stored as a plain lon/lat
      # data frame on the health-area version's snapshot, not fetched
      # separately. Missing this was the actual cause of a real reported
      # bug: IDP counts always showing 0 on this popup's health area
      # table despite being correct on the PDF/CSV exports, since
      # .build_health_area_summary_table()'s idp_sf argument was never
      # being passed at all (silently defaulting to NULL) rather than
      # any problem with the underlying stored data.
      # Now from the site registry (version_idp_points()), falling back
      # to the version's old saved snapshot.
      idp_sf <- NULL
      idp_df <- tryCatch(version_idp_points(ver$snap, dname, cid), error = function(e) NULL)
      if (!is.null(idp_df) && nrow(idp_df) > 0 && all(c('lon', 'lat') %in% names(idp_df))) {
        idp_sf <- sf::st_as_sf(idp_df, coords = c('lon', 'lat'), crs = 4326, remove = FALSE)
      }

      ta_parts <- list()
      # Per-team field-verified populations, persisted alongside the
      # team boundaries themselves (see mod_team_area_tab.R's own
      # submit_stage_fn call) -- fetched here the same way
      # printable_export.R's .prepare_export_context() does, so the
      # tables below show the same numbers the PDF/CSV exports would.
      team_field_overrides_by_ha <- list()
      team_worldpop_by_ha <- list()
      ha_names <- setdiff(unlist(ver$snap$dfa_names %||% list()), c('Inaccessible', 'Unpopulated'))
      cat(sprintf('[intro_ta_debug] district=%s ha_names=%s\n', dname, paste(ha_names, collapse = ', ')))
      for (han in ha_names) {
        tv <- tryCatch(db_get_current_team_area_version(pool, cid, dname, han), error = function(e) NULL)
        cat(sprintf('[intro_ta_debug]   health_area=%s tv_is_null=%s\n', han, is.null(tv)))
        if (is.null(tv)) next
        ta_geom <- tv$snap$smoothed_team_sf %||% tv$snap$saved_team_sf
        cat(sprintf('[intro_ta_debug]   health_area=%s ta_geom_is_null=%s nrow=%s\n', han,
                    is.null(ta_geom), if (is.null(ta_geom)) 'NA' else nrow(ta_geom)))
        if (!is.null(ta_geom) && nrow(ta_geom) > 0) {
          # Missing this line entirely was the actual cause of a real
          # reported bug: the team table's own renderTable groups by this
          # exact column (bounds$ta_sf$health_area), so without it the
          # column simply didn't exist, unique() on a NULL silently
          # returned nothing, and the team loop produced zero rows --
          # not an error, just nothing to show. Same column
          # printable_export.R's own version of this fetch already sets.
          ta_geom$health_area <- han
          ta_parts[[han]] <- sf::st_transform(safe_make_valid(ta_geom), 4326)
        }
        # Computed-at-submit WorldPop per team (team_area_versions.
        # team_worldpop_pop) -- same reasoning as dfa_worldpop_pop above.
        team_worldpop_by_ha[[han]] <- tv$snap$team_worldpop_pop %||% list()
        team_field_overrides_by_ha[[han]] <- tv$snap$team_field_pop_overrides %||% list()
      }
      cat(sprintf('[intro_ta_debug] final ta_parts length=%d\n', length(ta_parts)))
      list(
        ha_sf = ha_sf,
        ta_sf = if (length(ta_parts) > 0) dplyr::bind_rows(ta_parts) else NULL,
        team_targets = ver$snap$team_targets %||% list(),
        idp_sf = idp_sf,
        team_field_overrides_by_ha = team_field_overrides_by_ha,
        dfa_worldpop_pop = dfa_worldpop_pop,
        team_worldpop_by_ha = team_worldpop_by_ha,
        pop_scale = scope_pop_scale(ver$snap, cid)
      )
    }

    output$campaign_map <- leaflet::renderLeaflet({
      status_sf <- campaign_district_status()

      # Districts only, color-coded by status -- no health-area/team-
      # area boundaries drawn here anymore (that bulk fetch was what
      # made this map slow; see .fetch_district_boundaries_for_review()
      # above for the single-district, on-demand replacement used by
      # the click/"View" popup instead). layerId enables the click
      # handler below to know which district was clicked.
      leaflet::leaflet(status_sf) |>
        leaflet::addProviderTiles('OpenStreetMap') |>
        leaflet::addPolygons(
          layerId = ~district_name,
          fillColor = ~fill_color, fillOpacity = 0.55, weight = 2.5, color = '#000000',
          label = ~paste0(district_name, ': ', status_label)
        )
    })

    # ── District boundary-review popup -- view-only published health-area
    # and team-area boundaries for ONE district, opened either by
    # clicking its polygon on the overview map or the "View" button on
    # its table row (both call this same function).
    .show_district_boundary_popup <- function(dname) {
      cid <- campaign_id(); req(!is.null(cid), nzchar(dname %||% ''))
      showModal(modalDialog(
        title = sprintf('%s \u2014 Published Boundaries', dname), size = 'l', easyClose = TRUE,
        footer = modalButton('Close'),
        tags$p(style = 'font-size:11px;color:#94a3b8;margin:0 0 8px;',
               'View only -- currently published ', if (team_on()) 'health-area and team-area' else 'health-area', ' boundaries for this district.'),
        leaflet::leafletOutput(session$ns('district_review_popup_map'), height = '420px'),
        tags$div(style = 'margin-top:14px;',
          tags$div(class = 'mini-label', 'Health Areas'),
          uiOutput(session$ns('district_review_scale_note')),
          tableOutput(session$ns('district_review_ha_table'))
        ),
        if (team_on()) tags$div(style = 'margin-top:10px;',
          tags$div(class = 'mini-label', 'Team Areas'),
          tableOutput(session$ns('district_review_ta_table'))
        )
      ))
      bounds <- tryCatch(
        .fetch_district_boundaries_for_review(cid, dname),
        error = function(e) list(ha_sf = NULL, ta_sf = NULL, team_targets = list(), team_field_overrides_by_ha = list())
      )
      # The Scaled WorldPop U5 column only exists when the published
      # version has an In-Scope Field U5 (scope_pop_scale()) -- say so
      # rather than leaving the column silently absent.
      output$district_review_scale_note <- renderUI({
        if (!is.na(bounds$pop_scale %||% NA_real_) || is.null(bounds$ha_sf)) return(NULL)
        tags$p(style = 'font-size:11px;color:#94a3b8;margin:2px 0 6px;',
               'No In-Scope Field U5 is saved on the published version of this district, so figures are plain ',
               'WorldPop U5 (no Scaled WorldPop U5 column).')
      })
      output$district_review_popup_map <- leaflet::renderLeaflet({
        if (is.null(bounds$ha_sf) || nrow(bounds$ha_sf) == 0) {
          return(leaflet::leaflet() |> leaflet::addProviderTiles('OpenStreetMap') |>
                   leaflet::setView(lng = 45, lat = 5, zoom = 5))
        }
        area_col <- if ('dfa_name' %in% names(bounds$ha_sf)) 'dfa_name' else names(bounds$ha_sf)[1]
        areas_u  <- unique(as.character(bounds$ha_sf[[area_col]]))
        pal <- leaflet::colorFactor(grDevices::rainbow(max(length(areas_u), 1), s = 0.6, v = 0.9), domain = areas_u)
        m <- leaflet::leaflet(bounds$ha_sf) |>
          leaflet::addProviderTiles('OpenStreetMap') |>
          leaflet::addPolygons(fillColor = ~pal(get(area_col)), fillOpacity = 0.5, weight = 1.5,
                              color = '#4b5563', label = ~get(area_col))
        if (!is.null(bounds$ta_sf) && nrow(bounds$ta_sf) > 0) {
          team_col <- if ('dfa_name' %in% names(bounds$ta_sf)) 'dfa_name' else names(bounds$ta_sf)[1]
          # Near-invisible fill rather than fill = FALSE: an unfilled
          # polygon only catches the mouse on its outline, so hovering
          # inside a team area fell through to the health area label.
          team_labels <- if ('health_area' %in% names(bounds$ta_sf))
            paste0(bounds$ta_sf$health_area, ' — ', bounds$ta_sf[[team_col]])
            else as.character(bounds$ta_sf[[team_col]])
          m <- m |> leaflet::addPolygons(
            data = bounds$ta_sf, fill = TRUE, fillColor = '#ffffff', fillOpacity = 0.01,
            weight = 0.8, color = '#111827', opacity = 0.85,
            label = team_labels,
            highlightOptions = leaflet::highlightOptions(weight = 2.5, color = '#0f172a', bringToFront = FALSE)
          )
        }
        m
      })

      # Both tables reuse the exact same builders printable_export.R's
      # PDF and download_helpers_v2.R's boundary-export CSVs already use
      # (.build_health_area_summary_table()/.build_team_summary_table()),
      # so the numbers shown here can never drift from what those
      # exports would show for the same district -- one calculation,
      # three consumers, rather than a fourth reimplementation of the
      # same WorldPop-extraction + field-target logic.
      output$district_review_ha_table <- renderTable({
        if (is.null(bounds$ha_sf) || nrow(bounds$ha_sf) == 0)
          return(data.frame(Note = 'No health areas mapped yet for this district.', check.names = FALSE))
        tbl <- tryCatch(
          .build_health_area_summary_table(bounds$ha_sf, bounds$team_targets, u5_rast, cid, NULL, bounds$idp_sf, bounds$dfa_worldpop_pop, bounds$pop_scale),
          error = function(e) NULL
        )
        if (is.null(tbl) || nrow(tbl) == 0) data.frame(Note = 'Not available.', check.names = FALSE) else tbl
      }, striped = TRUE, spacing = 'xs', width = '100%')

      output$district_review_ta_table <- renderTable({
        cat(sprintf('[intro_ta_debug] render: ta_sf_is_null=%s nrow=%s\n',
                    is.null(bounds$ta_sf), if (is.null(bounds$ta_sf)) 'NA' else nrow(bounds$ta_sf)))
        if (is.null(bounds$ta_sf) || nrow(bounds$ta_sf) == 0)
          return(data.frame(Note = 'No team areas mapped yet for this district.', check.names = FALSE))
        result <- tryCatch({
          rows <- lapply(unique(as.character(bounds$ta_sf$health_area)), function(han) {
            team_one <- bounds$ta_sf[bounds$ta_sf$health_area == han, , drop = FALSE]
            # .unwrap_num(), not plain as.numeric() -- team_targets comes
            # from .from_json_db()'s simplifyVector=FALSE parsing, so
            # target_pop can arrive wrapped in its own length-1 list
            # (e.g. list(1114), not 1114); see .unwrap_num()'s own
            # docstring in printable_export.R. Same fix just applied
            # inside .build_team_summary_table() itself for the
            # equivalent team_field_overrides case -- both were feeding
            # an unreliable value into an is.na() check downstream.
            field_target <- .unwrap_num(bounds$team_targets[[han]]$target_pop)
            tbl <- tryCatch(
              .build_team_summary_table(team_one, field_target, u5_rast, NULL, bounds$team_field_overrides_by_ha[[han]], bounds$team_worldpop_by_ha[[han]], bounds$pop_scale,
                                        ha_worldpop = bounds$dfa_worldpop_pop[[han]], campaign_id = cid),
              error = function(e) {
                cat(sprintf('[intro_ta_debug]   build_team_summary_table error for %s: %s\n', han, conditionMessage(e)))
                NULL
              }
            )
            if (is.null(tbl) || nrow(tbl) == 0) return(NULL)
            # No explicit check.names = FALSE here -- cbind.data.frame()
          # already passes that internally to its own data.frame() call,
          # and an explicit one here collides with it ("formal argument
          # 'check.names' matched by multiple actual arguments"),
          # confirmed as a real crash, not hypothetical.
          cbind(`Health Area` = han, tbl)
          })
          rows <- Filter(Negate(is.null), rows)
          cat(sprintf('[intro_ta_debug] render: rows length=%d\n', length(rows)))
          if (length(rows) == 0) data.frame(Note = 'Not available.', check.names = FALSE) else do.call(rbind, rows)
        }, error = function(e) {
          # This whole block was previously NOT wrapped in its own
          # tryCatch (only the inner .build_team_summary_table() call
          # was), so any error in the surrounding logic -- e.g. from
          # unique(), the lapply itself, or do.call(rbind, ...) -- would
          # have crashed this renderTable silently, showing as a
          # genuinely empty table with no fallback row at all, which
          # matches the exact symptom reported.
          cat(sprintf('[intro_ta_debug] render error: %s\n', conditionMessage(e)))
          data.frame(Note = paste('Error building team table:', conditionMessage(e)), check.names = FALSE)
        })
        result
      }, striped = TRUE, spacing = 'xs', width = '100%')
    }

    observeEvent(input$campaign_map_shape_click, {
      click <- input$campaign_map_shape_click
      req(!is.null(click$id))
      .show_district_boundary_popup(click$id)
    })

    output$district_table_ui <- renderUI({
      df <- table_data()
      if (is.null(df)) {
        return(div(style = 'padding:16px;color:#64748b;font-size:13px;',
                   if (is.null(campaign_id())) 'Select a campaign to see its districts.'
                   else 'No districts are assigned to this campaign yet — an admin can assign them from the Admin panel.'))
      }
      df <- df[order(df$region_name, df$district_name), ]

      # One compact row per district: status colour bar, name, region,
      # health area and team area progress, then the actions -- one flat
      # list, initially by region then district. Styling, the search/
      # region/status filters and column sorting live in the static UI
      # (.intro-dist-* classes, introFilterDistricts(), introSortDistricts()).
      status_keys <- vapply(seq_len(nrow(df)), function(i)
        .district_status_key(df$has_current_ha[i], df$n_health_areas[i], df$n_teams_mapped[i], team_on()), character(1))

      # District names go in as JSON string literals, HTML-escaped for the
      # attribute (.js_str) -- a hand-quoted '...' broke on names with an
      # apostrophe, e.g. Bu'aale.
      .js_str <- function(x) htmltools::htmlEscape(as.character(jsonlite::toJSON(as.character(x), auto_unbox = TRUE)), attribute = TRUE)
      # Disabled buttons (rather than text) when an action isn't available
      # yet, so every row's buttons line up.
      # next = this is the district's next step (teal button).
      .action_btn <- function(input_id, label, dn, enabled = TRUE, title = NULL, next_step = FALSE) {
        if (!enabled)
          return(sprintf('<button class="btn btn-default intro-dist-btn" disabled title="%s">%s</button>',
                         htmltools::htmlEscape(title %||% '', attribute = TRUE), label))
        sprintf('<button class="btn btn-default intro-dist-btn%s" onclick="Shiny.setInputValue(\'%s%s\', %s, {priority:\'event\'})">%s</button>',
                if (next_step) ' intro-dist-next' else '', ns(''), input_id, .js_str(dn), label)
      }

      row_html <- function(i) {
        has_ha <- isTRUE(df$has_current_ha[i])
        dn <- df$district_name[i]
        # "View" opens the same read-only boundary popup as clicking the
        # district's polygon on the overview map (.show_district_boundary_popup()).
        ha_txt <- if (has_ha)
          sprintf('<span title="Published by %s, %s">%d areas \u00b7 %s</span>',
                  htmltools::htmlEscape(df$ha_published_by[i] %||% '', attribute = TRUE),
                  format(df$ha_published_at[i], '%d %b %Y'), df$n_health_areas[i],
                  format(df$ha_published_at[i], '%d %b'))
          else if (!is.na(df$submitted_by[i]))
            sprintf('<span class="intro-dist-muted" title="Submitted by %s, %s">Submitted, not published</span>',
                    htmltools::htmlEscape(df$submitted_by[i], attribute = TRUE), format(df$submitted_at[i], '%d %b %Y'))
          else '<span class="intro-dist-muted">Not started</span>'
        ta_txt <- if (has_ha)
          sprintf('%d / %d', df$n_teams_mapped[i], df$n_health_areas[i])
          else '<span class="intro-dist-muted">\u2013</span>'
        # Sort keys for introSortDistricts(): -1 = not started, so those
        # sort below every district that has something published.
        n_ha <- suppressWarnings(as.integer(df$n_health_areas[i]))
        ha_key <- if (has_ha && !is.na(n_ha)) n_ha else -1
        ta_key <- if (has_ha && !is.na(n_ha) && n_ha > 0) round(df$n_teams_mapped[i] / n_ha, 4) else -1
        rn <- df$region_name[i] %||% ''
        HTML(sprintf(
          '<div class="intro-dist-row" data-name="%s" data-region="%s" data-status="%s" data-ha="%s" data-ta="%s" style="border-left-color:%s;">
             <div class="intro-dist-name" title="%s">%s</div><div class="intro-dist-region-cell" title="%s">%s</div><div>%s</div>%s
             <div class="intro-dist-actions">%s%s%s%s</div>
           </div>',
          htmltools::htmlEscape(tolower(dn), attribute = TRUE), htmltools::htmlEscape(rn, attribute = TRUE),
          status_keys[i], ha_key, ta_key, .CAMPAIGN_MAP_COLORS[[status_keys[i]]],
          htmltools::htmlEscape(dn, attribute = TRUE), htmltools::htmlEscape(dn),
          htmltools::htmlEscape(rn, attribute = TRUE), htmltools::htmlEscape(rn),
          ha_txt, if (team_on()) paste0('<div>', ta_txt, '</div>') else '',
          .action_btn('view_row_click', 'View', dn, has_ha, 'Nothing published yet'),
          .action_btn('ha_row_click', 'Health areas', dn, next_step = status_keys[i] == 'ha_not_mapped'),
          # The health-area rename list lives behind this button, so it stays
          # (as Rename) when the campaign has no team areas.
          .action_btn('team_row_click', if (team_on()) 'Team areas' else 'Rename', dn, has_ha, 'Needs health areas first',
                      next_step = status_keys[i] == 'ha_mapped_ta_pending'),
          # Sites: opens the Sites tab on this district (any district,
          # mapped or not -- the site registry isn't tied to a version).
          .action_btn('sites_row_click', 'Sites', dn)
        ))
      }

      # Clickable header cells -- data-sort names the row attribute to sort
      # on, data-type says whether it compares as text or a number.
      .sort_head <- function(label, key, type = 'text')
        div(class = 'intro-dist-sort', `data-sort` = key, `data-type` = type,
            onclick = 'introSortDistricts(this)', label, tags$span(class = 'intro-dist-arrow'))

      status_keys_all <- c('ha_not_mapped', 'ha_mapped_ta_pending', 'all_mapped')
      status_keys_all <- intersect(status_keys_all, names(.campaign_map_labels(team_on())))
      status_choices <- setNames(c('', status_keys_all), c('All statuses', unname(.campaign_map_labels(team_on())[status_keys_all])))
      region_choices <- sort(unique(df$region_name[!is.na(df$region_name)]))
      div(class = paste('intro-dist-panel', if (!team_on()) 'intro-no-teams'),
        div(class = 'intro-dist-toolbar',
          tags$input(type = 'search', class = 'form-control intro-dist-search', placeholder = 'Search district or region\u2026',
                     oninput = 'introFilterDistricts(this)'),
          tags$select(class = 'form-control form-select intro-dist-region-filter', onchange = 'introFilterDistricts(this)',
                      tags$option(value = '', 'All regions'),
                      lapply(region_choices, function(r) tags$option(value = r, r))),
          tags$select(class = 'form-control form-select intro-dist-status', onchange = 'introFilterDistricts(this)',
                      lapply(seq_along(status_choices), function(k)
                        tags$option(value = status_choices[[k]], names(status_choices)[k])))
        ),
        div(class = 'intro-dist-scroll',
          div(class = 'intro-dist-row intro-dist-head',
              .sort_head('District', 'name'), .sort_head('Region', 'region'),
              .sort_head('Health areas', 'ha', 'num'), if (team_on()) .sort_head('Team areas', 'ta', 'num'),
              div(class = 'intro-dist-count', style = 'text-align:right;text-transform:none;font-weight:400;',
                  sprintf('%d districts', nrow(df)))),
          div(class = 'intro-dist-body', lapply(seq_len(nrow(df)), row_html)),
          div(class = 'intro-dist-empty', style = 'display:none;', 'No districts match.')
        )
      )
    })

    # ── Request events consumed by server.R — this module never activates a
    # session-manager instance directly, since those instances live outside it.
    ha_request   <- reactiveVal(NULL)
    team_request <- reactiveVal(NULL)
    sites_request <- reactiveVal(NULL)
    observeEvent(input$sites_row_click, {
      sites_request(list(district_name = input$sites_row_click, campaign_id = campaign_id(), ts = Sys.time()))
    }, ignoreInit = TRUE)

    # ── Health Areas drill-down ─────────────────────────────────────────────
    picker_district <- reactiveVal(NULL)

    observeEvent(input$view_row_click, {
      .show_district_boundary_popup(input$view_row_click)
    }, ignoreInit = TRUE)

    observeEvent(input$ha_row_click, {
      dname <- input$ha_row_click
      picker_district(dname)
      .show_health_area_picker(dname)
    }, ignoreInit = TRUE)

    # Ways to start from another campaign, as c(label = 'areas:<version>' or
    # 'tracks:<version>') under two headings. Only campaigns with the same
    # district boundary.
    .campaign_starts <- function(cid, district_name) {
      ch <- function(kind, s) as.list(setNames(vapply(s, function(x) paste0(kind, ':', x$version_id), ''), vapply(s, `[[`, '', 'label')))
      out <- list('Saved boundaries' = ch('areas', db_boundary_starts(pool, cid, district_name)),
                  'Where teams went' = ch('tracks', db_track_starts(pool, cid, district_name)))
      out[lengths(out) > 0]
    }

    .show_health_area_picker <- function(district_name) {
      cid <- campaign_id(); uname <- username_r() %||% ''
      current <- tryCatch(db_get_shared_version(pool, cid, district_name), error = function(e) NULL)
      own_drafts <- tryCatch(db_get_owner_versions(pool, uname, district_name), error = function(e) NULL)
      if (!is.null(own_drafts) && nrow(own_drafts) > 0) {
        own_drafts <- own_drafts[own_drafts$campaign_id == cid & is.na(own_drafts$archived_at), , drop = FALSE]
        if (!is.null(current)) own_drafts <- own_drafts[own_drafts$version_id != current$version_id, , drop = FALSE]
      }

      starts <- .campaign_starts(cid, district_name)
      dropdown_choices <- character(0)
      if (!is.null(own_drafts) && nrow(own_drafts) > 0) {
        draft_choices <- setNames(
          as.character(own_drafts$version_id),
          paste0('Your draft v', own_drafts$version_number,
                ' (', format(own_drafts$last_updated_at, '%d %b %Y'), ')')
        )
        dropdown_choices <- draft_choices
      }

      showModal(modalDialog(
        title = paste0('Health Areas \u2014 ', district_name),
        size = 'm', easyClose = TRUE, footer = modalButton('Cancel'),
        if (!is.null(current)) {
          div(
            style = 'border:1px solid #99f6e4;border-radius:8px;padding:12px 14px;margin-bottom:14px;background:#f0fdfa;',
            div(style = 'font-size:12px;font-weight:600;color:#0f172a;margin-bottom:4px;', 'Published version'),
            div(style = 'font-size:11px;color:#64748b;margin-bottom:8px;',
               sprintf('Published by %s on %s', current$submitted_by %||% current$owner_username,
                       tryCatch(format(current$shared_at, '%d %b %Y'), error = function(e) ''))),
            actionButton(ns('ha_pick_current'), 'Continue with published',
                        class = 'btn btn-primary', style = 'font-weight:600;')
          )
        } else {
          div(style = 'font-size:12px;color:#64748b;margin-bottom:14px;',
             'No published health-area map for this district yet.')
        },
        if (length(dropdown_choices)) tagList(
          div(style = 'font-size:11px;color:#64748b;margin-bottom:6px;', 'Or continue one of your drafts'),
          div(
            style = 'display:flex;gap:6px;',
            selectInput(ns('ha_pick_dropdown'), NULL, choices = dropdown_choices, width = '100%'),
            actionButton(ns('ha_pick_dropdown_go'), 'Go', class = 'btn btn-default')
          )
        ),
        div(style = 'margin-top:6px;', actionButton(ns('ha_pick_blank'), 'Start a new blank map', class = 'btn btn-default btn-sm')),
        # Offered only for campaigns with the same district boundary
        if (length(starts)) div(
          style = 'border-top:1px solid #e2e8f0;margin-top:14px;padding-top:12px;',
          div(style = 'font-size:12px;font-weight:600;color:#0f172a;margin-bottom:4px;', 'Or start from another campaign'),
          div(style = 'font-size:11px;color:#64748b;margin-bottom:8px;',
              'Starts a new draft with the scope and coordination sites of the campaign you choose, and either its published health areas or new ones drawn from where its teams worked.'),
          div(style = 'display:flex;gap:6px;',
              selectInput(ns('ha_pick_campaign'), NULL, choices = starts, width = '100%'),
              actionButton(ns('ha_pick_campaign_go'), 'Start', class = 'btn btn-default'))
        )
      ))
    }

    observeEvent(input$ha_pick_current, {
      dname <- picker_district(); req(!is.null(dname))
      current <- tryCatch(db_get_shared_version(pool, campaign_id(), dname), error = function(e) NULL)
      req(!is.null(current))
      .show_loading_modal(paste0('Loading ', dname, '...'))
      session$onFlushed(function() {
      # has_boundaries drives server.R's decision to skip straight to
      # Health Areas and lock out Landmarks/Facilities re-editing for
      # this session -- "Continue with published" always means an
      # already-published, already-locked-in version, so this is
      # effectively always TRUE here, but computed properly (not just
      # assumed) in case a shared version somehow has no saved boundaries
      # yet (e.g. published at facilities-stage only, if that's ever
      # possible).
      ha_request(list(
        district_name   = dname,
        version_id      = current$version_id,
        has_boundaries  = !is.null(current$snap$saved_dfa_sf) && nrow(current$snap$saved_dfa_sf) > 0,
        # Drives campaign_scope_locked_to_current in server.R -- "Continue
        # with current" is always an already-published, already-locked-in
        # version, so this is effectively always TRUE here too, same
        # reasoning as has_boundaries just above.
        has_facilities  = isTRUE(current$has_facilities),
        ts              = Sys.time()
      ))
      }, once = TRUE)
    }, ignoreInit = TRUE)

    observeEvent(input$ha_pick_campaign_go, {
      dname <- picker_district(); req(!is.null(dname))
      cid <- campaign_id(); uname <- username_r() %||% ''
      # Checked again here: only a version this district can really start from
      pick <- input$ha_pick_campaign; req(isTRUE(pick %in% unlist(.campaign_starts(cid, dname))))
      areas <- startsWith(pick, 'areas:'); src <- as.integer(sub('.*:', '', pick))
      .show_loading_modal(paste0('Loading ', dname, '...'))
      session$onFlushed(function() {
        new_id <- db_branch_version(pool, src, uname, cid, dname, with_areas = areas)
        if (is.null(new_id)) { removeModal(); showNotification('Could not start a new draft.', type = 'error', duration = 6); return() }
        ha_request(list(district_name = dname, version_id = new_id, has_boundaries = areas, has_facilities = TRUE, from_tracks = !areas, ts = Sys.time()))
      }, once = TRUE)
    }, ignoreInit = TRUE)

    # A draft from the dropdown, or a new blank map ('__blank__').
    .ha_pick <- function(choice) {
      dname <- picker_district(); req(!is.null(dname))
      choice <- choice %||% ''
      req(nzchar(choice))
      # Captured as plain variables BEFORE onFlushed -- reactive
      # expressions (campaign_id(), username_r()) can't be called from
      # inside an onFlushed callback at all ("Operation not allowed
      # without an active reactive context", confirmed directly), since
      # that callback runs outside any reactive context.
      cid <- campaign_id(); uname <- username_r() %||% ''
      .show_loading_modal(paste0('Loading ', dname, '...'))
      session$onFlushed(function() {
      if (identical(choice, '__blank__')) {
        new_id <- tryCatch(
          db_create_blank_version(pool, uname, cid, dname),
          error = function(e) { showNotification(paste('Could not start a new draft:', e$message), type = 'error', duration = 6); NULL }
        )
        if (is.null(new_id)) { removeModal(); return() }
        # A genuinely fresh blank draft -- always has_boundaries = FALSE,
        # never skips Landmarks/Facilities. has_facilities = FALSE for
        # the same reason -- Campaign Scope's own lock (see
        # campaign_scope_locked_to_current in server.R) never applies to
        # a brand-new draft either.
        ha_request(list(district_name = dname, version_id = new_id, has_boundaries = FALSE, has_facilities = FALSE, ts = Sys.time()))
      } else {
        # own_drafts (which populated this dropdown) is metadata-only --
        # a real fetch is needed here to know whether this SPECIFIC draft
        # already has saved boundaries or is still blank/in-progress.
        picked_id <- as.integer(choice)
        picked    <- tryCatch(db_get_version_by_id(pool, picked_id), error = function(e) NULL)
        if (is.null(picked)) { removeModal(); return() }
        ha_request(list(
          district_name  = dname,
          version_id     = picked_id,
          has_boundaries = !is.null(picked) && !is.null(picked$snap$saved_dfa_sf) && nrow(picked$snap$saved_dfa_sf) > 0,
          has_facilities = !is.null(picked) && isTRUE(picked$has_facilities),
          # A draft started from an earlier campaign's tracks goes straight to the map
          from_tracks    = isTRUE(db_version_track_source(pool, picked_id)$direct),
          ts             = Sys.time()
        ))
      }
      }, once = TRUE)
    }
    observeEvent(input$ha_pick_dropdown_go, .ha_pick(input$ha_pick_dropdown), ignoreInit = TRUE)
    observeEvent(input$ha_pick_blank, .ha_pick('__blank__'), ignoreInit = TRUE)

    # ── Team Areas drill-down (two steps: health area, then version) ────────
    team_picker_district <- reactiveVal(NULL)
    team_picker_ha_name  <- reactiveVal(NULL)

    observeEvent(input$team_row_click, {
      dname <- input$team_row_click
      team_picker_district(dname)
      team_picker_ha_name(NULL)
      .show_team_health_area_step(dname)
    }, ignoreInit = TRUE)

    .show_team_health_area_step <- function(district_name) {
      cid <- campaign_id()
      current_ha <- tryCatch(db_get_shared_version(pool, cid, district_name), error = function(e) NULL)
      if (is.null(current_ha) || is.null(current_ha$snap$dfa_names)) {
        showModal(modalDialog(
          title = paste0('Team Areas \u2014 ', district_name), size = 's', easyClose = TRUE,
          footer = modalButton('Close'),
          tags$p(style = 'font-size:13px;color:#64748b;',
                'This district needs a published health-area map before team areas can be mapped.')
        ))
        return(invisible(NULL))
      }
      ha_names <- setdiff(unlist(current_ha$snap$dfa_names), c('Inaccessible', 'Unpopulated'))
      summary_df <- tryCatch(db_get_district_team_area_summary(pool, cid, district_name), error = function(e) NULL)
      with_draft <- db_get_team_draft_health_areas(pool, cid, district_name)

      # Health area names go into the onclick JS as JSON string literals
      # (jsonlite-escaped) -- a name containing an apostrophe would
      # otherwise break out of a hand-quoted '...' string.
      pick_js <- function(input_id, han) sprintf("Shiny.setInputValue('%s%s', %s, {priority:'event'})",
                                                 ns(''), input_id, jsonlite::toJSON(han, auto_unbox = TRUE))
      rows <- lapply(sort(ha_names), function(han) {
        has_current <- !is.null(summary_df) && any(summary_df$health_area_name == han & summary_df$has_current)
        div(
          style = 'display:flex;justify-content:space-between;align-items:center;padding:8px 4px;border-bottom:1px solid #f1f5f9;',
          div(style = 'font-size:13px;color:#0f172a;', han,
             if (has_current && team_on()) tags$span(style = 'color:#166534;font-size:11px;margin-left:6px;', '\u2713 published')
             else if (han %in% with_draft && team_on()) tags$span(style = 'color:#64748b;font-size:11px;margin-left:6px;', 'draft')),
          div(style = 'display:flex;gap:6px;',
              tags$button(class = 'btn btn-default btn-xs', type = 'button', icon('pen'), 'Rename',
                          title = 'Rename this health area (boundaries are not changed)',
                          onclick = pick_js('team_rename_ha', han)),
              if (team_on()) tags$button(class = 'btn btn-default btn-xs', type = 'button', 'Open',
                          onclick = pick_js('team_pick_ha', han)))
        )
      })

      showModal(modalDialog(
        title = if (team_on()) paste0('Team Areas \u2014 ', district_name, ': choose a health area')
                else paste0('Rename health areas \u2014 ', district_name),
        size = 'm', easyClose = TRUE, footer = modalButton('Cancel'),
        div(style = 'max-height:400px;overflow-y:auto;', rows)
      ))
    }

    observeEvent(input$team_pick_ha, {
      han <- input$team_pick_ha
      team_picker_ha_name(han)
      .show_team_version_step(team_picker_district(), han)
    }, ignoreInit = TRUE)

    # ── Health area rename ──────────────────────────────────────────────────
    # Lives here, in the list of the district's PUBLISHED health areas,
    # because a rename applies to the published map in place
    # (db_rename_health_area()) and has to work after team areas have
    # started, when the Health Areas tab itself is locked. Names only --
    # boundaries, team areas and population figures stay exactly as they
    # are, just under the new name.
    rename_ha_old  <- reactiveVal(NULL)
    rename_ha_done <- reactiveVal(NULL)

    .show_rename_ha_modal <- function(old_name, value = old_name) {
      showModal(modalDialog(
        title = paste0('Rename health area — ', team_picker_district()), size = 's', easyClose = FALSE,
        footer = tagList(
          actionButton(ns('rename_ha_back'), 'Back', class = 'btn btn-default'),
          actionButton(ns('rename_ha_save'), 'Rename', class = 'btn btn-primary')
        ),
        div(style = 'font-size:12px;color:#64748b;margin-bottom:8px;',
            'Current name: ', tags$strong(old_name)),
        textInput(ns('rename_ha_new'), 'New name', value = value, width = '100%'),
        div(style = 'font-size:11px;color:#64748b;line-height:1.5;',
            'Only the name changes. Boundaries, team areas and population figures are kept as they are, ',
            'and the new name shows up everywhere, including exports.')
      ))
    }

    observeEvent(input$team_rename_ha, {
      rename_ha_old(input$team_rename_ha)
      .show_rename_ha_modal(input$team_rename_ha)
    }, ignoreInit = TRUE)

    observeEvent(input$rename_ha_back, {
      .show_team_health_area_step(team_picker_district())
    }, ignoreInit = TRUE)

    observeEvent(input$rename_ha_save, {
      dname <- team_picker_district(); old <- rename_ha_old()
      req(!is.null(dname), !is.null(old))
      cid <- campaign_id()
      new <- trimws(input$rename_ha_new %||% '')
      res <- tryCatch(db_rename_health_area(pool, cid, dname, old, new),
                      error = function(e) { showNotification(conditionMessage(e), type = 'error', duration = 6); NULL })
      if (is.null(res)) return()
      showNotification(sprintf('Renamed "%s" to "%s".', old, new), type = 'message', duration = 4)
      rename_ha_done(list(district_name = dname, campaign_id = cid, old_name = old, new_name = new,
                          version_id = res$version_id, ts = Sys.time()))
      rename_ha_old(NULL)
      .show_team_health_area_step(dname)
    }, ignoreInit = TRUE)

    .show_team_version_step <- function(district_name, health_area_name) {
      cid <- campaign_id(); uname <- username_r() %||% ''
      current <- tryCatch(db_get_current_team_area_version(pool, cid, district_name, health_area_name),
                          error = function(e) NULL)
      own_drafts <- tryCatch(db_get_owner_team_versions(pool, uname, cid, district_name, health_area_name),
                             error = function(e) NULL)
      if (!is.null(own_drafts) && nrow(own_drafts) > 0) {
        own_drafts <- own_drafts[is.na(own_drafts$archived_at), , drop = FALSE]
        if (!is.null(current)) own_drafts <- own_drafts[own_drafts$team_version_id != current$team_version_id, , drop = FALSE]
      }

      dropdown_choices <- character(0)
      if (!is.null(own_drafts) && nrow(own_drafts) > 0) {
        draft_choices <- setNames(
          as.character(own_drafts$team_version_id),
          paste0('Your draft v', own_drafts$version_number,
                ' (', format(own_drafts$last_updated_at, '%d %b %Y'), ')')
        )
        dropdown_choices <- draft_choices
      }

      showModal(modalDialog(
        title = paste0('Team Areas \u2014 ', district_name, ' / ', health_area_name),
        size = 'm', easyClose = TRUE,
        footer = tagList(
          actionButton(ns('team_pick_back'), 'Back', class = 'btn btn-default'),
          modalButton('Cancel')
        ),
        if (!is.null(current)) {
          div(
            style = 'border:1px solid #99f6e4;border-radius:8px;padding:12px 14px;margin-bottom:14px;background:#f0fdfa;',
            div(style = 'font-size:12px;font-weight:600;color:#0f172a;margin-bottom:4px;', 'Published version'),
            div(style = 'font-size:11px;color:#64748b;margin-bottom:8px;',
               sprintf('Published by %s on %s', current$submitted_by %||% current$owner_username,
                       tryCatch(format(current$shared_at, '%d %b %Y'), error = function(e) ''))),
            actionButton(ns('team_pick_current'), 'Continue with published',
                        class = 'btn btn-primary', style = 'font-weight:600;')
          )
        } else {
          div(style = 'font-size:12px;color:#64748b;margin-bottom:14px;',
             'No published team map for this health area yet.')
        },
        if (length(dropdown_choices)) tagList(
          div(style = 'font-size:11px;color:#64748b;margin-bottom:6px;', 'Or continue one of your drafts'),
          div(
            style = 'display:flex;gap:6px;',
            selectInput(ns('team_pick_dropdown'), NULL, choices = dropdown_choices, width = '100%'),
            actionButton(ns('team_pick_dropdown_go'), 'Go', class = 'btn btn-default')
          )
        ),
        div(style = 'margin-top:6px;', actionButton(ns('team_pick_blank'), 'Start a new blank map', class = 'btn btn-default btn-sm'))
      ))
    }

    observeEvent(input$team_pick_back, {
      .show_team_health_area_step(team_picker_district())
    }, ignoreInit = TRUE)

    observeEvent(input$team_pick_current, {
      dname <- team_picker_district(); han <- team_picker_ha_name()
      req(!is.null(dname), !is.null(han))
      cid <- campaign_id()
      current_ha <- tryCatch(db_get_shared_version(pool, cid, dname), error = function(e) NULL)
      current_team <- tryCatch(db_get_current_team_area_version(pool, cid, dname, han), error = function(e) NULL)
      req(!is.null(current_ha), !is.null(current_team))
      .show_loading_modal(paste0('Loading ', han, '...'))
      session$onFlushed(function() {
        team_request(list(district_name = dname, health_area_name = han,
                          health_area_version_id = current_ha$version_id,
                          team_version_id = current_team$team_version_id, ts = Sys.time()))
      }, once = TRUE)
    }, ignoreInit = TRUE)

    # A draft from the dropdown, or a new blank map ('__blank__').
    .team_pick <- function(choice) {
      dname <- team_picker_district(); han <- team_picker_ha_name()
      req(!is.null(dname), !is.null(han))
      choice <- choice %||% ''
      req(nzchar(choice))
      cid <- campaign_id()
      current_ha <- tryCatch(db_get_shared_version(pool, cid, dname), error = function(e) NULL)
      req(!is.null(current_ha))
      # Captured as a plain variable BEFORE onFlushed -- same reason as
      # ha_pick_dropdown_go's identical fix: username_r() can't be
      # called from inside an onFlushed callback at all.
      uname <- username_r() %||% ''
      .show_loading_modal(paste0('Loading ', han, '...'))
      session$onFlushed(function() {
      if (identical(choice, '__blank__')) {
        new_id <- tryCatch(
          db_create_team_area_draft(pool, uname, cid, dname, han, current_ha$version_id),
          error = function(e) { showNotification(paste('Could not start a new team-area draft:', e$message), type = 'error', duration = 6); NULL }
        )
        if (is.null(new_id)) { removeModal(); return() }
        team_request(list(district_name = dname, health_area_name = han,
                          health_area_version_id = current_ha$version_id,
                          team_version_id = new_id, ts = Sys.time()))
      } else {
        team_request(list(district_name = dname, health_area_name = han,
                          health_area_version_id = current_ha$version_id,
                          team_version_id = as.integer(choice), ts = Sys.time()))
      }
      }, once = TRUE)
    }
    observeEvent(input$team_pick_dropdown_go, .team_pick(input$team_pick_dropdown), ignoreInit = TRUE)
    observeEvent(input$team_pick_blank, .team_pick('__blank__'), ignoreInit = TRUE)

    # ── Public interface ──────────────────────────────────────────────────────
    list(
      campaign_id                  = campaign_id,
      activate_health_area_request = reactive(ha_request()),
      activate_team_area_request   = reactive(team_request()),
      open_sites_request           = reactive(sites_request()),
      health_area_renamed          = reactive(rename_ha_done())
    )
  })
}
