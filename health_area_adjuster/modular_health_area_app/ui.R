app_ui <- function() {
  fluidPage(
    shinyjs::useShinyjs(),
    
    tags$head(
      tags$link(
        rel = 'stylesheet',
        href = 'https://unpkg.com/leaflet@1.9.4/dist/leaflet.css',
        integrity = 'sha256-p4NxAoJBhIIN+hmNHrzRCf9tD/miZyoHS5obTRR9BMY=',
        crossorigin = ''
      ),
      tags$script(
        src = 'https://unpkg.com/leaflet@1.9.4/dist/leaflet.js',
        integrity = 'sha256-20nQCchB9co0qIjJZRGuk2/Z9VM+kNiyxNV1lvTlZBo=',
        crossorigin = ''
      ),
      # ?v=<file modified time>: browsers cache these by URL, so without it
      # an updated paint-app.js/styles.css could keep running the old copy
      # until a hard refresh.
      tags$link(rel = 'stylesheet', type = 'text/css',
                href = paste0('styles.css?v=', as.integer(file.mtime('www/styles.css')))),
      tags$script(src = paste0('paint-app.js?v=', as.integer(file.mtime('www/paint-app.js')))),
      
      tags$script(HTML("
        $(document).ready(function() {

          // NOTE: the v1 version of this file auto-enabled the intro
          // Continue button here based on the district <select> alone.
          // v2 requires BOTH a campaign and a district, and that's now
          // handled correctly on the R side via shinyjs::toggleState in
          // mod_intro_tab_v2.R (driven by planning_ready(), which checks
          // both). That old watcher is deliberately removed — leaving it
          // in would re-enable the button on district selection alone and
          // fight the correct R-side logic.

          // Header tab click
          // A tab marked data-confirm (Facilities on an already-mapped
          // district) asks the server first, which shows a warning dialog
          // and switches tab only if the user goes on.
          $(document).on('click', '.hdr-tab:not(.hdr-tab-locked)', function() {
            var val = $(this).data('tab');
            if ($(this).attr('data-confirm') === '1') {
              Shiny.setInputValue('confirm_tab_click', { tab: val, nonce: Date.now() }, { priority: 'event' });
              return;
            }
            $('#main_tabs a[data-value=\"' + val + '\"]').tab('show');
          });
          Shiny.addCustomMessageHandler('set_tab_confirm', function(msg) {
            $('.hdr-tab[data-tab=\"' + msg.value + '\"]').attr('data-confirm', msg.confirm ? '1' : '0');
          });

          // Sync header active state + invalidate maps
          $(document).on('shown.bs.tab', 'a[data-toggle=\"tab\"]', function(e) {
            var val = $(e.target).data('value');
            $('.hdr-tab').removeClass('hdr-tab-active');
            $('.hdr-tab[data-tab=\"' + val + '\"]').addClass('hdr-tab-active');
            [100, 400].forEach(function(d) {
              setTimeout(function() {
                if (window.paintApps) {
                  Object.keys(window.paintApps).forEach(function(k) {
                    var a = window.paintApps[k];
                    if (a && a.map) a.map.invalidateSize();
                  });
                }
                window.dispatchEvent(new Event('resize'));
              }, d);
            });
          });

          // Lock / unlock header tabs
          Shiny.addCustomMessageHandler('set_tab_enabled', function(msg) {
            var $t = $('.hdr-tab[data-tab=\"' + msg.value + '\"]');
            if (msg.enabled) {
              $t.removeClass('hdr-tab-locked');
              $t.removeAttr('title');
            } else {
              $t.addClass('hdr-tab-locked');
              $t.attr('title', msg.title || 'Select a campaign and district first');
            }
          });

          // Switch to a tab programmatically (used by Continue buttons)
          Shiny.addCustomMessageHandler('switch_tab', function(msg) {
            $('#main_tabs a[data-value=' + msg.value + ']').tab('show');
          });

          // Insert admin tab dynamically
          Shiny.addCustomMessageHandler('insert_nav_tab', function(msg) {
            if ($('.hdr-tab[data-tab=\"' + msg.value + '\"]').length) return;
            var $btn = $('<button class=\"hdr-tab\" data-tab=\"' + msg.value + '\">' + msg.label + '</button>');
            $('#header-tabs').append($btn);
          });

          // Facility loading overlay
          Shiny.addCustomMessageHandler('toggle_facility_loading', function(x) {
            var el = document.getElementById(x.id);
            if (el) el.style.display = x.show ? 'flex' : 'none';
          });

        });
      "))
    ),
    
    authUI('auth'),
    
    shinyjs::hidden(
      div(
        id = 'main_app',
        
        # Header bar
        div(
          id = 'app-header',
          
          div(
            id = 'header-title',
            tags$span('Somalia District Health Area Planning',
                      style = 'font-size: 14px; line-height: 1;'),
            tags$span('Vaccination Campaigns & Outreach',
                      style = 'color: #0d9488; font-size: 14px; line-height: 1;')
          ),
          
          div(
            id = 'header-tabs',
            tags$button(class = 'hdr-tab hdr-tab-active', `data-tab` = 'tab_intro',         'Introduction'),
            tags$button(class = 'hdr-tab hdr-tab-locked', `data-tab` = 'tab_orientation',   'Landmarks'),
            tags$button(class = 'hdr-tab hdr-tab-locked', `data-tab` = 'tab_campaign_scope', 'Campaign Scope'),
            tags$button(class = 'hdr-tab hdr-tab-locked', `data-tab` = 'tab_health_facility_mapping', 'Facilities'),
            tags$button(class = 'hdr-tab hdr-tab-locked', `data-tab` = 'tab_health_area_mapping',     'Health Areas'),
            tags$button(class = 'hdr-tab hdr-tab-locked', `data-tab` = 'tab_team_area_mapping',       'Team Areas'),
            tags$button(class = 'hdr-tab hdr-tab-locked', `data-tab` = 'tab_sites', 'Sites'),
            tags$button(class = 'hdr-tab', `data-tab` = 'tab_export', 'Export')
          ),

          # Guide link, pinned to the far right of the header bar regardless
          # of how #app-header's own flex layout is set up in styles.css --
          # margin-left:auto pushes it past #header-title/#header-tabs
          # without needing to touch that stylesheet. Opens in a separate
          # browser tab (target="_blank") so it can be viewed side by side
          # with the tool -- same link mod_intro_tab_v2.R used to render
          # next to the campaign selector; now that it's here globally,
          # that copy has been removed from the Introduction tab.
          tags$a(
            id = 'header-guide-link',
            href = 'guide/index.html', target = '_blank',
            style = 'margin-left:auto; display:flex; align-items:center; gap:6px; font-size: 13px; color: #ffffff; text-decoration: none; white-space: nowrap; opacity: 0.85;',
            icon('book'), 'User Guide'
          ),
          # Sign out: the login lives only in this page's session (no cookie),
          # so reloading the page returns to the sign-in screen. Unsent
          # painting is saved as a draft before the page goes (paint-app.js).
          tags$a(
            id = 'header-signout-link', href = '#', onclick = 'location.reload(); return false;',
            style = 'margin-left:18px; display:flex; align-items:center; gap:6px; font-size: 13px; color: #ffffff; text-decoration: none; white-space: nowrap; opacity: 0.85;',
            icon('right-from-bracket'), 'Sign out'
          )
        ),

        # Health-area / team-area session status bars — at most one is
        # ever visible at a time (each toggles its own visibility via
        # shinyjs::show/hide, keyed to whether that track's session is
        # currently active), so stacking both here is safe regardless of
        # which tab the user is actually on.
        sessionToolbarUI('ha_session'),
        sessionToolbarUI('ta_session'),

        tabsetPanel(
          id   = 'main_tabs',
          type = 'tabs',
          
          tabPanel(title = 'Introduction',    value = 'tab_intro',
                   introTabUI('intro')),
          
          tabPanel(title = 'Landmarks',       value = 'tab_orientation',
                   orientationTabUI('orientation')),

          tabPanel(title = 'Campaign Scope',  value = 'tab_campaign_scope',
                   campaignScopeTabUI('campaign_scope')),

          tabPanel(title = 'Facilities',      value = 'tab_health_facility_mapping',
                   facilityTabUI('facility')),
          
          tabPanel(title = 'Health Areas',    value = 'tab_health_area_mapping',
                   healthAreaTabUI('health_area')),
          
          tabPanel(title = 'Team Areas',      value = 'tab_team_area_mapping',
                   teamAreaTabUI('team_area')),

          tabPanel(title = 'Sites',           value = 'tab_sites',
                   sitesTabUI('sites')),

          tabPanel(title = 'Export',          value = 'tab_export',
                   exportTabUI('export'))
        )
      )
    )
  )
}
