# =============================================================================
# Vaccine Buddy -- missed-area follow-up
#
# 1. Reads the campaign's published health areas, IDP sites and health
#    facilities from the health area adjuster DB (map context, landmarks).
# 2. Reads Vaccine Buddy GPS for the chosen days straight from the GTS API
#    (R/gts.R): every track point with the GTS targeted area it fell in and
#    GTS's Valid flag.
# 3. Every GTS targeted area (the grid uploaded to the round,
#    data/gts_grids/) with no valid team point is a missed place, with the
#    grid's own under-5 estimate, health area and team area. Cells can be
#    painted on or off by hand.
# 4. Sends each health area supervisor a WhatsApp message (click-to-send)
#    with a link to a Google My Maps map of that area's missed places.
#
# ODK is still used for local place names (campaign monitoring, R/place_names.R),
# refreshed on the VM by scripts/sync_odk.R; Vaccine Buddy tracks are no
# longer pulled from ODK (--tracks brings that back). Kept in the code but
# not used by the screens: the 100 m WorldPop analysis (analysis.R) and the
# other ways of sending (places list, supervisor page link, PDF maps).
#
# Two faces, one app (routed in app.R on the ?t= query parameter):
#   - admin (login, this app's own accounts): run analysis, check contacts, send
#   - supervisor (?t=<token>, no login): their own missed places
#
# =============================================================================

library(shiny)
library(shinyjs)
library(sf)
# terra is used as terra::... only -- attaching it masks sort()/unique() with
# S4 generics that turn Shiny's silent req() into a real error
library(dplyr)
library(leaflet)
library(leaflet.extras)
library(DT)
library(rhandsontable)
library(pool)
library(DBI)
library(RPostgres)

if (file.exists('.env')) dotenv::load_dot_env('.env')

# Settings and helpers (%||%, env_first, ODK_TZ, DEFAULT_PARAMS, ...): R/00_config.R

# --- Code -----------------------------------------------------------------------
for (f in list.files('R', pattern = '\\.R$', full.names = TRUE)) source(f, local = TRUE)

# --- Connections ------------------------------------------------------------------
adj_pool <- tryCatch(adj_connect(), error = function(e) { message('Adjuster DB connection failed: ', conditionMessage(e)); NULL })
vb_pool  <- tryCatch(vb_connect(),  error = function(e) { message('Vaccine Buddy DB connection failed: ', conditionMessage(e)); NULL })
onStop(function() {
  if (!is.null(adj_pool)) pool::poolClose(adj_pool)
  if (!is.null(vb_pool))  pool::poolClose(vb_pool)
})

