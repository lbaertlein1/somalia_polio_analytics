# =============================================================================
# fetch_gts_area_ids.R -- every health area's GTS ID for a tracking round,
# for the GTS map links in the district messages (gts_map_link(), R/gts.R)
#
# A GTS map link opens one health area by its GTS feature ID
# (https://gts.health/map?tr=<round>&guid=<public key>&lvl=2&area_parent_id=<ID>&view_by=Areas).
# Those IDs are GTS's own numbers, given when the health area layer was
# uploaded; they can't be worked out from our files, and the documented
# OData export of health area indicators (indicator/<round>_2) times out for
# a round this size. So this reads them the way the GTS map does:
#   1. sign in with our own GTS account (GTS_USER / GTS_PASSWORD in .env)
#   2. GraphQL: the round's stack and its base layers (districts, health
#      areas, team areas) -- the health area layer is the one named
#      "...Health Areas..." (or --layer-index, 1 = the second base layer)
#   3. each district's health areas: /api/stacks/<stack>/layers/<layer>/
#      features?parent_feature_id=<district>&with_attribute_values=true
#      (without a parent it returns nothing; GraphQL layerFeatures stops at 100)
# Each GTS health area carries the attributes of the uploaded file, including
# our ha_id, so it is matched to the app's grid exactly; names are only a
# fallback. NB: steps 2-3 are GTS's internal map API, not its documented
# one, so they may change.
#
# Needed again for a new tracking round or a new health area layer in GTS --
# not for a new targeted-area layer (that needs the app's grid file replaced
# instead: data/gts_grids/, rounds.csv).
#
# Usage (from vaccine_buddy/):
#   Rscript scripts/fetch_gts_area_ids.R <tracking_round_id> [--dry-run] [--layer-index=N]
# e.g. Rscript scripts/fetch_gts_area_ids.R 1256
# Writes data/gts_grids/gts_area_ids_<round>.csv (district, health_area, gts_id),
# using the round's grid in data/gts_grids/rounds.csv for our names.
# =============================================================================

suppressPackageStartupMessages({ library(httr2); library(sf) })
args <- commandArgs(TRUE)
dry <- '--dry-run' %in% args
layer_index <- sub('^--layer-index=', '', grep('^--layer-index=', args, value = TRUE))
args <- args[!startsWith(args, '--')]
if (length(args) < 1) stop('Usage: Rscript scripts/fetch_gts_area_ids.R <tracking_round_id> [--dry-run] [--layer-index=N]')
round_id <- as.integer(args[1])

if (file.exists('.env')) dotenv::load_dot_env('.env')
`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a
ODK_TZ <- 'Africa/Mogadishu'
source('R/gts.R')
if (!nzchar(Sys.getenv('GTS_USER')) || !nzchar(Sys.getenv('GTS_PASSWORD'))) stop('GTS_USER / GTS_PASSWORD are not set in .env.')

# 1. Sign in (our own account, the GTS dashboard's sign-in)
r <- request('https://gts.health/auth/realms/gts/protocol/openid-connect/token') |>
  req_body_form(client_id = 'dashboard', grant_type = 'password',
                username = Sys.getenv('GTS_USER'), password = Sys.getenv('GTS_PASSWORD')) |>
  req_error(is_error = function(r) FALSE) |> req_perform()
if (resp_status(r) != 200) stop('GTS sign-in failed (HTTP ', resp_status(r), '): ', substr(resp_body_string(r), 1, 200))
tok <- resp_body_json(r)$access_token
gql <- function(q) {
  x <- resp_body_json(request('https://gts.health/graphql') |> req_auth_bearer_token(tok) |>
                        req_body_json(list(query = q)) |> req_perform(), simplifyVector = TRUE)
  if (!is.null(x$errors)) stop('GTS GraphQL: ', paste(x$errors$message, collapse = '; '))
  x$data
}

# 2. The round's layers
tr <- gql(sprintf('{ trackingRound(id: %d) { id name stack { id baseLayers { id name featureCount } } } }', round_id))$trackingRound
if (is.null(tr)) stop('Tracking round ', round_id, ' is not visible to this GTS account.')
bl <- tr$stack$baseLayers
cat(sprintf('Round %d "%s", stack %s. Base layers:\n', round_id, tr$name, tr$stack$id))
print(bl, row.names = FALSE)
k <- if (length(layer_index)) as.integer(layer_index) + 1L else grep('health area', bl$name, ignore.case = TRUE)[1]
if (is.na(k) || k < 2 || k > nrow(bl)) stop('No health area layer found; give --layer-index=N (0 = first base layer).')
ha_layer <- bl$id[k]; parent_layer <- bl$id[k - 1]
cat(sprintf('Health areas: layer %s "%s" (%d); parents: layer %s "%s"\n', ha_layer, bl$name[k], bl$featureCount[k], parent_layer, bl$name[k - 1]))

# 3. Each parent's (district's) health areas
parents <- gql(sprintf('{ layerFeatures(layerId: %s) { features { id label } featuresTotal } }', parent_layer))$layerFeatures
if (nrow(parents$features) < parents$featuresTotal)
  stop('Only ', nrow(parents$features), ' of ', parents$featuresTotal, ' parent areas returned (GraphQL limit) -- add paging here.')
ha <- do.call(rbind, lapply(seq_len(nrow(parents$features)), function(i) {
  f <- resp_body_json(request(sprintf('https://gts.health/api/stacks/%s/layers/%s/features', tr$stack$id, ha_layer)) |>
                        req_url_query(parent_feature_id = parents$features$id[i], with_attribute_values = 'true') |>
                        req_auth_bearer_token(tok) |> req_perform(), simplifyVector = TRUE)
  if (NROW(f) == 0) return(NULL)
  av <- f$attribute_values
  data.frame(district_label = parents$features$label[i], gts_id = as.character(f$id), label = f$label,
             ha_id = if (is.data.frame(av) && !is.null(av$ha_id)) av$ha_id else NA_character_)
}))
cat(sprintf('GTS returned %d health areas (layer has %d).\n', nrow(ha), bl$featureCount[k]))

# Our names, from the round's grid
rr <- utils::read.csv(file.path(GTS_GRID_DIR, 'rounds.csv'), stringsAsFactors = FALSE)
rr <- rr[rr$tracking_round_id %in% round_id, ]
if (nrow(rr) == 0) stop('Round ', round_id, ' is not in ', file.path(GTS_GRID_DIR, 'rounds.csv'))
g <- gts_grid(file.path(GTS_GRID_DIR, rr$grid_file[1]))
raw <- sf::st_drop_geometry(sf::st_read(paste0('/vsizip/', file.path(GTS_GRID_DIR, rr$grid_file[1])), quiet = TRUE))
ours <- unique(data.frame(district = raw$district, health_area = raw$ha_name, ha_id = raw$ha_id))
i <- match(ours$ha_id, ha$ha_id)                                                     # exact, by our ha_id
by_name <- is.na(i)
i[by_name] <- match(paste(ours$district, ours$health_area)[by_name], paste(ha$district_label, ha$label))   # fallback
out <- data.frame(district = ours$district, health_area = ours$health_area, gts_id = ha$gts_id[i])
cat(sprintf('Our health areas: %d; matched by ha_id %d, by name %d, not found %d\n', nrow(ours),
            sum(!by_name), sum(by_name & !is.na(i)), sum(is.na(out$gts_id))))
if (any(is.na(out$gts_id))) { cat('Not found in GTS:\n'); print(out[is.na(out$gts_id), 1:2], row.names = FALSE) }

# Check against the IDs already on file (from track data or an earlier run)
old <- gts_area_ids(round_id)
if (nrow(old)) {
  j <- match(paste(old$district, old$health_area), paste(out$district, out$health_area))
  cat(sprintf('Already on file: %d; same ID %d, different ID %d\n', nrow(old),
              sum(old$gts_id == out$gts_id[j], na.rm = TRUE), sum(old$gts_id != out$gts_id[j], na.rm = TRUE)))
}

out <- out[!is.na(out$gts_id), ]
out <- out[order(out$district, out$health_area), ]
if (dry) { cat('Dry run: nothing written.\n'); quit(save = 'no') }
utils::write.csv(out, gts_area_ids_file(round_id), row.names = FALSE)
cat(sprintf('Wrote %d health area IDs to %s\n', nrow(out), gts_area_ids_file(round_id)))
