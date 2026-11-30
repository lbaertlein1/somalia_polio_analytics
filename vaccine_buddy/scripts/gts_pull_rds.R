# =============================================================================
# gts_pull_rds.R -- pull everything GTS holds for one tracking round, unfiltered,
# into .rds files.
#
#   Rscript scripts/gts_pull_rds.R [<round_id> [<first UTC day> [<last UTC day>]]]
#   e.g. Rscript scripts/gts_pull_rds.R 1256 2026-11-26 2026-11-30
#
# Run from the vaccine_buddy folder. Defaults: round 1256 (SIA Nov 2026,
# campaign 10), 2026-11-26 to today (UTC). Needs GTS_USER / GTS_PASSWORD in .env
# (an account with "API access" in the organization that owns the round).
# No database or app code is used.
#
# WHAT IS PULLED (GTS OData API, https://gts.health/fastapi/odata/v1/)
#   track      track/<round>      GPS points with GTS's spatial labels (team,
#                                 device, accuracy, targeted area, health area...)
#   raw_track  raw_track/<round>  the same points as received, with GTS's Valid flag
#   odk_<id>   odk/<round>_<id>   every ODK form attached to the round (for 1256:
#                                 387 Vaccine_Buddy_temperature_GTS,
#                                 388 Vaccine_Buddy_events_GTS)
#
# NOTHING IS DROPPED OR CHANGED
#   - Every field GTS returns is kept, with its GTS name. Values are kept as
#     parsed from the JSON (nothing recoded, rounded or converted to local time).
#   - No filtering: invalid, inaccurate, duplicate and out-of-area rows are all kept.
#     Duplicate ids (GTS sometimes returns the same row twice) are NOT removed;
#     the log counts them.
#   - Rows with no timestamp, which a time window can't catch, are pulled
#     separately into the "_no_time" file of each source.
#
# HOW IT AVOIDS MISSING ROWS
#   GTS can't report a row count ($count is not supported), so completeness is
#   protected by the way rows are requested: each source is requested one UTC hour
#   at a time, over windows that join end to end ("ge start and lt end"). An hour
#   with more rows than one page (PAGE_SIZE) is split in half, again and again,
#   so that every request fits in a single page and GTS's paging (where the
#   overlaps came from) is never used. If a request still comes back with a
#   next-page link, the script stops rather than save a partial pull.
#   A request that fails is retried 4 times and then stops the script; nothing
#   is saved for a day that did not finish.
#
# DAYS ARE UTC DAYS (as on GTS's own dashboard). A Somalia local day (UTC+3)
# runs 21:00 UTC the day before to 21:00 UTC, so it spans two files.
# Track and raw_track are windowed on GPS_Timestamp_UTC; forms on
# Submitted_at_localized (which is UTC despite its name).
#
# OUTPUT  data/gts_data/pull_<round>/   (data/ is git-ignored)
#   <source>_<YYYY-MM-DD>.rds   one data.frame per source and UTC day (0 rows if none)
#   <source>_no_time.rds        rows with no timestamp
#   <source>_all.rds            all days + no_time stacked, for convenience
#   pull_log.rds / .csv         one row per request: source, window, rows,
#                               duplicate ids, pulled_at, url
#   Re-running replaces the files of the days pulled; other days are left alone.
#   Recent days fill in as phones upload late, so re-pull them for final numbers.
# =============================================================================

suppressPackageStartupMessages({ library(httr2); library(jsonlite); library(data.table) })

# ---- settings ---------------------------------------------------------------
args      <- commandArgs(trailingOnly = TRUE)
ROUND_ID  <- as.integer(if (length(args) >= 1) args[1] else 1256)
FIRST_DAY <- as.Date(if (length(args) >= 2) args[2] else '2026-11-26')
LAST_DAY  <- as.Date(if (length(args) >= 3) args[3] else format(Sys.time(), '%Y-%m-%d', tz = 'UTC'))
ODATA     <- 'https://gts.health/fastapi/odata/v1/'
PAGE_SIZE <- 50000L                       # asked for with Prefer: odata.maxpagesize
OUT_DIR   <- file.path('data', 'gts_data', sprintf('pull_%d', ROUND_ID))

if (file.exists('.env')) dotenv::load_dot_env('.env')
if (!nzchar(Sys.getenv('GTS_USER')) || !nzchar(Sys.getenv('GTS_PASSWORD')))
  stop('GTS_USER / GTS_PASSWORD are not set (.env in the vaccine_buddy folder).')
dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)
say <- function(...) { cat(format(Sys.time(), '%H:%M:%S '), ..., '\n', sep = ''); flush.console() }
iso <- function(t) format(t, '%Y-%m-%dT%H:%M:%SZ', tz = 'UTC')

# ---- one request -> one data.frame ------------------------------------------
# Returns list(rows = data.frame, more = TRUE if GTS sent a next-page link, url).
# Nested JSON objects are flattened to columns named parent.child.
gts_request <- function(path, filter = NULL) {
  req <- request(paste0(ODATA, path)) |>
    req_auth_basic(Sys.getenv('GTS_USER'), Sys.getenv('GTS_PASSWORD')) |>
    req_headers(Prefer = sprintf('odata.maxpagesize=%d', PAGE_SIZE)) |>
    req_url_query(`$filter` = filter) |>   # NULL = no filter
    req_timeout(300) |>
    req_retry(max_tries = 4, backoff = function(i) 10 * i,
              is_transient = function(r) resp_status(r) %in% c(429, 500, 502, 503, 504))
  b <- fromJSON(resp_body_string(req_perform(req)), simplifyVector = TRUE, flatten = TRUE)
  rows <- if (NROW(b$value) > 0) as.data.frame(b$value, stringsAsFactors = FALSE) else data.frame()
  list(rows = rows, more = !is.null(b[['@odata.nextLink']]), url = req$url)
}

log_rows <- list()
note <- function(source, from, to, res) {
  ids <- if ('id' %in% names(res$rows)) res$rows$id else NULL
  log_rows[[length(log_rows) + 1]] <<- data.frame(
    source = source, window_from_utc = if (is.null(from)) NA else iso(from),
    window_to_utc = if (is.null(to)) NA else iso(to), rows = nrow(res$rows),
    duplicate_ids = if (is.null(ids)) NA_integer_ else sum(duplicated(ids)),
    pulled_at_utc = iso(Sys.time()), url = res$url, stringsAsFactors = FALSE)
}

# ---- one time window, split until each request fits in one page -------------
pull_window <- function(source, path, time_field, from, to) {
  res <- gts_request(path, sprintf('%s ge %s and %s lt %s', time_field, iso(from), time_field, iso(to)))
  if (nrow(res$rows) < PAGE_SIZE && !res$more) { note(source, from, to, res); return(res$rows) }
  if (as.numeric(difftime(to, from, units = 'secs')) <= 1)
    stop(sprintf('%s: more than %d rows in one second (%s) -- cannot split further.', source, PAGE_SIZE, iso(from)))
  mid <- from + floor(as.numeric(difftime(to, from, units = 'secs')) / 2)
  say('  ', source, ' ', iso(from), ' has >= ', PAGE_SIZE, ' rows, splitting')
  rbindlist(list(pull_window(source, path, time_field, from, mid),
                 pull_window(source, path, time_field, mid, to)), fill = TRUE)
}

# ---- sources ----------------------------------------------------------------
forms <- gts_request('odk_table_names')$rows
forms <- forms[as.integer(forms$tracking_round_id) == ROUND_ID, ]
sources <- rbind(
  data.frame(source = c('track', 'raw_track'), path = sprintf(c('track/%d', 'raw_track/%d'), ROUND_ID),
             time_field = 'GPS_Timestamp_UTC', stringsAsFactors = FALSE),
  if (nrow(forms)) data.frame(source = paste0('odk_', forms$form_id),
                              path = sprintf('odk/%d_%d', ROUND_ID, as.integer(forms$form_id)),
                              time_field = 'Submitted_at_localized', stringsAsFactors = FALSE))
run_start <- iso(Sys.time())
say('Round ', ROUND_ID, ', UTC days ', format(FIRST_DAY), ' to ', format(LAST_DAY), ' -> ', OUT_DIR)
if (nrow(forms)) say('Forms: ', paste(forms$form_id, forms$form_name, collapse = '; '))

# ---- pull -------------------------------------------------------------------
days <- seq(FIRST_DAY, LAST_DAY, by = 'day')
for (s in seq_len(nrow(sources))) {
  src <- sources[s, ]
  for (d in seq_along(days)) {
    start <- as.POSIXct(format(days[d]), tz = 'UTC')
    hours <- start + (0:24) * 3600
    parts <- lapply(1:24, function(h) pull_window(src$source, src$path, src$time_field, hours[h], hours[h + 1]))
    day_df <- as.data.frame(rbindlist(parts, fill = TRUE))
    saveRDS(day_df, file.path(OUT_DIR, sprintf('%s_%s.rds', src$source, format(days[d]))))
    say(src$source, ' ', format(days[d]), ': ', nrow(day_df), ' rows')
  }
  # rows with no timestamp can't fall in any window. Some GTS sources
  # (raw_track) reject an "eq null" filter with HTTP 400: then that check
  # can't be made for the source; this is said on screen and in the log
  # (rows = NA), and no _no_time file is written.
  res <- tryCatch(gts_request(src$path, sprintf('%s eq null', src$time_field)),
                  httr2_http_400 = function(e) NULL)
  if (is.null(res)) {
    log_rows[[length(log_rows) + 1]] <- data.frame(
      source = src$source, window_from_utc = NA, window_to_utc = NA, rows = NA_integer_, duplicate_ids = NA_integer_,
      pulled_at_utc = iso(Sys.time()), url = 'no-timestamp check refused by GTS (HTTP 400)', stringsAsFactors = FALSE)
    unlink(file.path(OUT_DIR, sprintf('%s_no_time.rds', src$source)))
    say(src$source, ' no timestamp: GTS refuses this check for this source (HTTP 400), skipped')
  } else {
    if (res$more) stop(src$source, ': rows with no timestamp fill more than one page.')
    note(src$source, NULL, NULL, res)
    saveRDS(res$rows, file.path(OUT_DIR, sprintf('%s_no_time.rds', src$source)))
    say(src$source, ' no timestamp: ', nrow(res$rows), ' rows')
  }

  # every day file on disk for this source (including days from earlier runs)
  files <- c(sort(list.files(OUT_DIR, sprintf('^%s_[0-9]{4}-[0-9]{2}-[0-9]{2}[.]rds$', src$source), full.names = TRUE)),
             file.path(OUT_DIR, sprintf('%s_no_time.rds', src$source)))
  files <- files[file.exists(files)]
  saveRDS(as.data.frame(rbindlist(lapply(files, readRDS), fill = TRUE)),
          file.path(OUT_DIR, sprintf('%s_all.rds', src$source)))
}

# ---- log --------------------------------------------------------------------
log <- do.call(rbind, log_rows)
old <- file.path(OUT_DIR, 'pull_log.rds')
if (file.exists(old)) log <- rbind(readRDS(old), log)       # keeps the history of every run
saveRDS(log, old); utils::write.csv(log, file.path(OUT_DIR, 'pull_log.csv'), row.names = FALSE)

this_run <- log[log$pulled_at_utc >= run_start, ]
print(aggregate(cbind(rows, duplicate_ids) ~ source, data = transform(this_run, duplicate_ids = ifelse(is.na(duplicate_ids), 0L, duplicate_ids)), FUN = sum))
say('Done. Files in ', normalizePath(OUT_DIR))
