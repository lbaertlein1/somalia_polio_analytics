# =============================================================================
# load_district_recipients.R -- load a district contact list (FETP / MoH /
# task force relays) as the recipients of each district's message
#
# The contact list's WhatsApp_Groups sheet (columns District, Team, Name,
# Phone, WhatsApp number) gives each district's relays. Each becomes a
# district recipient (supervisors row with health area '') of the campaign,
# replacing that district's list: they get the district message with every
# health area's My Maps link, to forward to the health area supervisors.
# A district's WhatsApp group, once it exists, is added on the app's Check
# supervisors page (Type Group).
#
# Usage (from vaccine_buddy/):
#   Rscript scripts/load_district_recipients.R <contacts.xlsx> <campaign_id> [--dry-run]
# e.g. Rscript scripts/load_district_recipients.R data/contacts/Contact_Numbers_VBSupport_Team_AutomatedMessages_Day4.xlsx 10
# Database settings from .env; ones already set in the environment win
# (e.g. VB_DB_HOST=localhost VB_DB_PORT=15432 through an SSH tunnel).
# =============================================================================

args <- commandArgs(TRUE)
dry <- '--dry-run' %in% args; args <- args[!startsWith(args, '--')]
if (length(args) < 2) stop('Usage: Rscript scripts/load_district_recipients.R <contacts.xlsx> <campaign_id> [--dry-run]')
xlsx <- args[1]; campaign_id <- as.integer(args[2])

# .env, without overriding what's already set
if (file.exists('.env')) for (l in readLines('.env', warn = FALSE)) {
  m <- regmatches(l, regexec('^([A-Za-z_][A-Za-z0-9_]*)=(.*)$', l))[[1]]
  if (length(m) == 3 && !nzchar(Sys.getenv(m[2]))) do.call(Sys.setenv, stats::setNames(list(m[3]), m[2]))
}
`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a
env_first <- function(keys, default = '') { for (k in keys) { v <- Sys.getenv(k); if (nzchar(v)) return(v) }; default }
source('R/messages.R'); source('R/vb_db.R')

# Contact-list spellings -> district names of the GTS grid / app
DISTRICTS <- c(Abdiaziz = 'Abdul Aziz', Bondhere = 'Bondere', Darusalam = 'Darusalam', Daynile = 'Danyile',
               Dharkanley = 'Dharkenly', Garasbaley = 'Garasbaley', Gubadley = 'Gubadley', Hamarjajab = 'Hamar Jabjab',
               Hamarweyne = 'Hamar Weyn', Heliwa = 'Heliwa', Hodan = 'Hodan', Howlwadag = 'Hawal Wadag', Karan = 'Karan',
               Kaxda = 'Kahda', Shangani = 'Shangani', Shibis = 'Shibis', Waberi = 'Waberi', Wadajir = 'Wadajir',
               Wartanabadda = 'Warta Nabada', Yaqshid = 'Yaqshid')

w <- as.data.frame(suppressMessages(readxl::read_excel(xlsx, sheet = 'WhatsApp_Groups', col_types = 'text')))[, 1:5]
names(w) <- c('district', 'role', 'name', 'phone', 'whatsapp')
w <- w[!is.na(w$district) & !is.na(w$name), ]
w$district <- trimws(w$district)
unknown <- setdiff(w$district, names(DISTRICTS))
if (length(unknown)) stop('District names not in the list above: ', paste(unknown, collapse = ', '))
w$app_district <- unname(DISTRICTS[w$district])
w$phone <- normalize_phone(ifelse(is.na(w$whatsapp) | !nzchar(w$whatsapp), w$phone, w$whatsapp))
bad <- w[nchar(w$phone) < 11, ]
if (nrow(bad)) stop('Rows without a usable WhatsApp number: ', paste(bad$name, collapse = ', '))

cat(sprintf('%d recipients in %d districts for campaign %d%s\n', nrow(w), length(unique(w$app_district)), campaign_id,
            if (dry) ' (dry run: nothing written)' else ''))
print(as.data.frame(table(district = w$app_district, role = w$role)) |> stats::reshape(idvar = 'district', timevar = 'role', direction = 'wide'),
      row.names = FALSE)
if (dry) quit(save = 'no')

vb_pool <- vb_connect()
for (d in sort(unique(w$app_district))) {
  x <- w[w$app_district == d, ]
  vb_set_supervisors(campaign_id, d, data.frame(health_area_name = '', supervisor_name = x$name, phone = x$phone),
                     user = 'load_district_recipients', health_areas = '')
}
n <- DBI::dbGetQuery(vb_pool, "SELECT district_name, COUNT(*)::int AS n FROM supervisors
                               WHERE campaign_id = $1 AND health_area_name = '' AND is_active GROUP BY 1 ORDER BY 1", list(campaign_id))
cat('\nStored district recipients:\n'); print(n, row.names = FALSE)
cat('Total:', sum(n$n), '\n')
pool::poolClose(vb_pool)
