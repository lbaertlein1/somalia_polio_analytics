# =============================================================================
# deploy.R -- publish the Missed places review app to shinyapps.io
# (account emro-polio-analytics). Run from vaccine_buddy/:
#   source('missed_places_review/deploy.R')
#
# Uploads app.R, app_data.rds (prep_app_data.R) and www/, plus a .env with
# only the vaccine_buddy database settings (VB_DB_*) taken from
# vaccine_buddy/.env -- no other passwords. Staged in a temporary folder
# that is deleted afterwards.
# =============================================================================

app_dir <- 'missed_places_review'
if (!file.exists(file.path(app_dir, 'app.R'))) stop('Run from vaccine_buddy/.')
app_files <- c('app.R', 'app_data.rds', file.path('www', list.files(file.path(app_dir, 'www'))))
missing <- app_files[!file.exists(file.path(app_dir, app_files))]
if (length(missing) || !file.exists('.env')) stop('Missing before deploy: ', paste(c(missing, if (!file.exists('.env')) '.env'), collapse = ', '))

stage <- file.path(tempdir(), 'missed_places_review_deploy')
unlink(stage, recursive = TRUE)
for (f in app_files) {
  dir.create(dirname(file.path(stage, f)), recursive = TRUE, showWarnings = FALSE)
  file.copy(file.path(app_dir, f), file.path(stage, f))
}
env <- readLines('.env', warn = FALSE)
writeLines(env[grepl('^VB_DB_(HOST|PORT|NAME|USER|PASSWORD|SSL)=', env)], file.path(stage, '.env'))

tryCatch(
  rsconnect::deployApp(
    appDir = stage, appFiles = c(app_files, '.env'), appName = 'missed_places_review',
    account = 'emro-polio-analytics', server = 'shinyapps.io',
    forceUpdate = TRUE, lint = FALSE, launch.browser = FALSE),
  finally = unlink(stage, recursive = TRUE))
