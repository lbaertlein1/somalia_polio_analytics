# The limit applies to the whole folder scan, before the exclusions below
# (data/ alone is ~7 GB of pipeline caches). The deployed bundle is far smaller.
options(rsconnect.max.bundle.size = 10 * 1024^3)

all_files <- rsconnect::listBundleFiles(getwd())$contents

# Only what the app uses is sent. Exports, database backups, scripts and tests
# that sit in this folder stay on this computer.
app_top  <- c("global.R", "ui.R", "server.R", ".env", "bfs_propagate.cpp")
app_dirs <- c("bfsprop/", "cache/", "data/", "helpers/", "odk_forms/", "tabs/", "www/")
wanted   <- all_files %in% app_top | Reduce(`|`, lapply(app_dirs, startsWith, x = all_files))

# Folders under data/ that only the scripts read.
script_data <- paste0("data/", c("osm_inputs", "land_surface_cache", "elevation_cache", "terra_temp",
                                 "worldpop_fresh", "manual_data", "checks"), "/")
exclude <- all_files[!wanted | Reduce(`|`, lapply(script_data, startsWith, x = all_files))]

# Friction: the app only reads the per-district files of each boundary set,
# data/friction/<set>/district_standardized/*.tif. Everything else under
# data/friction/ (national surfaces, intermediate steps, and the old
# un-versioned data/friction/district_standardized/) is left out.
friction_files <- all_files[startsWith(all_files, "data/friction/")]
friction_keep  <- grepl("^data/friction/[^/]+/district_standardized/[^/]+\\.tif$", friction_files)
exclude <- union(exclude, friction_files[!friction_keep])

app_files <- setdiff(all_files, exclude)

cat("Excluded:", length(exclude), "\n")
cat("Deploying:", length(app_files), "\n")

rsconnect::deployApp(
  appFiles = app_files,
  appName = "health_area_adjuster",
  forceUpdate = TRUE,
  lint = FALSE
)
