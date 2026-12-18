# Stage 3c: build every target-area scheme for all Banadir health areas (November health areas).
# Parallel over health areas (largest first); one .rds per health area so the run can resume.
# Outputs: ../vaccine_buddy/data/gts_data/ta_eval_stage3/schemes/per_ha/<ha_id>.rds, build_log.txt,
#          then schemes_banadir.gpkg (one layer per version) + scheme_summary_banadir.csv
# Usage: Rscript ta_eval_stage3c_build_all.R [workers=4]
args <- commandArgs(TRUE); WORKERS <- if (length(args)) as.integer(args[1]) else 4
SCR <- "scripts/"
source(paste0(SCR, "ta_eval_helpers.R"))
od <- paste0(TA_GD, "ta_eval_stage3/schemes/"); pd <- paste0(od, "per_ha/"); dir.create(pd, recursive = TRUE, showWarnings = FALSE)
logf <- paste0(od, "build_log.txt")
VERSIONS <- list(c("Street-aligned grid 30 m", "grid", 30), c("Street-aligned grid 40 m", "grid", 40), c("Street-aligned grid 60 m", "grid", 60), c("Street-aligned grid 80 m", "grid", 80), c("Street-aligned grid 100 m", "grid", 100),
                 c("North-south grid 30 m", "ngrid", 30), c("North-south grid 40 m", "ngrid", 40), c("North-south grid 60 m", "ngrid", 60), c("North-south grid 80 m", "ngrid", 80), c("North-south grid 100 m", "ngrid", 100),
                 c("Street / cross-street areas", "block", NA),
                 c("Building clusters ~5 bld", "cluster", 5), c("Building clusters ~12 bld", "cluster", 12), c("Building clusters ~20 bld", "cluster", 20), c("Building clusters ~35 bld", "cluster", 35))
VNAMES <- vapply(VERSIONS, `[`, "", 1)
# saved results from the earlier version set: street-aligned grids were called "Square grid"; brick and street-stretch versions are dropped
upgrade <- function(r) { names(r$res) <- sub("^Square grid", "Street-aligned grid", names(r$res))
  r$res <- lapply(r$res, function(x) { x$version <- sub("^Square grid", "Street-aligned grid", x$version); x }); r$res <- r$res[intersect(names(r$res), VNAMES)]; r }

HA <- st_read(paste0(TA_GD, "derived_v9/banadir_targeted_grid_revised_v9.gpkg"), layer = "health_areas", quiet = TRUE) %>% st_make_valid() %>% st_transform(TA_UTM)
dens <- readRDS("../vaccine_buddy/data/gts_data/ta_eval_stage3/ha_density.rds")
HA$nbld <- dens$buildings[match(HA$ha_id, dens$ha_id)]; HA$nbld[is.na(HA$nbld)] <- 0
complete <- function(h) { f <- paste0(pd, h, ".rds"); if (!file.exists(f)) return(FALSE); r <- upgrade(readRDS(f)); r$nbld == 0 || all(VNAMES %in% names(r$res)) }
todo <- HA$ha_id[order(-HA$nbld)]; todo <- todo[!vapply(todo, complete, TRUE)]
if (nzchar(Sys.getenv("TA_TEST_N"))) { todo <- tail(todo, as.integer(Sys.getenv("TA_TEST_N"))); COMBINE <- FALSE } else COMBINE <- TRUE   # test: smallest N only, no combine
cat(format(Sys.time(), "%H:%M:%S"), "start:", length(todo), "of", nrow(HA), "health areas to build,", WORKERS, "workers\n", file = logf, append = TRUE)
msg(length(todo), "of", nrow(HA), "health areas to build with", WORKERS, "workers; log:", logf)

work <- function(hid) {
  source(paste0(SCR, "ta_eval_helpers.R")); source(paste0(SCR, "ta_eval_schemes.R"))
  set.seed(20261217)
  t0 <- Sys.time(); h <- HA[HA$ha_id == hid, ]; hp <- st_geometry(h)[1]
  lg <- function(...) cat(format(Sys.time(), "%H:%M:%S"), h$ha_name, "-", ..., "\n", file = logf, append = TRUE)
  b <- tryCatch(ha_buildings(hp), error = function(e) { lg("ERROR reading buildings:", conditionMessage(e)); NULL })
  if (is.null(b)) return(NA)   # not saved: retried on the next run
  if (!nrow(b)) { saveRDS(list(ha_id = hid, nbld = 0, res = list()), paste0(pd, hid, ".rds")); lg("no buildings"); return(hid) }
  S <- settlements(b, hp); f <- paste0(pd, hid, ".rds")
  res <- if (file.exists(f)) upgrade(readRDS(f))$res else list()   # keep versions already built
  for (v in VERSIONS) {
    if (!is.null(res[[v[1]]])) next
    x <- NULL
    for (try in 1:2) {   # one retry after freeing memory (errors seen so far were out-of-memory)
      x <- tryCatch(build_scheme(S, hp, v[2], as.numeric(v[3]), SEGS), error = function(e) { lg("ERROR", v[1], "(try", try, "):", conditionMessage(e)); NULL })
      if (!is.null(x)) break; gc(); Sys.sleep(20)
    }
    if (!is.null(x)) { x$version <- v[1]; x$ha_id <- hid; x$dist_id <- h$dist_id; res[[v[1]]] <- x }
  }
  if (length(res) < length(VERSIONS)) { lg(sprintf("NOT SAVED: %d of %d versions built; retried on the next run", length(res), length(VERSIONS))); return(NA) }
  saveRDS(list(ha_id = hid, nbld = nrow(b), res = res), paste0(pd, hid, ".rds"))
  lg(sprintf("done: %d buildings, %d versions, %.1f min", nrow(b), length(res), as.numeric(difftime(Sys.time(), t0, units = "mins"))))
  hid
}

if (length(todo)) {
  cl <- parallel::makePSOCKcluster(WORKERS)
  parallel::clusterExport(cl, c("SCR", "HA", "pd", "logf", "VERSIONS", "VNAMES", "upgrade", "work"))
  parallel::clusterEvalQ(cl, { suppressMessages({ library(sf); library(dplyr) }); sf_use_s2(FALSE)
    SEGS <- readRDS(paste0("../vaccine_buddy/data/gts_data/", "ta_eval_stage2/s2_street_segments.rds")); NULL })
  t0 <- Sys.time(); n <- length(todo); done <- 0
  # load-balanced: each worker takes the next health area when free; progress printed as each finishes
  for (hid in parallel::parLapplyLB(cl, todo, work, chunk.size = 1)) NULL
  parallel::stopCluster(cl)
  msg("build finished in", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), "min")
}

# combine: one layer per version, TA ids <ha_id>_<n>
if (!COMBINE) { msg("test mode: skipping combine"); quit(save = "no") }
msg("combining")
fs <- list.files(pd, full.names = TRUE); all <- lapply(lapply(fs, readRDS), upgrade)
gp <- paste0(od, "schemes_banadir.gpkg"); if (file.exists(gp)) file.remove(gp)
summ <- list()
for (v in VERSIONS) {
  parts <- lapply(all, function(r) r$res[[v[1]]]); parts <- parts[!vapply(parts, is.null, TRUE)]
  x <- do.call(rbind, parts); x <- x %>% group_by(ha_id) %>% mutate(ta_id = paste0(ha_id, "_", row_number())) %>% ungroup()
  st_write(x, gp, layer = gsub("[^A-Za-z0-9]+", "_", v[1]), quiet = TRUE)
  missing <- setdiff(HA$ha_id[HA$nbld > 0], unique(x$ha_id))
  summ[[length(summ) + 1]] <- data.frame(version = v[1], target_areas = nrow(x), buildings = sum(x$buildings), median_bld = median(x$buildings),
    median_ha = median(x$area_ha), p90_ha = round(quantile(x$area_ha, .9), 2), has_missing = length(missing))
  msg(sprintf("  %-32s %6d TAs | %d buildings | median %.0f bld | HAs missing %d", v[1], nrow(x), sum(x$buildings), median(x$buildings), length(missing)))
}
write.csv(do.call(rbind, summ), paste0(od, "scheme_summary_banadir.csv"), row.names = FALSE)
msg("done")
