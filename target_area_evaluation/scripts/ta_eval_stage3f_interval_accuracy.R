# Stage 3f: (1) reported GPS accuracy of the valid points, (2) thinning test: what if devices recorded every 4 or 6 minutes,
# (3) GPS error simulation using each point's own reported accuracy (replaces the stationary-scatter simulation in the report).
# ASSUMPTIONS: reported accuracy = radius holding 68% of error (device definition not confirmed); 0 m (whole-metre rounding) treated as 1 m;
# scenario "x3" uses three times the reported value (at least 3 m), in case the devices are optimistic.
# Building labels stay as made from the full 2-minute tracks. Usage: Rscript ta_eval_stage3f_interval_accuracy.R <part 1|2|3>
source("scripts/ta_eval_helpers.R")
part <- as.integer(commandArgs(TRUE)[1]); GR <- paste0(TA_GD, "ta_eval_stage3/grading/"); NREP <- 5
VERS <- list("November target areas", c("Street-aligned grid 30 m", "Street-aligned grid 60 m"), "Street-aligned grid 40 m")[[part]]
lab <- readRDS(paste0(TA_GD, "building_labels_nov2026/building_labels.rds")); m <- !lab$visited
G <- readRDS(paste0(GR, "grade_cells.rds")); g <- load_vb(pieces = FALSE)$g; acc <- as.numeric(g$Accuracy); stopifnot(!anyNA(acc))
if (part == 1) { q <- quantile(acc, c(.5, .75, .9, .95, .99, 1)); print(q); cat("share 0:", mean(acc == 0), " <=3:", mean(acc <= 3), " >10:", mean(acc > 10), " >20:", mean(acc > 20), " n", length(acc), "\n")
  write.csv(data.frame(stat = names(q), m = q), paste0(GR, "reported_accuracy.csv"), row.names = FALSE) }
g <- g %>% group_by(IMEI) %>% mutate(k = row_number()) %>% ungroup()
grade <- function(cnt, bi, thr) { f <- (cnt < thr)[bi]; ok <- !is.na(f); c(found = mean(f[ok & m]), wrong = mean(f[ok & !m])) }
thin <- list(); jit <- list(); sig <- function(r) r / sqrt(-2 * log(1 - .68))   # per-axis SD giving 68% within r
for (v in VERS) {
  x <- if (grepl("Nov", v)) st_transform(st_make_valid(suppressWarnings(st_read(TA_V9, quiet = TRUE))), TA_UTM) else st_read(paste0(TA_GD, "ta_eval_stage3/schemes/schemes_banadir.gpkg"), layer = gsub("[^A-Za-z0-9]+", "_", v), quiet = TRUE)
  x <- st_geometry(x); bi <- G$V[[v]]$bi; bl <- pmax(G$V[[v]]$cells$buildings, 1); rc <- G$RC[[v]][["scaled (adequacy 60%)"]]; N <- length(x)
  hits <- function(px, py) st_intersects(st_as_sf(data.frame(x = px, y = py), coords = c("x", "y"), crs = TA_UTM), x)
  h <- hits(g$x, g$y); pid <- rep(seq_along(h), lengths(h)); cid <- unlist(h)
  stopifnot(all(tabulate(cid, N) == G$V[[v]]$cells$points))   # must reproduce the graded counts
  for (st in 1:3) for (o in seq_len(st) - 1) { cnt <- tabulate(cid[g$k[pid] %% st == o], N); for (t in 1:5) thin[[length(thin) + 1]] <- data.frame(version = v, minutes = 2 * st, offset = o, points = t, t(grade(cnt, bi, t)), marked = sum(cnt < t & G$V[[v]]$cells$buildings > 0)) }
  for (sc in c("reported", "x3")) { rad <- if (sc == "reported") pmax(acc, 1) else pmax(3 * acc, 3)
    for (r in seq_len(NREP)) { set.seed(100 * r); s <- sig(rad); h <- hits(g$x + rnorm(nrow(g), 0, s), g$y + rnorm(nrow(g), 0, s)); cnt <- tabulate(unlist(h), N)
      for (t in 1:5) jit[[length(jit) + 1]] <- data.frame(version = v, scenario = sc, rep = r, rule = as.character(t), t(grade(cnt, bi, t)))
      jit[[length(jit) + 1]] <- data.frame(version = v, scenario = sc, rep = r, rule = "scaled", t(grade(cnt, bi, pmax(rc[["c"]] * bl^rc[["beta"]] - 1, 1e-9)))) }
    msg(v, sc, "done") }
  rm(x); gc()
}
write.csv(bind_rows(thin), paste0(GR, "interval_thinning_", part, ".csv"), row.names = FALSE); write.csv(bind_rows(jit), paste0(GR, "jitter_reported_", part, ".csv"), row.names = FALSE)
print(bind_rows(thin) %>% group_by(version, minutes, points) %>% summarise(found = round(100 * mean(found), 1), wrong = round(100 * mean(wrong), 1), marked = round(mean(marked)), .groups = "drop") %>% mutate(gap = found - wrong) %>% as.data.frame())
print(bind_rows(jit) %>% group_by(version, scenario, rule) %>% summarise(f = round(100 * mean(found), 1), w = round(100 * mean(wrong), 1), gap = f - w, spread = round(100 * diff(range(found - wrong)), 2), .groups = "drop") %>% as.data.frame())
