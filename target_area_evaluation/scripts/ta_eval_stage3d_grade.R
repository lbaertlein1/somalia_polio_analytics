# Stage 3d: grade every target-area version against the building labels.
# Unit: building. Reference standard: building label (visited = within 10 m of device data; 15 m / 20 m as sensitivity analyses).
# Index test: the status of the target area the building's centre falls in.
#   "Positive" = building NOT visited (missed); test positive = its target area is classed NOT visited.
#   Se  = P(target area not visited | building missed)      Sp  = P(target area visited | building visited)
#   PPV = P(building missed | target area not visited)       NPV = P(building visited | target area visited)
# Rules: (1) Fixed rules: visited if >= 1, 2 (November rule), 3, 4 or 5 valid device points in the target area.
#        (3) Linear scaled rule: visited if (points + 1) >= c * buildings (beta fixed at 1; c chosen to maximise J).
#        (2) Power-law scaled rule: visited if (points + 1) >= c * buildings^beta. beta from a logistic model on the November
#            target areas (adequately covered = share of buildings visited >= threshold); c chosen per version to
#            maximise Youden's J. PROVISIONAL: adequacy thresholds 50/60/70% shown side by side -- not yet chosen.
# CIs: cluster bootstrap over November team areas (200 replicates). GPS jitter: 20 replicates, each device point
# moved by a random distance (log-normal fitted to the stationary scatter p50 2.6 m / p90 15.4 m; ASSUMED shape)
# in a random direction. Burden: target areas, size, share of buildings in target areas classed not visited.
# Test mode: TA_TEST_HA=<health area name> (schemes read from per_ha/). Outputs: ../vaccine_buddy/data/gts_data/ta_eval_stage3/grading/
source("scripts/ta_eval_helpers.R")
suppressMessages(library(ggplot2))
set.seed(20261217)
NBOOT <- 200; NJIT <- 20; THR <- c(0.5, 0.6, 0.7)
od <- paste0(TA_GD, "ta_eval_stage3/grading/"); sd <- paste0(TA_GD, "ta_eval_stage3/schemes/")
VERS <- c("November target areas", "Street-aligned grid 30 m", "Street-aligned grid 40 m", "Street-aligned grid 60 m", "Street-aligned grid 80 m", "Street-aligned grid 100 m",
          "North-south grid 30 m", "North-south grid 40 m", "North-south grid 60 m", "North-south grid 80 m", "North-south grid 100 m", "Street / cross-street areas",
          "Building clusters ~5 bld", "Building clusters ~12 bld", "Building clusters ~20 bld", "Building clusters ~35 bld")
layer_of <- function(v) gsub("[^A-Za-z0-9]+", "_", v)

# ---- buildings ----
lab <- readRDS(paste0(TA_GD, "building_labels_nov2026/building_labels.rds"))
HA <- st_read(paste0(TA_GD, "derived_v9/banadir_targeted_grid_revised_v9.gpkg"), layer = "health_areas", quiet = TRUE)
# sample mode: TA_SAMPLE=1 grades only the health areas already built (per_ha/ files with all versions)
TEST <- Sys.getenv("TA_TEST_HA"); SAMPLE <- nzchar(Sys.getenv("TA_SAMPLE")); SIDS <- NULL
if (nzchar(TEST)) SIDS <- HA$ha_id[HA$ha_name == TEST]
if (SAMPLE) { SIDS <- sub("\\.rds$", "", list.files(paste0(sd, "per_ha"))); SIDS <- SIDS[vapply(SIDS, function(h) { r <- readRDS(paste0(sd, "per_ha/", h, ".rds")); r$nbld > 0 && all(setdiff(VERS, "November target areas") %in% sub("^Square grid", "Street-aligned grid", names(r$res))) }, TRUE)]
  NJIT <- as.integer(Sys.getenv("TA_NJIT", "5")) }
if (!is.null(SIDS)) { lab <- lab %>% filter(ha_id %in% SIDS); od <- paste0(od, if (SAMPLE) "sample/" else paste0("test_", layer_of(TEST), "/"))
  if (nzchar(TEST)) { NBOOT <- 50; NJIT <- 3 }; msg(if (SAMPLE) "SAMPLE MODE:" else "TEST MODE:", length(SIDS), "health areas:", paste(HA$ha_name[HA$ha_id %in% SIDS], collapse = ", ")) }
dir.create(od, recursive = TRUE, showWarnings = FALSE)
xy <- sf_project("EPSG:4326", paste0("EPSG:", TA_UTM), cbind(lab$lon, lab$lat)); lab$x <- xy[, 1]; lab$y <- xy[, 2]
cen <- st_as_sf(lab[, c("x", "y")], coords = c("x", "y"), crs = TA_UTM)
dens <- readRDS("../vaccine_buddy/data/gts_data/ta_eval_stage3/ha_density.rds")
lab$dband <- as.character(cut(dens$b_per_ha[match(lab$ha_id, dens$ha_id)], c(0, 10, 25, 40, Inf), right = FALSE,
                              labels = c("<10 buildings/ha", "10-24", "25-39", "40+")))
lab$dband[is.na(lab$dband)] <- "outside health areas"; lab$district[is.na(lab$district)] <- "outside health areas"
lab$clus <- ifelse(is.na(lab$ta_id), paste0("none_", lab$ha_id), lab$ta_id)   # bootstrap cluster = November team area
msg("buildings:", nrow(lab), "| missed at 10 m:", sum(!lab$visited), "| bootstrap clusters:", length(unique(lab$clus)))

# ---- device points ----
box <- if (nzchar(TEST)) { bb <- st_bbox(cen); c(bb[1] - 300, bb[2] - 300, bb[3] + 300, bb[4] + 300) } else NULL
VB <- load_vb(box, pieces = FALSE); P <- st_coordinates(VB$pts); rm(VB); gc()

# ---- target-area versions: building -> target area, points per target area ----
read_version <- function(v) {
  if (v == "November target areas") { x <- st_read(TA_V9, quiet = TRUE) %>% st_make_valid() %>% st_transform(TA_UTM)
    if (!is.null(SIDS)) x <- x[x$ha_name %in% HA$ha_name[HA$ha_id %in% SIDS], ]; return(x %>% select(geometry)) }
  if (!is.null(SIDS)) return(do.call(rbind, lapply(SIDS, function(h) { r <- readRDS(paste0(sd, "per_ha/", h, ".rds")); names(r$res) <- sub("^Square grid", "Street-aligned grid", names(r$res)); r$res[[v]] %>% select(geometry) })))
  st_sf(geometry = st_geometry(st_read(paste0(sd, "schemes_banadir.gpkg"), layer = layer_of(v), quiet = TRUE)))
}
count_pts <- function(cells, pxy) {
  ps <- st_as_sf(data.frame(x = pxy[, 1], y = pxy[, 2]), coords = c("x", "y"), crs = TA_UTM)
  tabulate(unlist(st_intersects(ps, cells)), nbins = nrow(cells))
}
V <- list()
for (v in VERS) {
  t0 <- Sys.time(); x <- read_version(v)
  bi <- vapply(st_intersects(cen, x), function(k) if (length(k)) k[1] else NA_integer_, 1L)
  x$buildings <- tabulate(bi[!is.na(bi)], nbins = nrow(x)); x$points <- count_pts(x, P); x$area_ha <- as.numeric(st_area(x)) / 1e4
  V[[v]] <- list(cells = st_drop_geometry(x), bi = bi); nx <- nrow(x); rm(x); invisible(gc())
  msg(sprintf("  %-32s %6d target areas | buildings not in any: %d | %.0f s", v, nx,sum(is.na(bi)), as.numeric(difftime(Sys.time(), t0, units = "secs"))))
}

# ---- metrics ----
metr <- function(tp, fp, fn, tn) {
  n <- tp + fp + fn + tn; se <- tp / (tp + fn); sp <- tn / (tn + fp); po <- (tp + tn) / n
  pe <- ((tp + fp) * (tp + fn) + (fn + tn) * (fp + tn)) / n^2
  c(Se = se, Sp = sp, PPV = tp / (tp + fp), NPV = tn / (tn + fn), J = se + sp - 1, kappa = (po - pe) / (1 - pe))
}
# 2x2 counts per bootstrap cluster for a building-level flag vector (TRUE = target area classed not visited)
cell_counts <- function(flag, missed, clus) {
  ok <- !is.na(flag); f <- flag[ok]; m <- missed[ok]; cl <- factor(clus[ok])
  cbind(tp = tapply(f & m, cl, sum), fp = tapply(f & !m, cl, sum), fn = tapply(!f & m, cl, sum), tn = tapply(!f & !m, cl, sum))
}
grade <- function(flag, missed, clus, boot = NBOOT) {
  cc <- cell_counts(flag, missed, clus); cc[is.na(cc)] <- 0; est <- metr(sum(cc[, 1]), sum(cc[, 2]), sum(cc[, 3]), sum(cc[, 4]))
  if (boot > 0) {
    bs <- t(replicate(boot, { s <- colSums(cc[sample.int(nrow(cc), replace = TRUE), , drop = FALSE]); metr(s[1], s[2], s[3], s[4]) }))
    ci <- apply(bs, 2, quantile, c(.025, .975), na.rm = TRUE)
    c(est, setNames(ci[1, ], paste0(names(est), "_lo")), setNames(ci[2, ], paste0(names(est), "_hi")))
  } else est
}
burden <- function(cells, flagc) {
  k <- cells$buildings > 0
  c(target_areas = sum(k), median_bld = median(cells$buildings[k]), median_ha = median(cells$area_ha[k]),
    ta_not_visited = sum(flagc[k]), pct_bld_in_not_visited = 100 * sum(cells$buildings[k & flagc]) / sum(cells$buildings[k]))
}
lbl <- list(`10 m` = !lab$visited, `15 m` = !lab$v15, `20 m` = !lab$v20)

# ---- scaled rule: beta from the November target areas ----
nv <- V[["November target areas"]]; nc <- nv$cells; nc$vis <- tabulate(nv$bi[!is.na(nv$bi) & lab$visited], nbins = nrow(nc))
nc <- nc[nc$buildings >= 5, ]
BETA <- sapply(THR, function(t) { m <- glm(I(vis / buildings >= t) ~ log1p(points) + log(buildings), family = binomial, data = nc)
  unname(-coef(m)[3] / coef(m)[2]) })
names(BETA) <- paste0(100 * THR, "%")
write.csv(data.frame(adequacy_threshold = names(BETA), beta = round(BETA, 3), n_target_areas = nrow(nc)), paste0(od, "scaled_rule_beta.csv"), row.names = FALSE)
msg("scaled rule beta (PROVISIONAL thresholds):", paste(names(BETA), round(BETA, 2), collapse = " | "))
best_c <- function(cells, bi, beta, missed) {   # c maximising J at 10 m
  s <- log1p(cells$points) - beta * log(pmax(cells$buildings, 1)); cand <- sort(unique(quantile(s[cells$buildings > 0], seq(0.01, 0.99, by = 0.01))))
  j <- vapply(cand, function(cc) { f <- (s < cc)[bi]; ok <- !is.na(f); m <- missed[ok]; f <- f[ok]
    mean(f[m]) + mean(!f[!m]) - 1 }, 1)
  cand[which.max(j)]
}

# ---- main grading ----
FIXED <- c(">=1 point", ">=2 points (November rule)", ">=3 points", ">=4 points", ">=5 points")
LINEAR <- "linear scaled (points per building)"
rows <- list(); dist_rows <- list(); dens_rows <- list(); RC <- list()
for (v in VERS) {
  cells <- V[[v]]$cells; bi <- V[[v]]$bi
  rules <- setNames(lapply(1:5, function(n) cells$points < n), FIXED)
  for (k in seq_along(THR)) { lc <- best_c(cells, bi, BETA[k], lbl[["10 m"]])
    rules[[sprintf("scaled (adequacy %s)", names(BETA)[k])]] <- structure(log1p(cells$points) - BETA[k] * log(pmax(cells$buildings, 1)) < lc, c = exp(lc), beta = BETA[k]) }
  lc <- best_c(cells, bi, 1, lbl[["10 m"]])   # simple linear scaling: (points + 1) >= c * buildings
  rules[[LINEAR]] <- structure(log1p(cells$points) - log(pmax(cells$buildings, 1)) < lc, c = exp(lc), beta = 1)
  RC[[v]] <- lapply(rules, function(r) c(c = unname(attr(r, "c")), beta = unname(attr(r, "beta"))))
  for (rn in names(rules)) {
    fc <- as.vector(rules[[rn]]); fb <- fc[bi]
    for (ln in names(lbl)) {
      g <- grade(fb, lbl[[ln]], lab$clus, boot = if (ln == "10 m") NBOOT else 0)
      rows[[length(rows) + 1]] <- data.frame(version = v, rule = rn, labels = ln, c_scaled = if (is.null(attr(rules[[rn]], "c"))) NA else round(attr(rules[[rn]], "c"), 3),
        t(round(g, 4)), t(round(burden(cells, fc), 2)), buildings_not_in_any_ta = sum(is.na(bi)), check.names = FALSE)
    }
    for (d in sort(unique(lab$district))) { i <- lab$district == d; dist_rows[[length(dist_rows) + 1]] <- data.frame(version = v, rule = rn, district = d, buildings = sum(i), t(round(grade(fb[i], lbl[["10 m"]][i], lab$clus[i], 0), 4))) }
    for (d in sort(unique(lab$dband))) { i <- lab$dband == d; dens_rows[[length(dens_rows) + 1]] <- data.frame(version = v, rule = rn, density_band = d, buildings = sum(i), t(round(grade(fb[i], lbl[["10 m"]][i], lab$clus[i], 0), 4))) }
  }
  msg("graded:", v)
}
main <- bind_rows(rows); write.csv(main, paste0(od, "grade_main.csv"), row.names = FALSE)
write.csv(bind_rows(dist_rows), paste0(od, "grade_by_district.csv"), row.names = FALSE)
write.csv(bind_rows(dens_rows), paste0(od, "grade_by_density.csv"), row.names = FALSE)
print(main %>% filter(labels == "10 m") %>% select(version, rule, J) %>% tidyr::pivot_wider(names_from = rule, values_from = J) %>% as.data.frame(), row.names = FALSE)
saveRDS(list(V = lapply(V, function(z) z[c("cells", "bi")]), RC = RC), paste0(od, "grade_cells.rds"))

# ---- GPS jitter (all rules, 10 m labels; scaled-rule c held at its unjittered value) ----
mu <- log(2.57); sg <- (log(15.4) - log(2.57)) / qnorm(0.9)
jit <- list()
for (v in VERS) {   # one version's geometry in memory at a time; the same jittered points (seeded per replicate) for every version
  x <- st_sf(geometry = st_geometry(read_version(v))); nb <- pmax(V[[v]]$cells$buildings, 1); t0 <- Sys.time()
  for (r in seq_len(NJIT)) {
    set.seed(5000 + r); rr <- exp(rnorm(nrow(P), mu, sg)); th <- runif(nrow(P), 0, 2 * pi); PJ <- cbind(P[, 1] + rr * cos(th), P[, 2] + rr * sin(th))
    gpts <- count_pts(x, PJ)
    for (rn in names(RC[[v]])) { p <- RC[[v]][[rn]]
      fc <- if (rn %in% FIXED) gpts < match(rn, FIXED) else (gpts + 1) < p[["c"]] * nb^p[["beta"]]
      jit[[length(jit) + 1]] <- data.frame(rep = r, version = v, rule = rn, t(grade(fc[V[[v]]$bi], lbl[["10 m"]], lab$clus, 0))) }
  }
  rm(x); gc(); msg(sprintf("  jitter done: %s (%d replicates, %.1f min)", v, NJIT, as.numeric(difftime(Sys.time(), t0, units = "mins"))))
}
jit <- bind_rows(jit); write.csv(jit, paste0(od, "grade_jitter_reps.csv"), row.names = FALSE)
js <- jit %>% group_by(version, rule) %>% summarise(across(c(Se, Sp, J, kappa), list(mean = mean, min = min, max = max)), .groups = "drop")
write.csv(js, paste0(od, "grade_jitter_summary.csv"), row.names = FALSE)

# ---- figure: Youden's J vs number of target areas ----
fd <- main %>% filter(labels == "10 m", rule %in% c(">=2 points (November rule)", "scaled (adequacy 60%)", LINEAR)) %>%
  mutate(family = case_when(grepl("^Street-aligned", version) ~ "Street-aligned grid", grepl("^North-south", version) ~ "North-south grid", grepl("^Building clusters", version) ~ "Building clusters",
                            grepl("^Street /", version) ~ "Street / cross-street", TRUE ~ "November target areas"))
g <- ggplot(fd, aes(target_areas, J, colour = family)) + geom_errorbar(aes(ymin = J_lo, ymax = J_hi), width = 0, alpha = .6) + geom_point(size = 2.5) +
  facet_wrap(~ rule) + scale_x_log10(labels = scales::comma) +
  scale_colour_manual(values = c("November target areas" = "#222222", "Street-aligned grid" = "#2a78b5", "North-south grid" = "#7a4fb5", "Street / cross-street" = "#d1495b", "Building clusters" = "#e08a1e")) +
  labs(x = "Number of target areas (log scale)", y = "Youden's J (95% CI)", colour = NULL,
       title = "Target-area versions: discrimination of missed buildings vs number of target areas",
       subtitle = "Building labels at 10 m; scaled rule shown at the provisional 60% adequacy threshold") + theme_minimal(base_size = 12) + theme(legend.position = "bottom")
ggsave(paste0(od, "grade_J_vs_target_areas.png"), g, width = 10, height = 5.5, dpi = 150)
msg("done")
