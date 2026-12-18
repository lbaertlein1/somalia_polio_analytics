# Stage 3e: paired comparison, street / cross-street areas vs square grid 60 m, on buildings where the street pattern
# was actually applied (building centre inside a regular OSM block, same rules as block_cells), sample health areas.
# Same building labels (10 m), same rules as stage 3d: 2-point; scaled with beta and c from the stage 3d sample run (60%).
# Paired cluster bootstrap over November team areas (1000 draws): J difference (street minus grid) with 95% CI.
# Outputs: ../vaccine_buddy/data/gts_data/ta_eval_stage3/grading/sample/paired_street_vs_grid60.csv
source("scripts/ta_eval_helpers.R")
source("scripts/ta_eval_schemes.R")
set.seed(20261217); NB <- 1000
sd <- paste0(TA_GD, "ta_eval_stage3/schemes/"); gd <- paste0(TA_GD, "ta_eval_stage3/grading/sample/")
VS <- c(street = "Street / cross-street areas", grid = "Square grid 60 m")
HA <- st_read(paste0(TA_GD, "derived_v9/banadir_targeted_grid_revised_v9.gpkg"), layer = "health_areas", quiet = TRUE) %>% st_make_valid() %>% st_transform(TA_UTM)
segs <- readRDS(paste0(TA_GD, "ta_eval_stage2/s2_street_segments.rds"))
SIDS <- sub("\\.rds$", "", list.files(paste0(sd, "per_ha")))
SIDS <- SIDS[vapply(SIDS, function(h) { r <- readRDS(paste0(sd, "per_ha/", h, ".rds")); r$nbld > 0 && length(r$res) == 12 }, TRUE)]
msg("sample health areas:", length(SIDS))

# regular-block area (where block_cells applies the street pattern) for one settlement outline
pattern_area <- function(ol1, segs_all) {
  zone <- st_buffer(st_geometry(ol1), 50)
  s <- st_geometry(segs_all)[lengths(st_intersects(st_geometry(segs_all), zone)) > 0]
  if (length(s) < 3) return(NULL)
  net <- st_cast(st_line_merge(st_union(s)), "LINESTRING", warn = FALSE)
  blk <- ext(st_polygonize(st_union(net)), "POLYGON"); blk <- blk[lengths(st_intersects(blk, st_geometry(ol1))) > 0]
  if (!length(blk)) return(NULL)
  ok <- vapply(seq_along(blk), function(i) { xy <- st_coordinates(st_minimum_rotated_rectangle(blk[i]))[1:4, 1:2]
    a <- sqrt(sum((xy[2, ] - xy[1, ])^2)); b <- sqrt(sum((xy[3, ] - xy[2, ])^2)); L <- max(a, b); W <- min(a, b)
    as.numeric(st_area(blk[i])) / (L * W) >= 0.75 && W >= 25 && W <= 150 && L <= 400 }, TRUE)
  if (!any(ok)) NULL else st_union(blk[ok])
}
pat_fid <- character(0); geoms <- list(street = list(), grid = list())
for (h in SIDS) {
  hp <- st_geometry(HA[HA$ha_id == h, ])[1]; b <- ha_buildings(hp); S <- settlements(b, hp)
  sg <- segs[lengths(st_intersects(st_geometry(segs), st_buffer(st_as_sfc(st_bbox(hp)), 200))) > 0, ]
  for (k in which(S$ol$n > SMALL_SET)) {
    pa <- pattern_area(S$ol[k, ], sg); if (is.null(pa)) next
    bk <- S$b[S$b$set == k, ]; cen <- st_as_sf(data.frame(x = bk$cx, y = bk$cy), coords = c("x", "y"), crs = TA_UTM)
    pat_fid <- c(pat_fid, as.character(bk$fid[lengths(st_intersects(cen, pa)) > 0]))
  }
  r <- readRDS(paste0(sd, "per_ha/", h, ".rds")); for (k in names(VS)) geoms[[k]][[h]] <- st_geometry(r$res[[VS[k]]])
  msg(sprintf("  %-32s buildings %5d | street-pattern %5d", HA$ha_name[HA$ha_id == h], nrow(b), sum(as.character(b$fid) %in% pat_fid)))
}

lab <- readRDS(paste0(TA_GD, "building_labels_nov2026/building_labels.rds")) %>% filter(ha_id %in% SIDS)
xy <- sf_project("EPSG:4326", paste0("EPSG:", TA_UTM), cbind(lab$lon, lab$lat)); cen <- st_as_sf(data.frame(x = xy[, 1], y = xy[, 2]), coords = c("x", "y"), crs = TA_UTM)
lab$pattern <- lab$fid %in% pat_fid; lab$clus <- ifelse(is.na(lab$ta_id), paste0("none_", lab$ha_id), lab$ta_id); missed <- !lab$visited
msg("labelled buildings:", nrow(lab), "| street-pattern:", sum(lab$pattern), sprintf("(%.0f%%)", 100 * mean(lab$pattern)))
P <- st_coordinates(load_vb(pieces = FALSE)$pts); ps <- st_as_sf(data.frame(x = P[, 1], y = P[, 2]), coords = c("x", "y"), crs = TA_UTM)

m <- read.csv(paste0(gd, "grade_main.csv"), check.names = FALSE); beta <- read.csv(paste0(gd, "scaled_rule_beta.csv"))
B60 <- beta$beta[beta$adequacy_threshold == "60%"]
flags <- list()
for (k in names(VS)) {
  x <- do.call(c, geoms[[k]]); pts <- tabulate(unlist(st_intersects(ps, x)), nbins = length(x))
  bi <- vapply(st_intersects(cen, x), function(z) if (length(z)) z[1] else NA_integer_, 1L); nb <- tabulate(bi[!is.na(bi)], nbins = length(x))
  cc <- m$c_scaled[m$version == VS[k] & m$rule == "scaled (adequacy 60%)" & m$labels == "10 m"]
  flags[[k]] <- list(`2-point` = (pts < 2)[bi], `scaled (adequacy 60%)` = (log1p(pts) - B60 * log(pmax(nb, 1)) < log(cc))[bi])
  msg(" ", VS[k], ": target areas", length(x), "| c =", cc)
}
J <- function(f, m) mean(f[m]) + mean(!f[!m]) - 1
out <- list()
for (sub in c("street-pattern buildings", "all sample buildings")) {
  i <- if (sub == "street-pattern buildings") lab$pattern else rep(TRUE, nrow(lab))
  for (rule in names(flags$street)) {
    fs <- flags$street[[rule]]; fg <- flags$grid[[rule]]; ok <- i & !is.na(fs) & !is.na(fg)
    cl <- split(which(ok), lab$clus[ok]); n <- length(cl)
    est <- c(J(fs[ok], missed[ok]), J(fg[ok], missed[ok]))
    bs <- t(replicate(NB, { w <- unlist(cl[sample.int(n, replace = TRUE)], use.names = FALSE); c(J(fs[w], missed[w]), J(fg[w], missed[w])) }))
    d <- bs[, 1] - bs[, 2]
    out[[length(out) + 1]] <- data.frame(buildings = sub, rule = rule, n_buildings = sum(ok), n_clusters = n,
      Se_street = round(mean(fs[ok & missed]), 3), Sp_street = round(mean(!fs[ok & !missed]), 3), J_street = round(est[1], 3),
      Se_grid60 = round(mean(fg[ok & missed]), 3), Sp_grid60 = round(mean(!fg[ok & !missed]), 3), J_grid60 = round(est[2], 3),
      J_diff = round(est[1] - est[2], 3), J_diff_lo = round(quantile(d, .025), 3), J_diff_hi = round(quantile(d, .975), 3))
  }
}
res <- do.call(rbind, out); write.csv(res, paste0(gd, "paired_street_vs_grid60.csv"), row.names = FALSE); print(res, row.names = FALSE)
msg("done")
