# Stage 3i: geographic coverage (% of target areas visited) and population coverage (% of population in visited target areas) by design and rule,
# plus the 2 x 2 of buildings by area classification. All Banadir, all campaign + mop-up days.
# ASSUMPTION: each November target area's raster_u5 (children under five) is shared equally among its mapped buildings, then summed into each design's areas.
# Areas with no mapped buildings are left out of every design.
source("scripts/ta_eval_helpers.R")
GR <- paste0(TA_GD, "ta_eval_stage3/grading/"); lab <- readRDS(paste0(TA_GD, "building_labels_nov2026/building_labels.rds")); G <- readRDS(paste0(GR, "grade_cells.rds")); vis <- lab$visited
nov <- st_drop_geometry(suppressWarnings(st_read(TA_V9, quiet = TRUE))); N <- G$V[["November target areas"]]; stopifnot(nrow(nov) == nrow(N$cells), all(lab$tgt_id == nov$tgt_id[N$bi], na.rm = TRUE))
nb <- tabulate(N$bi, nrow(nov)); p1 <- function(col) { z <- nov[[col]][N$bi] / nb[N$bi]; z[is.na(z)] <- 0; z }
u5 <- p1("raster_u5"); ep <- p1("est_pop")
cat("u5 total", sum(nov$raster_u5), "in areas without buildings", sum(nov$raster_u5[nb == 0]), "| est_pop total", sum(nov$est_pop), "\n")
v0 <- N$cells$points >= 2; cat("November, own figures, all", nrow(nov), "areas: geographic", 100 * mean(v0), "population u5", 100 * sum(nov$raster_u5[v0]) / sum(nov$raster_u5), "est_pop", 100 * sum(nov$est_pop[v0]) / sum(nov$est_pop), "\n")
cat("buildings visited", 100 * mean(vis), "| population (u5) at visited buildings", 100 * sum(u5[vis]) / sum(u5), "| 15 m:", 100 * sum(u5[lab$v15]) / sum(u5), "20 m:", 100 * sum(u5[lab$v20]) / sum(u5), "\n")
out <- list(); for (v in names(G$V)) { V <- G$V[[v]]; b <- V$cells$buildings; n <- length(b); rc <- G$RC[[v]][["scaled (adequacy 60%)"]]; ok <- !is.na(V$bi)
  R <- c(as.list(setNames(1:5, 1:5)), list(scaled = pmax(rc[["c"]] * pmax(b, 1)^rc[["beta"]] - 1, 1e-9)), if (grepl("Nov", v)) list("25" = 25))
  for (r in names(R)) { av <- V$cells$points >= R[[r]]; k <- av[V$bi[ok]]; w <- vis[ok]; P <- function(z) 100 * sum(z[ok][k]) / sum(z[ok])
    out[[length(out) + 1]] <- data.frame(design = v, rule = r, areas = sum(b > 0), geo_cov = 100 * mean(av[b > 0]), pop_cov = P(u5), pop_cov_estpop = P(ep),
      in_visited_bld_visited = 100 * mean(w[k]), in_visited_bld_missed = 100 * mean(!w[k]), in_notvisited_bld_visited = 100 * mean(w[!k]), in_notvisited_bld_missed = 100 * mean(!w[!k]), n_vis_vis = sum(k & w), n_vis_mis = sum(k & !w), n_not_vis = sum(!k & w), n_not_mis = sum(!k & !w)) } }
o <- bind_rows(out); write.csv(o, paste0(GR, "coverage_indicators.csv"), row.names = FALSE); options(width = 200)
print(o %>% mutate(across(geo_cov:in_notvisited_bld_missed, ~round(., 1))), row.names = FALSE)
