# Stage 3h (trial): join neighbouring not-visited target areas into blocks and compare designs on how well the blocks serve return visits.
# Usage: Rscript ta_eval_stage3h_blocks.R <district> <group 1|2|3|4>
# Joined = shared border of about 5 m or more (cells grown by 1 m, so hairline gaps do not matter); corner contact alone does not join.
# Filled = a visited area is added when at least 75% of its border with neighbours is with not-visited areas (one pass). ASSUMPTIONS: 5 m, 75%.
# Block size = all mapped buildings in the block (what a planner can see), not the number missed.
source("scripts/ta_eval_helpers.R"); suppressMessages(library(igraph))
a <- commandArgs(TRUE); D <- a[1]; OUT <- paste0(TA_GD, "ta_eval_stage3/blocks/")
VS <- list(c("November target areas", "Street-aligned grid 60 m", "Street-aligned grid 80 m", "Street-aligned grid 100 m", "Street / cross-street areas"),
           c("Street-aligned grid 40 m", "Building clusters ~12 bld"),
           "Street-aligned grid 30 m", c("North-south grid 40 m", "Building clusters ~5 bld"))[[as.integer(a[2])]]
lab <- readRDS(paste0(TA_GD, "building_labels_nov2026/building_labels.rds")); m <- !lab$visited; inD <- lab$district %in% D
G <- readRDS(paste0(TA_GD, "ta_eval_stage3/grading/grade_cells.rds")); res <- list(); keep <- list()
for (v in VS) { V <- G$V[[v]]; rc <- G$RC[[v]][["scaled (adequacy 60%)"]]
  x <- if (grepl("Nov", v)) st_transform(st_make_valid(suppressWarnings(st_read(TA_V9, quiet = TRUE))), TA_UTM) else st_read(paste0(TA_GD, "ta_eval_stage3/schemes/schemes_banadir.gpkg"), layer = sub("_+$", "", gsub("[^A-Za-z0-9]+", "_", v)), quiet = TRUE)
  x <- st_geometry(x); stopifnot(length(x) == nrow(V$cells))
  b <- which(inD & !is.na(V$bi)); id <- sort(unique(V$bi[b])); x <- x[id]; k <- match(V$bi[b], id); n <- length(id)
  mis <- tabulate(k[m[b]], n); vis <- tabulate(k[!m[b]], n); bld <- mis + vis; pts <- V$cells$points[id]; ha <- as.numeric(st_area(x)) / 1e4
  cat(v, "cells", n, "| cells also holding other-district buildings:", sum(bld != V$cells$buildings[id]), "\n")
  g1 <- st_buffer(x, 1, nQuadSegs = 1); nb <- st_intersects(g1); i <- rep(seq_along(nb), lengths(nb)); j <- unlist(nb); o <- i < j; i <- i[o]; j <- j[o]
  ar <- unlist(lapply(split(seq_along(i), ceiling(seq_along(i) / 5000)), function(q) as.numeric(st_area(suppressMessages(st_sfc(mapply(function(p, r) st_intersection(p, r), g1[i[q]], g1[j[q]], SIMPLIFY = FALSE), crs = TA_UTM))))))
  e <- ar >= 10; i <- i[e]; j <- j[e]; w <- ar[e] / 2; tot <- tabulate(c(i, j), n) * 0; tw <- tapply(c(w, w), c(i, j), sum); tot[as.integer(names(tw))] <- tw
  msg(v, "neighbour pairs", length(i))
  M <- sum(m & inD); W <- sum(!m & inD)
  rules <- c(list("1" = 1, "2" = 2, "3" = 3, "5" = 5, scaled = pmax(rc[["c"]] * pmax(bld, 1)^rc[["beta"]] - 1, 1e-9)), if (grepl("Nov", v)) list("25" = 25))
  for (r in names(rules)) { nv0 <- pts < rules[[r]]
    for (fl in c(FALSE, TRUE)) { nv <- nv0
      if (fl) { s <- numeric(n); t1 <- tapply(c(w * nv0[j], w * nv0[i]), c(i, j), sum); s[as.integer(names(t1))] <- t1; nv <- nv0 | (tot > 0 & s / pmax(tot, 1e-9) >= .75) }
      ed <- nv[i] & nv[j]; cm <- components(graph_from_data_frame(data.frame(i[ed], j[ed]), FALSE, data.frame(name = which(nv))))$membership
      bk <- rep(NA_integer_, n); bk[which(nv)] <- cm
      B <- data.frame(mis = as.numeric(tapply(mis[nv], bk[nv], sum)), vis = as.numeric(tapply(vis[nv], bk[nv], sum)), ha = as.numeric(tapply(ha[nv], bk[nv], sum))); B$bld <- B$mis + B$vis
      sm <- sort(B$mis, decreasing = TRUE); cs <- cumsum(sm)
      f <- function(z) { q <- B$bld >= z; setNames(data.frame(sum(q), 100 * sum(B$mis[q]) / M, 100 * sum(B$vis[q]) / W, sum(B$ha[q]), 100 * sum(B$mis[q]) / max(sum(B$bld[q]), 1)), paste0(c("n", "found", "wrong", "ha", "pure"), z)) }
      res[[length(res) + 1]] <- data.frame(design = v, rule = r, filled = fl, marked = sum(nv), f(0), f(20), f(50), f(100), largest = max(B$bld), typical = B$mis[order(-B$mis)][which(cumsum(sm) >= sum(sm) / 2)[1]], half = if (max(cs) >= M / 2) which(cs >= M / 2)[1] else NA)
      keep[[paste(v, r, fl, sep = "|")]] <- list(id = id, block = bk) } }
  rm(x, g1, nb); gc(verbose = FALSE) }
R <- bind_rows(res); write.csv(R, paste0(OUT, "blocks_", D, "_", a[2], ".csv"), row.names = FALSE); saveRDS(keep, paste0(OUT, "blocks_", D, "_", a[2], ".rds"))
options(width = 220); print(R %>% mutate(across(where(is.numeric), ~round(., 0))) %>% select(design, rule, filled, marked, n0, found0, wrong0, n20, found20, wrong20, n50, found50, wrong50, n100, found100, wrong100, ha100, pure100, largest, typical), row.names = FALSE)
