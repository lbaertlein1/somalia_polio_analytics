# Stage 3a: November target areas -- share of buildings visited (10 m labels) vs the Nov 2-point rule,
# and vs device points per building (1 point = ~2 device-minutes). Informs the adequacy threshold and the scaled rule.
# Points: valid device points, all days (campaign + mop-up), counted inside each target area.
# Target areas with >= 5 buildings (building centre in the target area).
# Test mode: TA_TEST_HA=<health area name>. Outputs: ../vaccine_buddy/data/gts_data/ta_eval_stage3/ (test_<HA>/ in test mode)
source("scripts/ta_eval_helpers.R")
suppressMessages({library(ggplot2); library(mgcv)})
od <- paste0(TA_GD, "ta_eval_stage3/"); dir.create(od, showWarnings = FALSE)
theme_set(theme_minimal(base_size = 12) + theme(panel.grid.minor = element_blank()))
pct <- function(x) round(100 * x, 1)

lab <- readRDS(paste0(TA_GD, "building_labels_nov2026/building_labels.rds"))
msg("reading November target areas")
ta <- st_read(TA_V9, quiet = TRUE) %>% st_make_valid() %>% st_transform(TA_UTM) %>% select(tgt_id, district, ha_name, ta_id)
TEST <- Sys.getenv("TA_TEST_HA"); box <- NULL
if (nzchar(TEST)) {
  lab <- lab %>% filter(ha_name == TEST); ta <- ta %>% filter(ha_name == TEST); stopifnot(nrow(lab) > 0, nrow(ta) > 0)
  od <- paste0(od, "test_", gsub("[^A-Za-z0-9]+", "_", TEST), "/"); dir.create(od, showWarnings = FALSE)
  bb <- st_bbox(ta); box <- c(bb[1] - 100, bb[2] - 100, bb[3] + 100, bb[4] + 100)
  msg("TEST MODE:", TEST, "| buildings", nrow(lab), "| target areas", nrow(ta))
}
VB <- load_vb(box)
msg("counting device points per target area")
ta$points <- lengths(st_intersects(ta, VB$pts))
cl <- lab %>% filter(!is.na(tgt_id)) %>% group_by(tgt_id) %>% summarise(buildings = n(), vis = sum(visited), .groups = "drop") %>%
  inner_join(st_drop_geometry(ta), by = "tgt_id") %>%
  mutate(prop = vis / buildings, nov_rule = ifelse(points >= 2, "Visited (2+ points)", "Not visited (<2 points)"),
         ppb = points / buildings, bband = cut(buildings, c(4, 19, 49, 99, Inf), labels = c("5-19", "20-49", "50-99", "100+"))) %>%
  filter(buildings >= 5)
msg("target areas with 5+ buildings:", nrow(cl), "| of all target areas:", nrow(ta))
saveRDS(cl, paste0(od, "s3a_nov_ta_cells.rds"))

# ---- table: visited share by Nov 2-point status ----
t1 <- cl %>% mutate(share = cut(prop, c(-0.01, .2, .4, .6, .8, 1), labels = c("0-20%", "20-40%", "40-60%", "60-80%", "80-100%"))) %>%
  count(nov_rule, share) %>% group_by(nov_rule) %>% mutate(pct = pct(n / sum(n))) %>% ungroup()
print(as.data.frame(t1)); write.csv(t1, paste0(od, "s3a_visited_share_by_nov_rule.csv"), row.names = FALSE)
t2 <- cl %>% group_by(nov_rule) %>% summarise(target_areas = n(), buildings = sum(buildings), buildings_visited_pct = pct(sum(vis) / sum(buildings)),
  median_ta_visited_share = pct(median(prop)), .groups = "drop")
print(as.data.frame(t2)); write.csv(t2, paste0(od, "s3a_summary_by_nov_rule.csv"), row.names = FALSE)

# ---- figure 1: histogram ----
g1 <- ggplot(cl, aes(prop)) + geom_histogram(binwidth = 0.05, boundary = 0, fill = "#2C3E50", colour = "white") +
  facet_wrap(~ nov_rule, ncol = 1, scales = "free_y") + scale_x_continuous(labels = scales::percent) +
  labs(x = "Share of the target area's buildings visited (within 10 m of device data)", y = "Target areas",
       title = "November target areas: share of buildings visited, by 2-point status",
       subtitle = sprintf("%s target areas with 5+ buildings%s", format(nrow(cl), big.mark = ","), if (nzchar(TEST)) paste0(" (", TEST, ")") else ""))
ggsave(paste0(od, "s3a_1_visited_share_hist.png"), g1, width = 8, height = 6, dpi = 150)

# ---- figure 2: visited share vs points per building (binomial GAM; by building band where each band has >= 30 target areas) ----
msg("fitting curve")
nb <- table(cl$bband); use_bands <- all(nb[nb > 0] >= 30) && sum(nb > 0) > 1
cl2 <- cl %>% mutate(lppb = log1p(ppb), bband = droplevels(bband))
fit <- if (use_bands) gam(cbind(vis, buildings - vis) ~ bband + s(lppb, by = bband, k = 6), family = binomial, data = cl2, method = "REML") else
  gam(cbind(vis, buildings - vis) ~ s(lppb, k = 6), family = binomial, data = cl2, method = "REML")
grid <- expand.grid(ppb = exp(seq(log(0.02), log(max(5, quantile(cl$ppb, .99))), length.out = 100)), bband = if (use_bands) levels(cl2$bband) else "all")
grid$lppb <- log1p(grid$ppb); pr <- predict(fit, grid, se.fit = TRUE)
grid$fit <- plogis(pr$fit); grid$lo <- plogis(pr$fit - 1.96 * pr$se.fit); grid$hi <- plogis(pr$fit + 1.96 * pr$se.fit)
pal <- c("#1B9E77", "#D95F02", "#7570B3", "#E7298A", "#444444")
g2 <- ggplot() + geom_point(data = cl, aes(pmax(ppb, 0.02), prop), colour = "grey55", alpha = 0.35, size = 1.2) +
  geom_ribbon(data = grid, aes(ppb, ymin = lo, ymax = hi, fill = bband), alpha = 0.15) + geom_line(data = grid, aes(ppb, fit, colour = bband), linewidth = 0.9) +
  scale_x_log10() + scale_y_continuous(labels = scales::percent, limits = c(0, 1)) +
  scale_colour_manual(values = pal, name = "Buildings in\ntarget area") + scale_fill_manual(values = pal, name = "Buildings in\ntarget area") +
  labs(x = "Device points per building in the target area (log scale; 1 point = ~2 device-minutes)", y = "Share of buildings visited",
       title = "Coverage vs time spent per building, November target areas",
       subtitle = "Each grey dot is a target area; line = binomial GAM with 95% confidence band")
if (!use_bands) g2 <- g2 + theme(legend.position = "none")
ggsave(paste0(od, "s3a_2_visited_vs_points_per_building.png"), g2, width = 9, height = 5.5, dpi = 150)
print(as.data.frame(cl %>% group_by(bband) %>% summarise(target_areas = n(), median_points = median(points), median_ppb = round(median(ppb), 2),
  median_share = pct(median(prop)), .groups = "drop")))
msg("3a done")
