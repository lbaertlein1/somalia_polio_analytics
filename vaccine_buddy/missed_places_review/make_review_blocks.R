# =============================================================================
# make_review_blocks.R -- run once: mop-up target areas joined into review
# blocks of at most MAX_U5 children under 5
#
# The mop-up target areas (scripts/gts_mopup_target_areas.R: ~1 ha pieces
# of 10-100 U5) are too many to classify one by one. Here target areas that
# border each other (within 1 m) are joined into blocks of <= MAX_U5 U5
# (sum of est_pop), never across a district border (health area borders may
# be crossed). Blocks are grown from the highest-ranked target area not yet
# in a block, taking bordering target areas nearest-first while the total
# stays <= MAX_U5; a target area that fits no neighbour's block is a block
# on its own.
#
# Run from vaccine_buddy/:
#   Rscript missed_places_review/make_review_blocks.R [<mopup_target_areas zip>]
# Default input: data/gts_data/mopup_2026-12-03/mopup_target_areas_2026-12-03.zip
# Output (same folder):
#   review_blocks_<date>.zip   blocks as a shapefile (block_id, district,
#                              ha_names, n_tas, u5, area_m2)
#   review_blocks_<date>.csv   which block each target area is in (tgt_id, block_id)
# Then run missed_places_review/prep_app_data.R.
# =============================================================================

suppressPackageStartupMessages({ library(sf); library(dplyr) })
sf_use_s2(FALSE)
MAX_U5 <- 500

args <- commandArgs(trailingOnly = TRUE)
src <- if (length(args)) args[1] else 'data/gts_data/mopup_2026-12-03/mopup_target_areas_2026-12-03.zip'
if (!file.exists(src)) stop('Not found: ', src, ' (run from vaccine_buddy/)')
tag <- sub('^mopup_target_areas_(.*)[.]zip$', '\\1', basename(src))

ta <- st_read(paste0('/vsizip/', src), quiet = TRUE) |> st_make_valid()
ta$est_pop <- as.numeric(ta$est_pop); ta$est_pop[is.na(ta$est_pop)] <- 0
cat(nrow(ta), 'target areas,', round(sum(ta$est_pop)), 'U5\n')
utm <- 32600 + floor((mean(st_coordinates(st_centroid(st_union(ta)))[, 1]) + 180) / 6) + 1
tu  <- st_transform(ta, utm)

nb  <- st_intersects(st_buffer(st_geometry(tu), 1), st_geometry(tu))
ctr <- st_coordinates(st_centroid(st_geometry(tu)))
ord <- order(ta$district, as.integer(ta$rank), ta$tgt_id)   # seeds: highest rank first in each district

block <- integer(nrow(ta)); nb_no <- 0L
for (s in ord) {
  if (block[s]) next
  nb_no <- nb_no + 1L; block[s] <- nb_no; tot <- ta$est_pop[s]
  repeat {   # grow: the bordering free target area nearest the seed that still fits
    members <- which(block == nb_no)
    cand <- setdiff(unlist(nb[members]), which(block > 0))
    cand <- cand[ta$district[cand] == ta$district[s] & tot + ta$est_pop[cand] <= MAX_U5]
    if (!length(cand)) break
    j <- cand[which.min((ctr[cand, 1] - ctr[s, 1])^2 + (ctr[cand, 2] - ctr[s, 2])^2)]
    block[j] <- nb_no; tot <- tot + ta$est_pop[j]
  }
}

# Block IDs: <district code from the target area IDs>-B001.. in seed order
code <- sub('-M[0-9]+$', '', ta$tgt_id)
first <- match(seq_len(nb_no), block)
ids <- character(nb_no)
for (d in unique(code[first])) { k <- which(code[first] == d); ids[k] <- sprintf('%s-B%03d', d, seq_along(k)) }
ta$block_id <- ids[block]; tu$block_id <- ta$block_id

blocks <- tu |> group_by(block_id) |>
  summarise(district = first(district), ha_names = paste(sort(unique(ha_name)), collapse = '; '),
            n_tas = n(), u5 = round(sum(est_pop), 1), .groups = 'drop') |>
  st_buffer(0.5) |> st_buffer(-0.5)   # close hairline gaps between joined pieces
blocks$area_m2 <- round(as.numeric(st_area(blocks)))
blocks <- st_transform(blocks, 4326)
blocks$ha_names <- substr(blocks$ha_names, 1, 254)   # shapefile text limit

out_dir <- dirname(src)
shp_dir <- file.path(tempdir(), 'review_blocks'); unlink(shp_dir, recursive = TRUE); dir.create(shp_dir)
st_write(blocks, file.path(shp_dir, paste0('review_blocks_', tag, '.shp')), quiet = TRUE)
zip_out <- normalizePath(file.path(out_dir, paste0('review_blocks_', tag, '.zip')), mustWork = FALSE)
unlink(zip_out)
utils::zip(zip_out, list.files(shp_dir, full.names = TRUE), flags = '-j -q')
utils::write.csv(data.frame(tgt_id = ta$tgt_id, block_id = ta$block_id), file.path(out_dir, paste0('review_blocks_', tag, '.csv')), row.names = FALSE)

cat(sprintf('%d blocks from %d target areas (%.1f per block); U5 per block: median %.0f, max %.0f; single-area blocks: %d\n',
            nrow(blocks), nrow(ta), nrow(ta) / nrow(blocks), stats::median(blocks$u5), max(blocks$u5), sum(blocks$n_tas == 1)))
print(blocks |> st_drop_geometry() |> count(district, name = 'blocks') |> as.data.frame())
cat('Saved', zip_out, '\n')
