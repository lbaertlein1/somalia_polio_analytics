# Runs every check on the copies of the November maps, several districts at a
# time. From the app folder:
#   Rscript tests/run_tests.R [maps|replay|rules] [--full] [--resume]
# Replaying a large district takes minutes, so by default only districts with
# up to 6,000 painted cells are replayed (plus Danyile, where Refine made
# overlaps). --full replays all of them: run it at the end of each stage.
#
# --resume carries on from an interrupted run with the same options. Use it only
# if neither the app code nor the tests changed since that run.
#
# Results are compared with tests/data/baseline.csv, the problems known when
# the rewrite started: FAIL = newly broken (exit code 1), KNOWN = still to be
# fixed, FIXED = was known and now passes. --baseline records a new baseline.
source('tests/lib.R'); for (f in c('maps', 'replay', 'rules')) source(sprintf('tests/checks_%s.R', f))
args <- commandArgs(TRUE); full <- '--full' %in% args; groups <- setdiff(args, c('--baseline', '--full', '--resume')); if (!length(groups)) groups <- c('maps', 'replay', 'rules')
H <- read_maps('health_areas'); T <- read_part('teams'); D <- read_maps('drafts'); t0 <- Sys.time()

jobs <- list(); add <- function(name, fun, ...) jobs[[length(jobs) + 1]] <<- list(name = name, fun = fun, args = list(...))
if ('maps' %in% groups) { for (i in seq_len(nrow(H))) add(H$district_name[i], 'check_health_areas', H[i, ])
  for (d in split(seq_len(nrow(T)), ceiling(seq_len(nrow(T)) / 35))) add('team maps', 'check_teams', T[d, ], H[H$version_id %in% T$based_on_health_area_version_id[d], ]) }
if ('replay' %in% groups) { n_cells <- lengths(lapply(H$current_assignments, js_vec))
  for (i in seq_len(nrow(H))) { if (full || n_cells[i] <= 6000) add(H$district_name[i], 'check_paint_replay', H[i, ])
    if (full || n_cells[i] <= 6000 || H$district_name[i] == 'Danyile') add(H$district_name[i], 'check_refine_again', H[i, ]) }
  for (i in seq_len(nrow(D))) add(paste('draft', D$version_id[i]), 'check_draft', D[i, ]) }
if ('rules' %in% groups) { add('fixed bugs', 'check_fixed_bugs', H[H$district_name == 'Waberi', ]); add('publishing', 'check_publishing'); add('tracks', 'check_tracks'); add('rivers', 'check_rivers') }

# Biggest first, in 2 R sessions (each can need over 2 GB), renewed after 8 checks
# or 1.5 GB so memory does not build up. A session that dies costs only its own check:
# the check is tried once more, alone, after the others, and if it dies again it
# is reported as "Session died". Finished results are kept in partial.rds.
size <- vapply(jobs, function(j) as.numeric(object.size(j$args)), 0); jobs <- jobs[order(-size)]
start_session <- function() { s <- callr::r_session$new(wait = TRUE)
  s$run(function(wd) { setwd(wd); sys.source('tests/lib.R', globalenv()); for (f in c('maps', 'replay', 'rules')) sys.source(sprintf('tests/checks_%s.R', f), globalenv())
    for (e in parse('helpers/printable_export.R')) if (is.call(e) && identical(e[[1]], as.name('<-')) && is.name(e[[2]])) try(eval(e, globalenv()), silent = TRUE); NULL }, list(getwd())); s }
run_job <- function(j) tryCatch(do.call(get(j$fun, globalenv()), j$args), error = function(e)
  get('result', globalenv())(paste('Check could not run:', j$fun), j$name, FALSE, substr(conditionMessage(e), 1, 120), 1L))
res <- vector('list', length(jobs)); secs <- numeric(length(jobs)); n_done <- 0L
pf <- file.path(DATA, 'partial.rds'); job_key <- vapply(jobs, function(j) digest::digest(list(j$name, j$fun, j$args)), '')
if ('--resume' %in% args && file.exists(pf)) { p <- readRDS(pf); i <- match(job_key, p$key); ok <- !is.na(i); res[ok] <- p$res[i[ok]]; secs[ok] <- p$secs[i[ok]]
  n_done <- sum(lengths(res) > 0); cat('Carrying on:', n_done, 'of', length(jobs), 'already done.\n') }
run_pool <- function(todo, n) { died <- integer(); pool <- lapply(seq_len(min(n, length(todo))), function(i) start_session()); on.exit(for (s in pool) try(s$close(), silent = TRUE)); at <- integer(length(pool)); since <- numeric(length(pool)); used <- integer(length(pool))
  repeat { for (k in which(at == 0L)) if (length(todo)) { at[k] <- todo[1]; todo <- todo[-1]; since[k] <- as.numeric(Sys.time()); pool[[k]]$call(run_job, list(jobs[[at[k]]])) }
    if (!any(at > 0L)) return(died)
    for (k in which(at > 0L)) { if (pool[[k]]$poll_process(200) != 'ready') next
      m <- pool[[k]]$read(); if (is.null(m) || !m$code %in% c(200, 500, 501, 502)) next
      i <- at[k]; secs[i] <<- as.numeric(Sys.time()) - since[k]; at[k] <- 0L
      if (m$code == 200 && is.null(m$error)) { res[[i]] <<- m$result; n_done <<- n_done + 1L; saveRDS(list(key = job_key[lengths(res) > 0], res = res[lengths(res) > 0], secs = secs[lengths(res) > 0]), pf)
        used[k] <- used[k] + 1L; if (used[k] >= 8L || ps::ps_memory_info(pool[[k]]$as_ps_handle())[['rss']] > 1.5e9) { pool[[k]]$close(); pool[[k]] <- start_session(); used[k] <- 0L }
      } else { died <- c(died, i); why <- if (!is.null(m$error)) conditionMessage(m$error) else paste(m$message, substr(paste(m$stderr, collapse = ' '), 1, 300))
        res[[i]] <<- result(paste('Session died:', jobs[[i]]$fun), jobs[[i]]$name, FALSE, why, 1L); try(pool[[k]]$close(), silent = TRUE); pool[[k]] <- start_session() }
      cat(sprintf('%s  %d of %d  %s %s  %.0f s%s\n', format(Sys.time(), '%H:%M:%S'), n_done, length(jobs), jobs[[i]]$fun, jobs[[i]]$name, secs[i], if (i %in% died) '  DIED' else '')) } } }
died <- run_pool(which(lengths(res) == 0), 2L); if (length(died)) { cat('Trying again, one at a time:', length(died), '\n'); run_pool(died, 1L) }
R <- do.call(rbind, res)

bf <- file.path(DATA, 'baseline.csv'); key <- function(d) paste(d$check, d$item, sep = ' | ')
broken <- grepl('^(Check could not run|Session died)', R$check)
if (any(broken)) { cat('\nCHECKS THAT DID NOT RUN\n'); print(R[broken, c('check', 'item', 'value')], row.names = FALSE, right = FALSE) }
if ('--baseline' %in% args && any(broken)) cat('Baseline NOT recorded: fix the checks above first.\n')
if ('--baseline' %in% args && !any(broken)) { write.csv(R[R$ok %in% FALSE, ], bf, row.names = FALSE); cat('Baseline recorded.\n') }
known <- if (file.exists(bf)) key(read.csv(bf)) else character()
R$status <- ifelse(is.na(R$ok), 'NOT RUN', ifelse(R$ok, ifelse(key(R) %in% known, 'FIXED', 'pass'), ifelse(key(R) %in% known, 'KNOWN', 'FAIL')))
write.csv(R, file.path(DATA, 'last_run.csv'), row.names = FALSE)
st <- R |> group_by(stage, check) |> summarise(pass = sum(status == 'pass'), fixed = sum(status == 'FIXED'), known = sum(status == 'KNOWN'), new_fail = sum(status == 'FAIL'), not_run = sum(status == 'NOT RUN'), .groups = 'drop')
options(width = 150); print(as.data.frame(st), row.names = FALSE, right = FALSE)
cat(sprintf('\n%d checks in %.0f s (slowest: %s, %.0f s). Planned, no code yet: %d.\n', nrow(R), as.numeric(Sys.time() - t0, units = 'secs'), jobs[[which.max(secs)]]$name, max(secs), nrow(PLANNED)))
bad <- R[R$status == 'FAIL', ]; if (nrow(bad)) { cat('\nNEWLY FAILING\n'); print(head(bad[, c('check', 'item', 'value')], 40), row.names = FALSE, right = FALSE); quit(status = 1) }
