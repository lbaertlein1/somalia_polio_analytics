# =============================================================================
# Population figures template: download a district's health areas as an
# Excel file, fill in field figures, upload it again. Used by the Population
# figures box on the Health Areas tab.
#
# Sheet "Health areas": one row per health area, matched on upload by its
# Health area ID (so a renamed health area still matches); only the Field
# Target U5 and Field requested teams columns can be edited. Sheet
# "District": the In-Scope Field U5. Values are pre-filled with what is
# saved now; an emptied cell clears that figure.
# =============================================================================

POP_TEMPLATE_COLS <- c(id = 'Health area ID', name = 'Health area', wp = 'WorldPop U5', scaled = 'Scaled WorldPop U5',
                       target = 'Field Target U5', teams = 'Field requested teams')

#' rows: data.frame(id, name, wp, scaled, target, teams); scope: list(wp, field)
write_population_template <- function(file, district_name, rows, scope) {
  wb <- openxlsx::createWorkbook()
  head_st <- openxlsx::createStyle(textDecoration = 'bold', fgFill = '#e2e8f0', border = 'Bottom')
  edit_st <- openxlsx::createStyle(fgFill = '#fef9c3', locked = FALSE, numFmt = '#,##0')
  num_st  <- openxlsx::createStyle(numFmt = '#,##0', fontColour = '#475569')

  openxlsx::addWorksheet(wb, 'Health areas')
  df <- data.frame(rows$id, rows$name, round(rows$wp), round(rows$scaled), rows$target, rows$teams, check.names = FALSE)
  names(df) <- unname(POP_TEMPLATE_COLS)
  openxlsx::writeData(wb, 'Health areas', df, headerStyle = head_st)
  n <- nrow(df)
  if (n) {
    openxlsx::addStyle(wb, 'Health areas', num_st, rows = 1 + seq_len(n), cols = 3:4, gridExpand = TRUE)
    openxlsx::addStyle(wb, 'Health areas', edit_st, rows = 1 + seq_len(n), cols = 5:6, gridExpand = TRUE)
  }
  openxlsx::setColWidths(wb, 'Health areas', cols = 1:6, widths = c(16, 38, 14, 18, 16, 20))
  openxlsx::protectWorksheet(wb, 'Health areas', protect = TRUE, lockFormattingCells = FALSE, lockFormattingColumns = FALSE)

  openxlsx::addWorksheet(wb, 'District')
  openxlsx::writeData(wb, 'District', data.frame(District = district_name, `In-Scope WorldPop U5` = round(scope$wp %||% NA),
                                                 `In-Scope Field U5` = scope$field %||% NA, check.names = FALSE), headerStyle = head_st)
  openxlsx::addStyle(wb, 'District', edit_st, rows = 2, cols = 3)
  openxlsx::addStyle(wb, 'District', num_st, rows = 2, cols = 2)
  openxlsx::setColWidths(wb, 'District', cols = 1:3, widths = c(24, 22, 20))
  openxlsx::protectWorksheet(wb, 'District', protect = TRUE, lockFormattingCells = FALSE, lockFormattingColumns = FALSE)

  openxlsx::addWorksheet(wb, 'How to fill')
  openxlsx::writeData(wb, 'How to fill', data.frame(x = c(
    paste('Population figures for', district_name),
    '',
    'Fill in the yellow cells only, then upload this file on the Health Areas tab (Population figures box).',
    'Field Target U5: the field figure for children under 5 in that health area, if you have one.',
    'Field requested teams: the number of teams the field asks for, if different from the recommendation.',
    'In-Scope Field U5 (District sheet): the field figure for the whole In Scope area. WorldPop is scaled to it.',
    'Leave a cell empty to use WorldPop instead. Emptying a cell that had a figure clears it.',
    'Do not change the Health area ID column: rows are matched on it.',
    'Changing these figures never changes any boundary.')), colNames = FALSE)
  openxlsx::setColWidths(wb, 'How to fill', cols = 1, widths = 110)
  openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
  invisible(file)
}

#' Reads a filled template. Returns list(rows = data.frame(id, name, target,
#' teams, keep_target, keep_teams), scope_field, problems = character()).
read_population_template <- function(path) {
  problems <- character(0)
  sheets <- tryCatch(readxl::excel_sheets(path), error = function(e) character(0))
  if (!'Health areas' %in% sheets) return(list(rows = NULL, scope_field = NA_real_, problems = 'This is not a population figures template (no "Health areas" sheet).'))
  x <- suppressMessages(readxl::read_excel(path, 'Health areas', col_types = 'text'))
  miss <- setdiff(POP_TEMPLATE_COLS[c('id', 'name', 'target', 'teams')], names(x))
  if (length(miss)) return(list(rows = NULL, scope_field = NA_real_, problems = paste('Missing column(s):', paste(miss, collapse = ', '))))
  num <- function(v, what) {
    v <- trimws(as.character(v)); v[v %in% c('', 'NA')] <- NA
    out <- suppressWarnings(as.numeric(gsub(',', '', v)))
    bad <- !is.na(v) & (is.na(out) | out < 0)
    if (any(bad)) problems <<- c(problems, sprintf('%s is not a number of 0 or more, kept as saved for: %s', what, paste(x[[POP_TEMPLATE_COLS[['name']]]][bad], collapse = ', ')))
    attr(out, 'bad') <- bad; out
  }
  rows <- data.frame(id = trimws(as.character(x[[POP_TEMPLATE_COLS[['id']]]])), name = as.character(x[[POP_TEMPLATE_COLS[['name']]]]),
                     target = num(x[[POP_TEMPLATE_COLS[['target']]]], 'Field Target U5'),
                     teams = num(x[[POP_TEMPLATE_COLS[['teams']]]], 'Field requested teams'), stringsAsFactors = FALSE)
  # An unreadable cell keeps the saved figure (keep_* TRUE), not cleared.
  rows$keep_target <- attr(rows$target, 'bad'); rows$keep_teams <- attr(rows$teams, 'bad')
  frac <- !is.na(rows$teams) & !rows$keep_teams & rows$teams != round(rows$teams)
  if (any(frac)) { problems <- c(problems, paste('Field requested teams must be whole numbers, kept as saved for:', paste(rows$name[frac], collapse = ', '))); rows$keep_teams[frac] <- TRUE }
  rows$target[rows$keep_target] <- NA; rows$teams[rows$keep_teams] <- NA
  rows <- rows[!(is.na(rows$id) & is.na(rows$name)), , drop = FALSE]
  scope_field <- NA_real_
  if ('District' %in% sheets) {
    d <- suppressMessages(readxl::read_excel(path, 'District', col_types = 'text'))
    if ('In-Scope Field U5' %in% names(d) && nrow(d)) {
      v <- trimws(as.character(d[['In-Scope Field U5']][1]))
      if (!is.na(v) && nzchar(v) && v != 'NA') {
        scope_field <- suppressWarnings(as.numeric(gsub(',', '', v)))
        if (is.na(scope_field) || scope_field <= 0) { problems <- c(problems, 'In-Scope Field U5 must be a number above 0.'); scope_field <- NA_real_ }
      }
    }
  }
  list(rows = rows, scope_field = scope_field, problems = problems)
}

#' Matches uploaded rows to the version's health areas. ids: named list
#' name -> list(health_area_id) (health_area_ids from the version); names:
#' the version's health area names now. Returns list(map = data.frame(name,
#' target, teams, keep_target, keep_teams) for matched rows, problems).
match_population_template <- function(up, ids, names_now) {
  id_of <- vapply(names_now, function(n) as.character((ids[[n]] %||% list())$health_area_id %||% NA_character_)[1], character(1))
  r <- up$rows; problems <- up$problems
  k <- match(r$id, id_of)
  by_name <- is.na(k) & r$name %in% names_now        # no or unknown ID: same name
  k[by_name] <- match(r$name[by_name], names_now)
  if (any(is.na(k))) problems <- c(problems, paste('Not a health area of this map now, skipped:', paste(r$name[is.na(k)], collapse = ', ')))
  dup <- duplicated(k) & !is.na(k)
  if (any(dup)) problems <- c(problems, paste('Listed twice, first row used:', paste(r$name[dup], collapse = ', ')))
  ok <- !is.na(k) & !dup
  list(map = data.frame(name = names_now[k[ok]], target = r$target[ok], teams = r$teams[ok],
                        keep_target = r$keep_target[ok], keep_teams = r$keep_teams[ok], stringsAsFactors = FALSE), problems = problems)
}
