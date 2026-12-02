# =============================================================================
# messages.R -- WhatsApp text, links and phone numbers
#
# Sending is click-to-send: https://api.whatsapp.com/send?phone=<number>&text=<message> opens
# WhatsApp (app, desktop or web) with the message filled in; the sender
# presses send. No WhatsApp Business API account needed.
#
# A health area can have dozens of missed places, so the message itself
# stays short -- totals, a line per team area, the top few places -- and
# links to the supervisor page, which has the full list and map.
# =============================================================================

#' Digits only, in international format for Somalia (+252) unless the
#' number already has a country code.
normalize_phone <- function(x) {
  d <- gsub('[^0-9]', '', as.character(x))
  d <- sub('^00', '', d)
  d <- ifelse(grepl('^0', d), paste0('252', sub('^0+', '', d)), d)
  ifelse(nchar(d) <= 9 & nchar(d) >= 7, paste0('252', d), d)
}

#' WhatsApp click-to-send link. A recipient that is a WhatsApp group
#' (phone 'group') gets no number: WhatsApp then asks which chat to send
#' to, groups included, with the text filled in.
#' Links go straight to api.whatsapp.com/send, not wa.me: wa.me's redirect
#' garbles 4-byte emoji (the red circle arrived as a black-diamond "?",
#' Nov 2026) while 3-byte characters (– •) came through.
wa_link <- function(phone, text) {
  num <- if (is.null(phone)) '' else ifelse(is_group(phone), '', normalize_phone(phone))
  paste0('https://api.whatsapp.com/send?', ifelse(nzchar(num), paste0('phone=', num, '&'), ''),
         'text=', utils::URLencode(text, reserved = TRUE))
}

#' District recipients are stored with phone 'group' when they are the
#' district's WhatsApp group (supervisors table, health_area_name '').
is_group <- function(phone) tolower(trimws(dplyr::coalesce(as.character(phone), ''))) == 'group'

# --- Message text, English and Somali -------------------------------------------
# All the wording of the messages sent on screen, in one place so it can be
# corrected without touching the code below. %s / %d are filled in
# (district, date, health area, name, number) in the order shown.
#
# The Somali is a first draft (Nov 2026), in use but still to be refined by
# a Somali speaker -- especially the terms for "health area supervisor",
# "missed places" and "team GPS".
MSG_LANGS <- c(English = 'en', Somali = 'so')
MSG_TEXT <- list(
  en = list(
    title       = 'Missed places \u2013 %s district',                     # district (My Maps message)
    title_gts   = 'Vaccine Buddy coverage \u2013 %s district',            # district (GTS message)
    data_to     = 'From Vaccine Buddy team GPS up to %s',                 # date
    date_format = '%d %b',
    intro       = 'Health area supervisors: tap the link for your health area to see the places vaccination teams did not visit.',
    intro_gts   = 'Health area supervisors:\n1. Tap the link for your health area to open its map.\n2. Tap a place on the map, then tap *Guide me to this location* for directions in Google Maps.',
    geo         = 'Geo coverage %s%%',                                    # percent
    no_gps      = 'No Vaccine Buddy data received',
    no_missed   = 'No Missed Places Remaining',
    place_1     = '1 Missed Place',
    places_n    = '%d Missed Places',                                     # number
    link_later  = '(map link to come)',
    # team checks message (from 30 Nov 2026)
    title_ta    = 'Vaccine Buddy team checks – %s district',         # district
    days_to     = 'Campaign days 1–%d, up to %s',                    # last day number, date
    day_1       = 'Campaign day 1, %s',                                   # date
    intro_ta    = 'On the map:\n1. Select \'valid tracks\' in the layers menu to view team GPS tracks\n2. Select \'Display selected data only\' to see which teams went outside the boundary',
    reporting   = 'Reporting: %d of %d teams every day (%s%%)',           # teams, expected, percent
    not_rep     = '\U0001F534 Not reported: %s',                                     # "T3 (day 2); T7 (days 1, 2)"
    geo_cum     = 'Geo coverage: %s%%',                                   # percent
    out_dist    = 'Mostly outside the district: %s',                      # teams
    out_ha      = '\U0001F534 Mostly outside the health area: %s',                   # teams
    map         = 'Map: %s',                                              # link
    # missed places message (from 1 Dec 2026): notes under the map instructions -- no Somali yet
    intro_missed = 'Health area supervisors:\n1. Tap the link for your health area to open its map.\n2. Missed places on the map are shown in red. Tap a place on the map, then tap *Guide me to this location* for directions in Google Maps.',
    gps_days_to  = 'From Vaccine Buddy team GPS campaign days 1–%d, up to %s',   # last day number, date
    gps_day_1    = 'From Vaccine Buddy team GPS campaign day 1, %s',            # date
    notes_missed = 'Please note:\n- Teams that finish their area before the end of the day should support other areas.\n- Areas shown as visited may still have missed streets or houses. Select \'valid tracks\' in the layers menu and look at the team tracks carefully to find them.'
  ),
  so = list(
    title       = 'Meelaha la seegay \u2013 degmada %s',
    title_gts   = 'Baaxadda Goobaha lagaaray \u2013 degmada %s',
    data_to     = 'Xogta GPS-ka kooxaha Vaccine Buddy ilaa %s',
    date_format = '%d/%m/%Y',
    intro       = 'Kormeerayaasha aagagga caafimaadka: riixa link-ga aaggiinna caafimaadka si aad u aragtaan meelaha ay kooxaha tallaalku gaari waayeen.',
    intro_gts   = 'Kormeerayaasha aagagga caafimaadka:\n1. Riix link-ga aaggaaga caafimaadka si aad u furto khariidaddiisa.\n2. Riix meel khariidadda ku taal, kadibna riix *Guide me to this location* si aad tilmaamo uga hesho Google Maps.',
    geo         = 'Daboolka juquraafi %s%%',
    no_gps      = 'Xog Vaccine Buddy lama helin',
    no_missed   = 'Ma jiraan meelo la seegay oo haray',
    place_1     = '1 meel oo la seegay',
    places_n    = '%d meelood oo la seegay',
    link_later  = '(link-ga khariidadda wuu soo socdaa)',
    # team checks message: first draft (30 Nov 2026), to be checked by a Somali speaker
    title_ta    = 'Hubinta kooxaha Vaccine Buddy – degmada %s',
    days_to     = 'Maalmaha ololaha 1–%d, ilaa %s',
    day_1       = 'Maalinta 1aad ee ololaha, %s',
    intro_ta    = 'Khariidadda:\n1. Ka dooro \'valid tracks\' liiska \'layers\' si aad u aragto raadadka GPS-ka kooxaha\n2. Dooro \'Display selected data only\' si aad u aragto kooxaha ka baxay xadka',
    reporting   = 'Warbixinta: %d ka mid ah %d kooxood ayaa soo diray maalin kasta (%s%%)',
    not_rep     = '\U0001F534 Kooxaha aan soo dirin: %s',
    geo_cum     = 'Daboolka juquraafi: %s%%',
    out_dist    = 'Inta badan waxay ka shaqeeyeen meel ka baxsan degmada: %s',
    out_ha      = '\U0001F534 Inta badan waxay ka shaqeeyeen meel ka baxsan aagga caafimaadka: %s',
    map         = 'Khariidadda: %s',
    # missed places message second line: joined from data_to + days_to / day_1 above (same draft wording)
    gps_days_to = 'Xogta GPS-ka kooxaha Vaccine Buddy, maalmaha ololaha 1–%d, ilaa %s',
    gps_day_1   = 'Xogta GPS-ka kooxaha Vaccine Buddy, maalinta 1aad ee ololaha, %s',
    days_w      = 'maalmaha',
    day_w       = 'maalinta'
  )
)
MSG_TEXT$en$days_w <- 'days'; MSG_TEXT$en$day_w <- 'day'
# missed places steps: the Somali intro_gts with "Missed places on the map are shown in red." added (draft wording, 2 Dec 2026, to be checked by a Somali speaker)
MSG_TEXT$so$intro_missed <- 'Kormeerayaasha aagagga caafimaadka:\n1. Riix link-ga aaggaaga caafimaadka si aad u furto khariidaddiisa.\n2. Meelaha la seegay waxay khariidadda ku muuqdaan midab casaan ah. Riix meel khariidadda ku taal, kadibna riix *Guide me to this location* si aad tilmaamo uga hesho Google Maps.'
MSG_TEXT$so$notes_missed <- 'Fadlan ogow:\n- Kooxaha dhammeeya aaggooda ka hor dhammaadka maalinta waa inay caawiyaan aagagga kale.\n- Meelaha loo muujiyay in la gaaray waxaa weli ku jiri kara waddooyin ama guryo la seegay. Ka dooro \'valid tracks\' liiska \'layers\' oo si taxaddar leh u eeg raadadka kooxaha si aad u hesho.'   # draft, 2 Dec 2026, to be checked by a Somali speaker
MSG_TEXT$so <- utils::modifyList(MSG_TEXT$en, MSG_TEXT$so)   # any line without Somali uses the English

# Missed places message: each health area's circle by its cumulative geo
# coverage -- green at MISSED_GREEN% or more, yellow at MISSED_YELLOW% or
# more, red below. Chosen 1 Dec 2026 from days 2-3 (175 health areas: median
# 59% on day 2, 76% on day 3), for sending after day 4.
MISSED_GREEN  <- 90
MISSED_YELLOW <- 70
geo_circle <- function(pct) ifelse(is.na(pct), '•', ifelse(round(pct) >= MISSED_GREEN, '\U0001F7E2',
                                   ifelse(round(pct) >= MISSED_YELLOW, '\U0001F7E1', '\U0001F534')))

#' Geocoverage as GTS shows it: a whole percent ("1%" for 0.6%).
fmt_geo <- function(pct) ifelse(is.na(pct), '\u2013', as.character(round(pct)))

#' The district message, written for the health area supervisors who end up
#' reading it (relays forward it as it is, so it names no one): every
#' health area of the district with its status and map link. The same for
#' every recipient in a district. `lang`: 'en' or 'so' (MSG_TEXT).
#' `source` 'gts' (in use): every health area's GTS geocoverage (or "No
#' Vaccine Buddy data received") and its live GTS map; `areas`:
#' data.frame(health_area, geo_pct, has_data, url).
#' `source` 'mymaps' (kept for later): missed places counts, and a Google My
#' Maps map for health areas with missed places; `areas`:
#' data.frame(health_area, n_places, has_data, url).
district_message <- function(district, data_to, areas, lang = 'en', source = 'gts', upto = NA, type = 'checks') {
  t <- MSG_TEXT[[lang]]
  a <- areas[order(areas$health_area), ]
  link <- ifelse(is.na(a$url), t$link_later, a$url)
  days_line <- function() {
    d <- as.Date(data_to)
    if (is.na(upto) || upto <= 1) sprintf(t$day_1, format(d, t$date_format)) else sprintf(t$days_to, as.integer(upto), format(d, t$date_format))
  }
  # Missed places (e.g. for the mop-up day): per health area the GTS targeted
  # areas not yet visited (`missed`, GTS cells minus visited) and its geo
  # coverage, with its GTS map link. Built from wording already in both languages.
  if (type == 'missed' && source == 'gts') {
    n <- if ('missed' %in% names(a)) a$missed else rep(NA_integer_, nrow(a))
    status <- ifelse(!a$has_data %in% TRUE, t$no_gps,
                     paste0(ifelse(is.na(n), '', ifelse(n == 0, t$no_missed, ifelse(n == 1, t$place_1, sprintf(t$places_n, as.integer(n))))),
                            ifelse(is.na(n), '', '\n'), sprintf(t$geo, fmt_geo(a$geo_pct))))
    # the circle replaces the bullet; health areas without data keep the bullet
    blocks <- sprintf('%s *%s*\n%s\n%s', ifelse(a$has_data %in% TRUE, geo_circle(a$geo_pct), '•'), a$health_area, status, link)
    legend <- sprintf('\U0001F7E2 ≥%d%%   \U0001F7E1 %d–%d%%   \U0001F534 <%d%%', MISSED_GREEN, MISSED_YELLOW, MISSED_GREEN - 1, MISSED_YELLOW)
    d <- format(as.Date(data_to), t$date_format)
    gps_line <- if (is.na(upto) || upto <= 1) sprintf(t$gps_day_1, d) else sprintf(t$gps_days_to, as.integer(upto), d)
    return(paste(c(sprintf(t$title_gts, district), gps_line, '', t$intro_missed, '', t$notes_missed, '', legend, '',
                   paste(blocks, collapse = '\n────────\n')), collapse = '\n'))
  }
  # Team checks (ta_send_summary() columns, Send's records from 30 Nov 2026): per health
  # area its reporting, missing teams, cumulative geo coverage, teams working mostly outside
  if ('teams_expected' %in% names(a)) {
    opt <- function(fmt, x) ifelse(is.na(x) | !nzchar(x), NA_character_, sprintf(fmt, x))
    blocks <- vapply(seq_len(nrow(a)), function(i) {
      x <- a[i, ]
      body <- if (!x$has_data %in% TRUE) t$no_gps else c(
        sprintf(t$reporting, x$teams_all_days, x$teams_expected,
                if (x$teams_expected > 0) as.character(round(100 * x$teams_all_days / x$teams_expected)) else '–'),
        opt(t$not_rep, gsub('\\bday ', paste0(t$day_w, ' '), gsub('\\bdays ', paste0(t$days_w, ' '), x$missing))),   # "T3 (day 2)"
        paste0(if (!is.na(x$geo_pct) && x$geo_pct < 25) '\U0001F534 ' else '', sprintf(t$geo_cum, fmt_geo(x$geo_pct))),   # red under 25%
        opt(t$out_dist, x$out_district),
        opt(t$out_ha, x$out_ha))
      paste(c(sprintf('• *%s*', x$health_area), stats::na.omit(body), sprintf(t$map, link[i])), collapse = '\n')
    }, '')
    return(paste(c(
      sprintf(t$title_ta, district),
      days_line(),
      '',
      t$intro_ta,
      '',
      paste(blocks, collapse = '\n────────\n')
    ), collapse = '\n'))
  }
  if (source == 'gts') {
    status <- ifelse(!a$has_data %in% TRUE, t$no_gps, sprintf(t$geo, fmt_geo(a$geo_pct)))
    with_link <- rep(TRUE, nrow(a))
  } else {
    n_txt <- ifelse(a$n_places == 1, t$place_1, sprintf(t$places_n, as.integer(a$n_places)))
    status <- ifelse(!a$has_data %in% TRUE, t$no_gps, ifelse(a$n_places == 0, t$no_missed, n_txt))
    with_link <- a$has_data %in% TRUE & a$n_places > 0
  }
  # One block per health area -- a bullet and its name in bold (WhatsApp
  # *...*), its status, its link -- with a divider line between blocks, so
  # each link sits clearly under its own health area
  line <- ifelse(with_link, sprintf('• *%s*\n%s\n%s', a$health_area, status, link),
                 sprintf('• *%s*\n%s', a$health_area, status))
  line <- paste(line, collapse = '\n────────\n')
  paste(c(
    sprintf(if (source == 'gts') t$title_gts else t$title, district),
    sprintf(t$data_to, format(as.Date(data_to), t$date_format)),
    '',
    if (source == 'gts') t$intro_gts else t$intro,
    '',
    line
  ), collapse = '\n')
}

# Opens Google Maps navigation to the point (the app on phones).
gmaps_nav <- function(lat, lon) sprintf('https://www.google.com/maps/dir/?api=1&destination=%.6f,%.6f', lat, lon)

supervisor_link <- function(token) paste0(sub('/?$', '/', APP_PUBLIC_URL), '?t=', token)

new_token <- function() openssl::rand_bytes(12) |> as.character() |> paste(collapse = '')

# Vaccine Buddy team names as logged ("TABELAHA _HC_T5") made readable
# ("TABELAHA HC T5"); adjuster team-area names pass through unchanged.
team_label <- function(x) ifelse(is.na(x), 'No team', trimws(gsub('[[:space:]]+', ' ', gsub('_', ' ', x))))

.places_n <- function(n) paste(n, ifelse(n == 1, 'place', 'places'))

# WorldPop counts are estimates: show 2 significant figures ("~1,100").
.fmt_n <- function(x) formatC(ifelse(x < 10, round(x), signif(x, 2)), big.mark = ',', format = 'd')

#' places: that health area's missed places (data.frame / sf). Supervisors
#' and teams never see coverage figures or child numbers -- only the missed
#' places, most children first (the numbers are for the admin side only).
#' The operator chooses what goes in: the links come first -- the health
#' area's Google My Maps map (map_link, sending with My Maps), its map to
#' download (pdf_link), the supervisor app (link; NULL leaves it out) --
#' then, with_list, the missed places with a directions link, most
#' children first: all of them, or the first max_list (e.g. the top 5).
#' `attached`: the operator attaches the map (PDF) by hand -- the message
#' says so after the greeting.
supervisor_message <- function(supervisor_name, district, health_area, data_to, places, link = NULL, max_list = Inf,
                               map_link = NULL, pdf_link = NULL, with_list = TRUE, attached = FALSE) {
  head <- c(
    sprintf('Missed places \u2013 %s, %s', health_area, district),
    sprintf('From vaccination team GPS up to %s', format(as.Date(data_to), '%d %b')),
    ''
  )
  if (is.null(places) || nrow(places) == 0) {
    return(paste(c(head, sprintf('Hello %s, no missed places were found in your area. Thank you!', supervisor_name)),
                 collapse = '\n'))
  }
  p <- as.data.frame(sf::st_drop_geometry(places))
  top <- utils::head(p[order(-p$u5_pop), ], max_list)   # most children first
  # Whose place it is: the mapped team area, else the team that passed closest
  team_line <- ifelse(is.na(top$assigned_team), '',
                      ifelse(top$team_source %in% 'team area', sprintf('\nTeam area: %s', team_label(top$assigned_team)),
                             sprintf('\nTeam that passed closest: %s', team_label(top$assigned_team))))

  paste(c(
    head,
    sprintf('Hello %s, based on Vaccine Buddy data, there %s %s in your area that vaccination teams did not visit.',
            supervisor_name, if (nrow(p) == 1) 'is' else 'are', .places_n(nrow(p))),
    if (attached) 'The map of these missed places is attached.',
    if (!is.null(map_link)) c('', '*Map of all missed places:*', map_link),
    if (!is.null(pdf_link)) c('', '*Map to download:*', pdf_link),
    if (!is.null(link)) c('', '*Assign the places to your teams:*', link),
    if (with_list) c('', '*Missed places* (tap a link for directions)',
                     sprintf('%d. %s%s\n%s', top$place_no, top$label, team_line, gmaps_nav(top$lat, top$lon)),
                     if (nrow(p) > nrow(top)) sprintf('...and %d more', nrow(p) - nrow(top)))
  ), collapse = '\n')
}

#' A team's list, for the supervisor to forward to that team leader.
#' `team` is the team area name, or NULL for places the supervisor picked.
#' `link` opens the supervisor page on just these places (map + mark done).
team_message <- function(team, health_area, places, link) {
  p <- places[order(places$place_no), ]
  paste(c(
    if (is.null(team)) sprintf('Missed places for your team – %s', health_area)
    else sprintf('Missed places – %s, %s', team_label(team), health_area),
    'Please go back to each place and vaccinate every child under 5. Tap a link for directions:',
    '',
    sprintf('%d. %s\n%s', p$place_no, p$label, gmaps_nav(p$lat, p$lon)),
    '',
    'Map of all places (mark each one done when finished):',
    link
  ), collapse = '\n')
}
