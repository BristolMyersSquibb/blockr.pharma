# The cohort, as data.
#
# The patient profile carries its whole cohort (pp_pick_subject() attaches it
# as `attr(, "pp_cohort")`), but until now nothing read it as a LIST: the
# picker took ids and labels, and the exhibit path re-rendered every patient
# in full. The sidebar cohort list needs a third shape -- one ROW per patient,
# a handful of scalars plus the marks a 176px band can draw.
#
# Two functions, deliberately separate:
#
#   pp_cohort_frame()  -- the seam. Cohort dm in, one row per patient out, as
#                         a plain data frame. This is what the download
#                         writes, and what a fancier column set later
#                         replaces. It knows nothing about drawing.
#   pp_cohort_marks()  -- the per-patient event geometry the band needs
#                         (AE intervals by grade, treatment end), which is a
#                         list column's worth of data and has no place in a
#                         downloadable table.
#
# Keeping them apart is what lets the download get more advanced (picked
# panels, per-measure reductions -- see the spec) without touching the
# sidebar, and the band get richer without widening the export.

# The strip's height in px, and it is not one number.
#
# A severity strip is COLOUR: it reads at 8px, and the grey behind it is the
# treatment window -- the stretch with no colour on it is the time this
# patient had no event, which is most of the picture and the reason the
# coloured spans mean anything.
#
# A value line is AMPLITUDE: the height IS the reading. Its grey box says
# nothing the row does not already say, since every row starts and ends at
# the same day and the scale the line is drawn against is not the box. So the
# box goes, the line takes the row's free height instead of a rectangle
# inside it, and the reference limit stays as a hairline -- the one
# horizontal a reader actually wants.
#
# Measured on the running app: the median line used 6.9px of the old band's
# 12. At 30px it uses 16.6, and the row grew by two pixels to hold it.
pp_cohort_band_h_spans <- 8L
pp_cohort_band_h_series <- 30L
# The overview strip: a 2px exposure line and a 1px gap over the 8px AEs.
pp_cohort_band_h_overview <- 11L
pp_cohort_expo_h <- 2L
pp_cohort_expo_gap <- 1L

# Kept for the callers that predate the split; a strip of unknown kind is a
# spans one, which is what every non-findings panel declares.
pp_cohort_band_h <- pp_cohort_band_h_spans

#' The strip height a band of this kind is drawn at
#' @param kind `"series"`, `"spans"` or `"none"`.
#' @param overview Whether the spans band is the overview's, with its
#'   exposure line on top.
#' @noRd
pp_cohort_band_h_for <- function(kind, overview = FALSE) {
  if (identical(kind, "series")) return(pp_cohort_band_h_series)
  if (isTRUE(overview)) pp_cohort_band_h_overview else pp_cohort_band_h_spans
}

#' One row per patient in the cohort
#'
#' The cohort as a flat table: the ADSL facts a clinician scans and exports.
#' This is the whole contract behind the sidebar list and the cohort
#' download, so a study wanting different columns replaces this one function.
#'
#' Every column is optional except `USUBJID` and `SUBJID` (the shown id, see
#' [pp_subject_label()]). A study missing `AGE` gets a
#' frame without an age column rather than a column of `NA`, so the download
#' never implies data that is not there.
#'
#' @param dm_obj A normalized `dm` (see [pp_normalize_dm()]).
#' @param roles Resolved roles (see `pp_resolve_roles()`), for the arm and
#'   arm-code columns.
#' @return A data frame, one row per subject, in cohort order. Zero rows
#'   (with the `USUBJID` column) when the dm carries no subjects.
#' @noRd
pp_cohort_frame <- function(dm_obj, roles = NULL) {

  ids <- pp_subject_ids(dm_obj)
  if (!length(ids)) {
    return(data.frame(USUBJID = character(), SUBJID = character(),
                      stringsAsFactors = FALSE))
  }

  tbls <- dm::dm_get_tables(dm_obj)
  adsl <- as.data.frame(tbls[[pp_subject_tbl_name(names(tbls))]])
  # One ADSL row per subject by construction; do not trust it. Taking the
  # first row per id is what keeps a duplicated ADSL from misaligning every
  # column against the ids (same guard as pp_subject_choices()).
  at <- match(ids, as.character(adsl$USUBJID))

  # SUBJID is the id the list, the title and the download show; USUBJID is
  # the key everything else matches on. See pp_subject_label().
  out <- data.frame(USUBJID = ids, SUBJID = pp_subject_label(adsl, ids),
                    stringsAsFactors = FALSE)

  take <- function(out, col, name = col) {
    if (is.null(col) || !col %in% colnames(adsl)) return(out)
    out[[name]] <- adsl[[col]][at]
    out
  }

  roles <- roles %||% list()
  out <- take(out, roles$arm, "ARM")
  out <- take(out, roles$arm_code, "ARMCD")
  out <- take(out, "SEX")
  out <- take(out, "AGE")
  out <- take(out, "TRTSDT")
  out <- take(out, "TRTEDT")
  # Days on treatment: derived when both dates are there, because it is the
  # number a reader wants and the two dates are the number they would have
  # to subtract themselves.
  if (all(c("TRTSDT", "TRTEDT") %in% names(out))) {
    out$TRTDURD <- as.numeric(
      as.Date(out$TRTEDT) - as.Date(out$TRTSDT)
    ) + 1
  }
  out <- take(out, "EOSSTT")
  out <- take(out, "RFENDT")
  out <- take(out, "DCSREAS")
  out <- take(out, "DTHFL")
  out <- take(out, "DTHDT")

  ae <- pp_cohort_ae_summary(tbls, ids, roles$severity)
  if (!is.null(ae)) {
    out$AE_N <- ae$n
    out$AE_WORST <- ae$worst
  }

  rownames(out) <- NULL
  out
}

#' Per-patient AE count and worst severity
#'
#' `NULL` when there is no adae, which is the difference between "this study
#' has no AE data" and "this patient had none" -- the first drops the columns,
#' the second is a zero.
#'
#' @section One pass over adae, not one per patient:
#' This used to scan the whole AE table once per subject
#' (`vapply(ids, function(id) sum(sub == id))`, twice over), which is
#' `length(ids) * nrow(adae)` comparisons: at 1251 patients and 31k AE rows
#' that is 39 million, and it measured 0.32s -- most of the cohort frame's
#' cost, growing with the PRODUCT of the two. Matching the subjects into the
#' cohort once and reducing by that index is the same answer in one pass.
#'
#' `pp_sev_rank()` is likewise called once on the whole severity column
#' rather than once per patient on their slice.
#' @noRd
pp_cohort_ae_summary <- function(tbls, ids, sev_col = NULL) {

  if (!"adae" %in% names(tbls)) return(NULL)

  adae <- as.data.frame(tbls[["adae"]])
  if (!"USUBJID" %in% colnames(adae)) return(NULL)

  # Every AE row's position in the cohort; NA for a row belonging to nobody
  # we are listing (an adae wider than the cohort is normal after a
  # drill-down narrows the subjects).
  at <- match(as.character(adae$USUBJID), ids)
  keep <- !is.na(at)
  at <- at[keep]

  n <- tabulate(at, nbins = length(ids))

  worst <- rep(NA_character_, length(ids))
  if (!is.null(sev_col) && sev_col %in% colnames(adae)) {
    sev <- as.character(adae[[sev_col]])[keep]
    ok <- !is.na(sev) & nzchar(sev)
    if (any(ok)) {
      # Grades order numerically, words by the severity vocabulary. Anything
      # unranked sorts last rather than winning by accident.
      rank <- pp_sev_rank(sev[ok])
      i <- at[ok]
      v <- sev[ok]
      # The worst per patient, without splitting the frame: sort by
      # (patient, rank) and take each patient's last row. The descending
      # position is what keeps this identical to the `which.max` it replaces
      # -- two values can share a rank ("3" and "SEVERE" both rank 3, and
      # everything unranked shares 0), and which.max takes the FIRST of them.
      o <- order(i, rank, -seq_along(i))
      last <- !duplicated(i[o], fromLast = TRUE)
      worst[i[o][last]] <- v[o][last]
    }
  }

  list(n = as.integer(n), worst = worst)
}

#' Rank severity values so "worst" means worst
#'
#' Numeric grades rank by their value, the word vocabulary by its own order.
#' Unknown values rank 0, so they never beat a real severity.
#'
#' Vectorised, because it is called on a whole AE severity column (31k rows on
#' a large study) rather than on one patient's handful.
#' @noRd
pp_sev_rank <- function(x) {
  s <- toupper(trimws(as.character(x)))
  words <- c(MILD = 1, MODERATE = 2, SEVERE = 3)
  out <- rep(0, length(s))
  num <- grepl("^[0-9]+$", s)
  out[num] <- as.numeric(s[num])
  hit <- !num & s %in% names(words)
  out[hit] <- unname(words[s[hit]])
  out
}

#' Event geometry for the cohort band
#'
#' What the 176px band draws, per patient: adverse events as intervals on the
#' study-day axis with their severity, and the treatment end day for the
#' milestone. Study days, never dates -- the band's whole point is that every
#' patient sits on ONE axis, and a date axis would put a 2019 patient and a
#' 2021 patient in different halves of the same strip.
#'
#' Patients whose events carry no usable day are returned with no events
#' rather than dropped: an empty band is a legitimate reading, a missing row
#' is not.
#'
#' @section The pre-treatment floor:
#' Study days go negative, and ADaM occurrence data carries medical history
#' among them: pharmaverseadam has AE onsets at day -13469. An axis honest
#' enough to include that would squeeze every on-study event into a sliver at
#' the right edge of all 254 rows. The profile solved this once already --
#' [pp_clip_prestudy()] floors the timeline 30 days before treatment start
#' unless the user opts into the full history -- and the band follows the same
#' rule, in study days: the axis floors at `-prestudy_days`, an event
#' straddling the floor enters from the left edge, and only an event entirely
#' before it drops out.
#'
#' Before this the axis simply started at day 0, so a pre-treatment event was
#' drawn at the wrong place or not at all, and the list disagreed with the
#' panel it opens.
#'
#' @param dm_obj A normalized `dm`.
#' @param roles Resolved roles, for the column the band's `color` names.
#' @param prestudy_days How far before treatment start the axis may reach.
#'   `Inf` for the full history (the block passes this when the user turns
#'   the profile's Pre-treatment toggle on, so the two agree).
#' @param band What to draw, from [pp_band_spans()] / [pp_band_series()].
#'   Defaults to the adverse-event band the sidebar drew before it followed
#'   the panels. `NULL` explicitly means nothing is drawable and every row
#'   gets an empty track.
#' @param picks The driving panel's find picks, or `NULL`. Only a spans band
#'   declaring `search` columns reads them; the strip then paints the same
#'   subset the panel is showing, and `hits` reports how many of each
#'   patient's records matched.
#' @return `list(kind, day0, days, subjects, hits, ...)` -- the axis bounds in
#'   study days and a named list, one entry per USUBJID. A `"spans"` band
#'   gives each subject `list(events = data.frame(start, end, value),
#'   n_levels, trt_end)`, `value` from the column the band's `color` role
#'   names and `n_levels` the distinct values of it across ALL the patient's
#'   records (the filter does not change what a colour means);
#'   a `"series"` band gives `list(series = data.frame(day, value), trt_end)`
#'   and the result carries the shared value scale (`vlo`, `vhi`) and the
#'   reference limit the rows draw against.
#' @noRd
pp_cohort_marks <- function(dm_obj, roles = NULL, prestudy_days = 30,
                            band = pp_band_ae(), picks = NULL) {

  ids <- pp_subject_ids(dm_obj)
  empty <- list(kind = "none", day0 = 0, days = 1,
                subjects = stats::setNames(list(), character()))
  if (!length(ids) || is.null(band)) return(empty)

  tbls <- dm::dm_get_tables(dm_obj)
  roles <- roles %||% list()

  adsl <- as.data.frame(tbls[[pp_subject_tbl_name(names(tbls))]])
  at <- match(ids, as.character(adsl$USUBJID))
  trt_end <- if (all(c("TRTSDT", "TRTEDT") %in% colnames(adsl))) {
    as.numeric(as.Date(adsl$TRTEDT[at]) - as.Date(adsl$TRTSDT[at])) + 1
  } else {
    rep(NA_real_, length(ids))
  }

  # The anchor each date is measured from, aligned to the SOURCE TABLE's
  # rows. Same column the panels anchor on (the `timeline` role, TRTSDT by
  # convention).
  ref_col <- roles$timeline %||% "TRTSDT"
  src_ref <- NULL
  if (band$table %in% names(tbls) && ref_col %in% colnames(adsl)) {
    src_sub <- as.character(as.data.frame(tbls[[band$table]])$USUBJID)
    if (!is.null(src_sub)) {
      src_ref <- pp_as_date(adsl[[ref_col]])[
        match(src_sub, as.character(adsl$USUBJID))
      ]
    }
  }

  if (identical(band$kind, "series")) {
    return(pp_cohort_series_marks(tbls, band, ids, trt_end, ref = src_ref,
                                  prestudy_days = prestudy_days))
  }

  color_col <- if (!is.null(band$color)) roles[[band$color]]
  ev <- pp_cohort_span_events(tbls, band, color_col, ref = src_ref,
                              picks = picks)
  n_levels <- pp_cohort_level_counts(tbls[[band$table]], color_col, ids)
  # How many of this patient's records the filter kept, before the axis
  # clipping below drops any -- the count answers "who had this", which is a
  # fact about the records and not about what fits on the strip.
  hits <- if (length(pp_find_picks(picks))) {
    as.integer(tabulate(match(ev$subject, ids), nbins = length(ids)))
  }

  # The floor, in study days. Day 1 is treatment start and there is no day 0,
  # so 30 days before it is day -30.
  floor_day <- if (is.finite(prestudy_days)) -abs(prestudy_days) else -Inf

  # Only events entirely before the floor drop out; one straddling it enters
  # from the left edge. Same rule pp_clip_prestudy() states for the panel.
  keep <- is.infinite(floor_day) | ev$end >= floor_day | ev$open
  ev <- lapply(ev, function(x) x[keep])
  ev$start <- pmax(ev$start, floor_day)

  # ONE axis for every row, so the rows compare. The bounds are the widest
  # anything reaches, floored below. Open-ended events are excluded from the
  # maximum and then stretched to it -- including them would be circular,
  # since where they end IS the axis.
  # Last contact, per patient, in study days: where an ongoing record ends.
  lc_day <- pp_cohort_last_contact_day(adsl, at, ref_col, trt_end)

  # The overview's strip adds the exposure line and death (pp_band_overview()).
  overview <- isTRUE(band$overview)
  expo <- if (overview) {
    pp_cohort_expo(tbls, ids, adsl, at, ref_col, trt_end)
  }
  death <- if (overview) {
    pp_cohort_death_day(tbls, ids, adsl, at, ref_col)
  } else {
    rep(NA_real_, length(ids))
  }
  expo_ends <- if (overview) unlist(lapply(expo, `[[`, "end")) else numeric()

  day0 <- suppressWarnings(min(c(ev$start, 1), na.rm = TRUE))
  if (!is.finite(day0)) day0 <- 0
  days <- suppressWarnings(max(c(trt_end, ev$end, ev$start, lc_day,
                                 expo_ends, death, 1), na.rm = TRUE))
  if (!is.finite(days) || days <= day0) days <- day0 + 1

  # An event with no end date is ONGOING, and runs to the end of THAT
  # PATIENT'S timeline -- not to the end of the cohort axis.
  #
  # This is where the band and the panel disagreed. pp_gantt_open_end() ends
  # an open bar at the patient's own axis end, because the panel is drawn on
  # one patient's time range. The band shares one axis across the cohort, so
  # stretching an open event to THAT end paints it across every day the
  # longest-treated patient in the study was on it. Patient 701-1047 has two
  # ongoing MILD events from day 23 and two MODERATE ones on day 1: the panel
  # showed the mild pair ending at day 55, the band painted them to day 212
  # and 47 of 60 bins came out mild, burying the moderate. Same data, two
  # different-looking patients.
  #
  # That end is last contact (ADSL LSTALVDT, else the last dose), as the
  # panels and the patient timeline end an ongoing record; the patient's last
  # data day where neither is known.
  own_end <- pp_cohort_subject_end(tbls, ids, trt_end, ev)
  has_lc <- !is.na(lc_day)
  own_end[has_lc] <- lc_day[has_lc]
  at_open <- match(ev$subject[ev$open], ids)
  ev$end[ev$open] <- pmax(own_end[at_open], ev$start[ev$open])
  # A patient whose own end is unknowable keeps the axis end: an open event
  # with nothing to bound it really does run off the far side.
  ev$end[ev$open & is.na(ev$end)] <- days

  subjects <- lapply(seq_along(ids), function(i) {
    keep <- ev$subject == ids[[i]]
    list(
      events = data.frame(
        start = ev$start[keep], end = ev$end[keep], value = ev$value[keep],
        stringsAsFactors = FALSE
      ),
      n_levels = n_levels[[i]],
      trt_end = trt_end[[i]],
      expo = if (overview) expo[[i]],
      death = death[[i]]
    )
  })
  names(subjects) <- ids

  list(kind = "spans", overview = overview, day0 = day0, days = days,
       subjects = subjects,
       hits = if (!is.null(hits)) stats::setNames(hits, ids))
}

#' The last study day each patient has any data for
#'
#' The band's per-patient bound for an ongoing event, and the cheap stand-in
#' for what the panel computes exactly. `pp_compute_time_range()` scans every
#' table's date and day columns for ONE patient at a time, which is the right
#' answer and the wrong cost at 300 rows; this takes the same columns but
#' groups by subject in one pass per table.
#'
#' It reads days only, never dates. The band's axis is in study days, and a
#' date would have to be converted back through the per-patient reference to
#' be comparable -- the lossy round trip pp_xval_pref_day() exists to avoid.
#'
#' @param tbls The dm's tables.
#' @param ids Cohort USUBJIDs.
#' @param trt_end Per-subject treatment end day (same order as `ids`).
#' @param ev Event list from [pp_cohort_span_events()], for the days it already
#'   resolved.
#' @return Numeric, one per id; `NA` where the patient has no usable day.
#' @noRd
pp_cohort_subject_end <- function(tbls, ids, trt_end, ev = NULL) {

  day_cols <- c("ASTDY", "AENDY", "ADY")
  acc <- trt_end

  bump <- function(acc, subject, day) {
    ok <- !is.na(day) & !is.na(subject)
    if (!any(ok)) return(acc)
    at <- match(subject[ok], ids)
    d <- day[ok]
    keep <- !is.na(at)
    if (!any(keep)) return(acc)
    # max per subject, without splitting the frame
    o <- order(at[keep], d[keep])
    a <- at[keep][o]
    v <- d[keep][o]
    last <- !duplicated(a, fromLast = TRUE)
    acc[a[last]] <- pmax(acc[a[last]], v[last], na.rm = TRUE)
    acc
  }

  for (nm in names(tbls)) {
    tbl <- as.data.frame(tbls[[nm]])
    if (!"USUBJID" %in% colnames(tbl)) next
    sub <- as.character(tbl$USUBJID)
    for (col in intersect(day_cols, colnames(tbl))) {
      acc <- bump(acc, sub, suppressWarnings(as.numeric(tbl[[col]])))
    }
  }

  # Events already resolved (an open one contributes its start, which is the
  # least it can be).
  if (!is.null(ev) && length(ev$subject)) {
    acc <- bump(acc, ev$subject, ev$start)
    acc <- bump(acc, ev$subject, ev$end)
  }

  acc
}

#' Last contact per patient, in study days
#'
#' ADSL `LSTALVDT`, else the last dose: [pp_last_contact()] for the cohort.
#'
#' @param adsl ADSL; `at` its row per patient.
#' @param ref_col The timeline anchor column (`TRTSDT`).
#' @param trt_end Each patient's last dose day.
#' @return Numeric study days, `NA` where unknown.
#' @noRd
pp_cohort_last_contact_day <- function(adsl, at, ref_col, trt_end) {
  ref <- if (ref_col %in% colnames(adsl)) adsl[[ref_col]][at]
  lc <- if ("LSTALVDT" %in% colnames(adsl) && !is.null(ref)) {
    pp_date_to_day(adsl$LSTALVDT[at], ref)
  } else {
    rep(NA_real_, length(at))
  }
  ifelse(is.na(lc), trt_end, lc)
}

#' Each patient's exposure, as day intervals
#'
#' The overview strip's one exposure line: every study-drug period of ADEX,
#' whatever the drug, merged where they touch, so the line breaks only where
#' no drug was given at all. A period without an end stops at the last dose.
#' A patient without ADEX records is exposed from day 1 to the last dose
#' (ADSL `TRTSDT` to `TRTEDT`).
#'
#' @param tbls The dm's tables; `adsl`, `at`, `ref_col` and `trt_end` as in
#'   [pp_cohort_last_contact_day()].
#' @param ids The patients.
#' @return A list, one `list(start, end)` of study days per patient.
#' @noRd
pp_cohort_expo <- function(tbls, ids, adsl, at, ref_col, trt_end) {
  out <- lapply(trt_end, function(te) {
    if (is.finite(te)) list(start = 1, end = te)
    else list(start = numeric(), end = numeric())
  })
  ex <- tbls[["adex"]]
  if (is.null(ex) || !"USUBJID" %in% colnames(ex)) return(out)
  ex <- as.data.frame(ex)
  k <- match(as.character(ex$USUBJID), ids)
  ex <- ex[!is.na(k), , drop = FALSE]
  k <- k[!is.na(k)]
  if (!nrow(ex)) return(out)
  ref <- if (ref_col %in% colnames(adsl)) adsl[[ref_col]][at][k]
  day <- function(day_col, date_col) {
    native <- if (day_col %in% colnames(ex)) {
      suppressWarnings(as.numeric(ex[[day_col]]))
    } else {
      rep(NA_real_, nrow(ex))
    }
    derived <- if (!is.null(ref) && date_col %in% colnames(ex)) {
      pp_date_to_day(ex[[date_col]], ref)
    } else {
      rep(NA_real_, nrow(ex))
    }
    ifelse(is.na(native), derived, native)
  }
  s <- day("ASTDY", "ASTDT")
  e <- day("AENDY", "AENDT")
  e <- ifelse(is.na(e), trt_end[k], e)
  e <- pmax(e, s, na.rm = TRUE)
  ok <- !is.na(s)
  if (!any(ok)) return(out)
  # ADaM ADEX repeats each period once per parameter.
  d <- unique(data.frame(k = k[ok], s = s[ok], e = e[ok]))
  d <- d[order(d$k, d$s, d$e), , drop = FALSE]
  # Merge per patient: a period that starts by the day after the running end
  # continues the line.
  grp <- integer(nrow(d))
  g <- 0L
  run_k <- -1L
  run_e <- -Inf
  for (j in seq_len(nrow(d))) {
    if (d$k[[j]] != run_k || d$s[[j]] > run_e + 1) {
      g <- g + 1L
      run_k <- d$k[[j]]
      run_e <- d$e[[j]]
    } else {
      run_e <- max(run_e, d$e[[j]])
    }
    grp[[j]] <- g
  }
  ms <- as.vector(tapply(d$s, grp, min))
  me <- as.vector(tapply(d$e, grp, max))
  mk <- as.vector(tapply(d$k, grp, `[`, 1L))
  for (i in unique(mk)) {
    sel <- mk == i
    out[[i]] <- list(start = ms[sel], end = me[sel])
  }
  out
}

#' Each patient's day of death, in study days
#'
#' ADSL `DTHDT`, else the end of a fatal AE (`AESDTH`), as
#' [pp_death_at()] reads it for one patient.
#'
#' @inheritParams pp_cohort_expo
#' @return Numeric study days, `NA` for no death to draw.
#' @noRd
pp_cohort_death_day <- function(tbls, ids, adsl, at, ref_col) {
  ref <- if (ref_col %in% colnames(adsl)) adsl[[ref_col]][at]
  out <- if ("DTHDT" %in% colnames(adsl) && !is.null(ref)) {
    pp_date_to_day(adsl$DTHDT[at], ref)
  } else {
    rep(NA_real_, length(ids))
  }
  ae <- tbls[["adae"]]
  if (is.null(ae) || !all(c("USUBJID", "AESDTH") %in% colnames(ae))) {
    return(out)
  }
  ae <- as.data.frame(ae)
  f <- which(aet_flag(ae$AESDTH))
  if (!length(f)) return(out)
  k <- match(as.character(ae$USUBJID[f]), ids)
  native <- if ("AENDY" %in% colnames(ae)) {
    suppressWarnings(as.numeric(ae$AENDY[f]))
  } else {
    rep(NA_real_, length(f))
  }
  derived <- if ("AENDT" %in% colnames(ae) && !is.null(ref)) {
    pp_date_to_day(ae$AENDT[f], ref[k])
  } else {
    rep(NA_real_, length(f))
  }
  d <- ifelse(is.na(native), derived, native)
  use <- !is.na(k) & !is.na(d) & !duplicated(k)
  fill <- is.na(out[k[use]])
  out[k[use][fill]] <- d[use][fill]
  out
}

#' Convert an analysis date to an ADaM study day
#'
#' Day 1 is the reference (treatment start) and there is no day 0: the day
#' before is -1. The inverse of what [pp_day_to_x()] undoes on the way out.
#'
#' @param date Dates.
#' @param ref Reference dates, recycled against `date`.
#' @return Numeric study days, `NA` where either side is missing.
#' @noRd
pp_date_to_day <- function(date, ref) {
  d <- pp_as_date(date)
  r <- pp_as_date(ref)
  delta <- as.numeric(d - r)
  ifelse(is.na(delta), NA_real_, ifelse(delta >= 0, delta + 1, delta))
}

#' A band's records as day intervals
#'
#' A missing end is reported as `open`, not resolved here: it means ongoing,
#' and an ongoing event runs to the end of the axis, which this function does
#' not know. [pp_cohort_marks()] closes them once the axis is fixed.
#'
#' @section Days, or dates converted to days:
#' The band's axis is in study days, so this preferred `ASTDY`/`AENDY` and
#' returned NOTHING when they were absent -- every band an empty track, on a
#' study whose profile panels drew the same events perfectly. The panels do
#' not have this problem because the AE gantt picks its source by MODE
#' (`viz-ae-gantt.R`): in the default date mode it reads `ASTDT`/`AENDT` and
#' never looks at a day column at all.
#'
#' A study that ships analysis dates and no analysis days is entirely
#' ordinary, so the day column is now a preference rather than a requirement.
#' Absent, the dates are converted against the patient's own timeline anchor
#' -- the `timeline` role, `TRTSDT` by convention, which is the same
#' reference `pp_compute_ref_ms()` gives the panels.
#'
#' The native day still wins where both exist, for the reason
#' `pp_xval_pref_day()` gives: a study's own derived day is authoritative, and
#' re-deriving it from dates is a lossy round trip past the same anchor.
#'
#' @param band The [pp_band_spans()] declaration naming the table, the day /
#'   date column pairs and the columns a search matches.
#' @param picks The driving panel's pick list, or `NULL`. Filters the records
#'   before anything is measured, so the strip and the panel show one subset.
#' @param ref Per-row reference dates (the patient's treatment start), or
#'   `NULL`. Only consulted when a day column is missing.
#' @noRd
pp_cohort_span_events <- function(tbls, band, color_col = NULL, ref = NULL,
                                  picks = NULL) {

  none <- list(subject = character(), start = numeric(), end = numeric(),
               value = character(), open = logical())
  if (!band$table %in% names(tbls)) return(none)

  adae <- as.data.frame(tbls[[band$table]])
  if (!"USUBJID" %in% colnames(adae)) return(none)

  # The panel's filter, applied to the same records the panel filters. Only
  # the columns the band declares are matched, and only the ones the study
  # actually carries -- a study without AEHLT is not a study whose search is
  # broken. Dropping every row here is a legitimate answer: it means this
  # patient had none of what was asked for, and the empty track says so.
  if (length(pp_find_picks(picks)) && length(band$search %||% character())) {
    hit <- pp_find_match(adae, picks, band$search)
    adae <- adae[hit, , drop = FALSE]
    ref <- if (!is.null(ref)) ref[hit]
    if (!nrow(adae)) return(none)
  }

  # The study's own day, else the date converted against this patient's
  # anchor. Coalesced PER ROW, not per column: a day column that exists but
  # is only partly populated is common, and preferring it wholesale silently
  # dropped every record it had no value for -- while the panel, reading
  # dates, drew all of them. That is the shape of the disagreement this
  # whole function exists to avoid.
  day_of <- function(day_col, date_col) {
    native <- if (day_col %in% colnames(adae)) {
      suppressWarnings(as.numeric(adae[[day_col]]))
    } else {
      rep(NA_real_, nrow(adae))
    }
    derived <- if (!is.null(ref) && date_col %in% colnames(adae)) {
      pp_date_to_day(adae[[date_col]], ref)
    } else {
      rep(NA_real_, nrow(adae))
    }
    ifelse(is.na(native), derived, native)
  }

  start <- day_of(band$start[[1L]], band$start[[2L]])
  end <- day_of(band$end[[1L]], band$end[[2L]])
  if (all(is.na(start))) return(none)
  # An end before the start is data we cannot draw; treat it as no end at
  # all rather than as a backwards bar.
  #
  # A record with no start at all is dropped below (`keep`), but it must not
  # make `open` NA on the way there: `end[open] <- start[open]` is a
  # subscripted assignment, and R stops with "NAs are not allowed in
  # subscripted assignments" the moment the index carries one alongside a
  # TRUE. Concomitant medications are where this bites -- a med the patient
  # cannot date the start of but stopped on a known day is ordinary CM data,
  # and every CM table also has ongoing records to supply the TRUE.
  open <- is.na(end) | (!is.na(start) & end < start)
  end[open] <- start[open]

  value <- if (identical(band$color, "started")) {
    # Started before or on treatment, as the con-med panel colours it: on or
    # after day 1 (pp_cm_started_on()).
    names(PP_CM_STARTED)[ifelse(!is.na(start) & start < 1, 1L, 2L)]
  } else if (!is.null(color_col) && color_col %in% colnames(adae)) {
    as.character(adae[[color_col]])
  } else {
    rep(NA_character_, nrow(adae))
  }

  keep <- !is.na(start)
  # Severity paints worst last, as the overview's AE lane draws it, so a
  # grade 3 is not buried under the milder events the table lists after it.
  # A stable order: equal grades keep the table's order.
  if (identical(band$color, "severity")) {
    keep <- which(keep)
    keep <- keep[order(pp_sev_rank(value[keep]))]
  }
  list(subject = as.character(adae$USUBJID)[keep], start = start[keep],
       end = end[keep], value = value[keep], open = open[keep])
}

#' Distinct colour values per patient
#'
#' How many different values of the band's colour column each patient's
#' records carry, counted over the whole source table: a panel search
#' narrows what the strip draws, not what a colour means for that patient.
#' Blank and missing values do not count, the same as in
#' [pp_indc_scale_colors()].
#'
#' @param tbl The band's source table, or `NULL`.
#' @param col The colour column, or `NULL`.
#' @param ids Cohort USUBJIDs.
#' @return An integer vector aligned to `ids`; all zero when there is nothing
#'   to count.
#' @noRd
pp_cohort_level_counts <- function(tbl, col, ids) {
  none <- integer(length(ids))
  if (is.null(tbl) || is.null(col)) return(none)
  tbl <- as.data.frame(tbl)
  if (!all(c("USUBJID", col) %in% colnames(tbl))) return(none)
  v <- as.character(tbl[[col]])
  ok <- !is.na(v) & nzchar(trimws(v))
  pairs <- unique(data.frame(s = as.character(tbl$USUBJID)[ok], v = v[ok]))
  as.integer(tabulate(match(pairs$s, ids), nbins = length(ids)))
}

#' Per-subject value series for the cohort band
#'
#' The series band's answer to [pp_cohort_span_events()]: one parameter's
#' values per patient, on the same study-day axis every other band uses.
#'
#' @section One scale, clipped:
#' The rows are only worth comparing if they share a y scale, and a shared
#' scale is at the mercy of its tail: one patient whose ALT reaches ten times
#' the upper limit sets the ceiling and flattens the 250 patients who stayed
#' in range into the bottom of the strip. Per-row scaling is the other
#' extreme and has its own cost: it makes every patient look equally
#' eventful, and it puts the reference limit at a different height in every
#' row.
#'
#' The range is the cohort's MIN TO MAX, and that is a change of mind. It was
#' the 10th to 90th percentile, on the argument that amplitude is what the
#' strip is for and a tick at the edge says so where a flat line says
#' nothing. Measured against the study, the argument did not hold: 131 of
#' 254 patients had a value clipped to an edge, and eight sat entirely
#' outside the scale and drew a flat line along the top -- a picture that
#' says "this patient did not move" about a patient whose albumin ran 44 to
#' 49. Half a list of ticks is not a scale describing the data.
#'
#' Min to max cannot draw anything false, and the amplitude it costs was
#' bought back elsewhere: the strip went from 13px to 30px when the grey box
#' behind it went (see `pp_cohort_band_h_series`). What a reader gives up is
#' resolution in the middle, where the two patients at the ends of the study
#' own the band; what they get is a picture that is true for all 254 of them.
#'
#' @param tbls The dm's tables.
#' @param band A [pp_band_series()] declaration.
#' @param ids Cohort USUBJIDs.
#' @param trt_end Per-subject treatment end day (same order as `ids`).
#' @param ref Per-row reference dates, for a study shipping dates and no day.
#' @param prestudy_days How far before treatment start the axis may reach.
#' @return The [pp_cohort_marks()] shape for a series band.
#' @noRd
pp_cohort_series_marks <- function(tbls, band, ids, trt_end, ref = NULL,
                                   prestudy_days = 30) {

  empty <- list(kind = "series", day0 = 0, days = 1, vlo = 0, vhi = 1,
                limit = NA_real_, limit_lo = NA_real_, param = band$param,
                subjects = stats::setNames(
                  lapply(ids, function(i) list(series = NULL, trt_end = NA)),
                  ids
                ))
  if (!band$table %in% names(tbls)) return(empty)

  tbl <- as.data.frame(tbls[[band$table]])
  need <- c("USUBJID", "PARAMCD", band$value)
  if (!all(need %in% colnames(tbl))) return(empty)

  keep <- as.character(tbl$PARAMCD) == band$paramcd
  keep[is.na(keep)] <- FALSE
  if (!any(keep)) return(empty)
  tbl <- tbl[keep, , drop = FALSE]
  ref <- if (!is.null(ref)) ref[keep]

  # The study's own day, else the date against this patient's anchor. Same
  # per-row coalesce pp_cohort_span_events() does, and for the same reason.
  native <- if (band$day %in% colnames(tbl)) {
    suppressWarnings(as.numeric(tbl[[band$day]]))
  } else {
    rep(NA_real_, nrow(tbl))
  }
  derived <- if (!is.null(ref) && band$date %in% colnames(tbl)) {
    pp_date_to_day(tbl[[band$date]], ref)
  } else {
    rep(NA_real_, nrow(tbl))
  }
  day <- ifelse(is.na(native), derived, native)
  value <- suppressWarnings(as.numeric(tbl[[band$value]]))

  floor_day <- if (is.finite(prestudy_days)) -abs(prestudy_days) else -Inf
  ok <- !is.na(day) & !is.na(value) & day >= floor_day
  if (!any(ok)) return(empty)
  subject <- as.character(tbl$USUBJID)[ok]
  day <- day[ok]
  value <- value[ok]

  # The reference RANGE the rows draw against, both ends of it.
  #
  # It was the upper limit alone, and for half the parameters a clinician
  # cares about that is the wrong end: albumin's ceiling is 46 and ten values
  # in 2058 reach it, so the hairline sat a fifth of the way down the strip
  # with every patient underneath. What a reader wants to know is whether
  # this patient is INSIDE the range, which takes both edges -- and it is
  # the same claim the panel chart makes with the same green band.
  #
  # One range for the whole strip, so a per-patient limit column is reduced
  # to its median. Studies that ship a limit varying by patient (age- or
  # sex-adjusted) still get a band in the right neighbourhood, and the panel
  # remains the place where a patient's own limit is stated exactly.
  med_col <- function(nm) {
    if (!nm %in% colnames(tbl)) return(NA_real_)
    v <- stats::median(suppressWarnings(as.numeric(tbl[[nm]][ok])),
                       na.rm = TRUE)
    if (is.finite(v)) v else NA_real_
  }
  limit <- med_col(band$hi)
  limit_lo <- med_col(band$lo)

  # The scale every row shares: the cohort's full range.
  #
  # It was the 10th to 90th percentile, which bought amplitude by throwing
  # the ends away -- and on the study this was measured against that meant
  # 131 of 254 patients had a value clipped to an edge, and EIGHT sat
  # entirely outside the scale and drew a flat line along the top. A flat
  # line is a statement: it says this patient did not move, and for those
  # eight it was false.
  #
  # Min to max cannot say anything false. Every value has a place in the
  # band, no tick has to explain an edge, and a reader who compares two rows
  # is comparing them on one scale that covers the study. It costs
  # amplitude: the two patients at the ends own the band and everyone else
  # draws in the middle of it. That trade was made deliberately -- the
  # 30px strip and the box that went with it bought the room back.
  vlo <- min(value, na.rm = TRUE)
  vhi <- max(value, na.rm = TRUE)
  # A cohort whose values are all one number is a real thing (a flag-like
  # parameter, or a cohort of one); give it a scale rather than a division
  # by zero.
  if (!is.finite(vlo) || !is.finite(vhi) || vhi <= vlo) {
    vlo <- if (is.finite(vlo)) vlo else 0
    vhi <- vlo + 1
  }

  day0 <- suppressWarnings(min(c(day, 1), na.rm = TRUE))
  if (!is.finite(day0)) day0 <- 0
  days <- suppressWarnings(max(c(trt_end, day, 1), na.rm = TRUE))
  if (!is.finite(days) || days <= day0) days <- day0 + 1

  at <- match(subject, ids)
  # Sorted by day within patient, because a line is drawn in the order its
  # points arrive and a findings table is in record order, not visit order.
  o <- order(at, day)
  at <- at[o]
  day <- day[o]
  value <- value[o]

  subjects <- lapply(seq_along(ids), function(i) {
    k <- which(at == i)
    list(
      series = if (length(k)) {
        data.frame(day = day[k], value = value[k], stringsAsFactors = FALSE)
      },
      trt_end = trt_end[[i]]
    )
  })
  names(subjects) <- ids

  # Each patient's highest and lowest, so the list can be ranked by the
  # picture it is drawing. Cheap here -- the values are already in hand and
  # grouped -- and impossible later: the cohort FRAME carries adverse-event
  # facts and knows nothing about a lab parameter.
  hi <- stats::setNames(rep(NA_real_, length(ids)), ids)
  lo <- hi
  ok <- !is.na(at)
  if (any(ok)) {
    hi[unique(at[ok])] <- tapply(value[ok], at[ok], max)
    lo[unique(at[ok])] <- tapply(value[ok], at[ok], min)
  }

  list(kind = "series", day0 = day0, days = days, vlo = vlo, vhi = vhi,
       limit = limit, limit_lo = limit_lo, param = band$param,
       subjects = subjects,
       stat = list(high = hi, low = lo))
}

# ---------------------------------------------------------------------------
# Drawing. The band paints one span per event, later over earlier. A severity
# band is ordered worst last (pp_cohort_span_events()), because the patient
# overview's AE lane draws it that way, and the two have to look alike. Other
# bands keep the order the source table carries.
#
# These are spans, not ticks, so overlapping events overwrite rather than
# stripe, and no binning of the axis is needed.
# ---------------------------------------------------------------------------

#' Severity colour resolver for the cohort band
#'
#' Same colours as everything else that draws severity: the board scale map
#' when it binds the severity column, the package constants otherwise.
#' @param scale_colors Named colour vector from [pp_sev_scale_colors()], or
#'   `NULL`.
#' @return A function of one severity value (and the patient's
#'   [pp_cohort_marks()] entry, unused here) returning a hex colour.
#' @noRd
pp_cohort_sev_color <- function(scale_colors = NULL) {
  function(sev, sub = NULL) {
    s <- as.character(sev)
    if (is.na(s) || !nzchar(s)) return("#9ca3af")
    if (!is.null(scale_colors) && s %in% names(scale_colors)) {
      return(unname(scale_colors[[s]]))
    }
    pp_sev_fallback_color(s)
  }
}

#' Indication colour resolver for the cohort band
#'
#' The medications strip, coloured by the rule the CM panel uses for the same
#' patient: indication colours when [pp_indc_colorable()] says that
#' patient's levels are worth colouring, grey for a record with no
#' indication among them, and [PP_CM_COLOR] for every bar otherwise. The
#' level colours come from resolving the whole cohort at once; blockr.theme
#' keys them by the level, so they are the ones the panel resolves from one
#' patient's subset.
#'
#' @param indc_colors Cohort-wide level -> colour vector from
#'   `pp_indc_scale_colors(per_patient = FALSE)`, or `NULL`.
#' @return A function of one indication value and the patient's
#'   [pp_cohort_marks()] entry, returning a hex colour.
#' @noRd
pp_cohort_indc_color <- function(indc_colors = NULL) {
  function(value, sub = NULL) {
    if (is.null(indc_colors) || !length(indc_colors) ||
          !pp_indc_colorable(sub$n_levels %||% 0L)) {
      return(PP_CM_COLOR)
    }
    v <- as.character(value)
    if (!is.na(v) && v %in% names(indc_colors)) {
      return(unname(indc_colors[[v]]))
    }
    "#9ca3af"
  }
}

#' The colour resolver a band declares
#'
#' Dispatches on the band's `color` role, so the strip colours by what its
#' panel colours by.
#'
#' @param band The driving band, or `NULL`.
#' @param roles Resolved roles.
#' @param map The board scale map.
#' @param dm_obj The cohort's normalized dm.
#' @return A resolver for [pp_cohort_band_geom()].
#' @noRd
pp_cohort_band_color <- function(band, roles, map, dm_obj) {
  switch(band$color %||% "",
    started = function(v, sub = NULL) {
      v <- as.character(v)
      if (!is.na(v) && v %in% names(PP_CM_STARTED)) {
        unname(PP_CM_STARTED[[v]])
      } else {
        unname(PP_CM_STARTED[[2L]])
      }
    },
    indication = pp_cohort_indc_color(
      pp_indc_scale_colors(map, dm_obj, roles$indication, per_patient = FALSE)
    ),
    pp_cohort_sev_color(
      pp_sev_scale_colors(map, dm_obj, roles$severity)
    )
  )
}

#' One patient's band, drawn server-side
#'
#' The reference the client-side painter is checked against, and what a
#' caller outside the sidebar gets. Dispatches on the band's kind: spans are
#' painted one rect per event, a series as one path.
#'
#' Spans are drawn in the order [pp_cohort_span_events()] returns them, later
#' over earlier (severity worst last, the patient overview's AE lane rule), so
#' the strip and the panel agree.
#'
#' @param sub One entry of [pp_cohort_marks()]`$subjects`.
#' @param marks The [pp_cohort_marks()] result `sub` came from: it carries
#'   the shared axis (`day0`, `days`) and, for a series, the shared value
#'   scale. The band is NOT anchored at day zero -- a cohort with
#'   pre-treatment records has a negative `day0`, and assuming otherwise is
#'   what put those records in the wrong place.
#' @param color A resolver from [pp_cohort_band_color()].
#' @param width,height Band geometry in px.
#' @param min_px Narrowest a span may draw. A same-day event is a fraction of
#'   a pixel over a whole study and would vanish; the lane has the same floor
#'   for the same reason.
#' @param smooth Round a series band's corners, following the profile's
#'   Straight / Smooth toggle. Ignored by a spans band.
#' @return An HTML string (an `<svg>`).
#' @noRd
pp_cohort_band_svg <- function(sub, marks, color, width = 176,
                               height = NULL, min_px = 1.5,
                               smooth = TRUE) {

  esc <- function(x) gsub("\"", "&quot;", x, fixed = TRUE)
  h <- height %||% pp_cohort_band_h_for(marks$kind, marks$overview)

  parts <- c(sprintf(
    paste0('<rect x="0" y="0" width="%s" height="%s" rx="2" ',
           'fill="var(--blockr-pharma-cohort-track)"/>'),
    width, h
  ))

  if (identical(marks$kind, "series")) {
    geom <- pp_cohort_series_geom(sub, marks, width, h, smooth)
    # The reference range as a band where both edges are in scale, and as a
    # single rule where only one of them is. Same green the panel chart
    # shades with, because it is the same claim.
    if (!is.na(geom$limit) && !is.na(geom$limit_lo)) {
      parts <- c(parts, sprintf(
        paste0('<rect x="0" y="%s" width="%s" height="%s" ',
               'fill="var(--blockr-pharma-cohort-ref)"/>'),
        geom$limit, width, max(0, geom$limit_lo - geom$limit)
      ))
    } else if (!is.na(geom$limit) || !is.na(geom$limit_lo)) {
      one <- if (is.na(geom$limit)) geom$limit_lo else geom$limit
      parts <- c(parts, sprintf(
        paste0('<line x1="0" y1="%s" x2="%s" y2="%s" ',
               'stroke="var(--blockr-pharma-cohort-limit)" stroke-width="0.75" ',
               'stroke-dasharray="2 2" opacity="0.75"/>'),
        one, width, one
      ))
    }
    if (nzchar(geom$path)) {
      parts <- c(parts, sprintf(
        paste0('<path d="%s" fill="none" ',
               'stroke="var(--blockr-pharma-cohort-line)" stroke-width="1.1" ',
               'stroke-linejoin="round" stroke-linecap="round"/>'),
        geom$path
      ))
    }
    # A single visit is a point, not a line: drawing nothing would be read as
    # "no data", which is a different fact.
    if (length(geom$dot)) {
      parts <- c(parts, sprintf(
        '<circle cx="%s" cy="%s" r="1.6" fill="var(--blockr-pharma-cohort-line)"/>',
        geom$dot[[1L]], geom$dot[[2L]]
      ))
    }
    # A value the shared scale had to clip, ticked at the edge it ran off.
    # Vertical, not horizontal: the reference limit is a horizontal rule and
    # lands in the same neighbourhood whenever the cohort's tail is near it,
    # and two horizontal marks a pixel apart read as one.
    for (cx in geom$clip) {
      parts <- c(parts, sprintf(
        paste0('<line x1="%s" y1="0" x2="%s" y2="2.5" ',
               'stroke="var(--blockr-pharma-cohort-clip)" stroke-width="1.2"/>'),
        cx, cx
      ))
    }
    for (cx in geom$clip_lo) {
      parts <- c(parts, sprintf(
        paste0('<line x1="%s" y1="%s" x2="%s" y2="%s" ',
               'stroke="var(--blockr-pharma-cohort-clip)" stroke-width="1.2"/>'),
        cx, h - 2.5, cx, h
      ))
    }
  } else {
    geom <- pp_cohort_band_geom(sub, marks, color, width, min_px)
    # The overview's strip: the exposure line on top, the AEs below it.
    top <- if (isTRUE(marks$overview)) {
      pp_cohort_expo_h + pp_cohort_expo_gap
    } else {
      0
    }
    if (length(geom$x)) {
      parts <- c(parts, sprintf(
        '<rect x="%s" y="%s" width="%s" height="%s" fill="%s" opacity="0.9"/>',
        geom$x, top, geom$w, h - top, esc(geom$fill)
      ))
    }
    if (length(geom$expo_x)) {
      parts <- c(parts, sprintf(
        paste0('<rect x="%s" y="0" width="%s" height="%s" ',
               'fill="var(--blockr-pharma-cohort-expo)"/>'),
        geom$expo_x, geom$expo_w, pp_cohort_expo_h
      ))
    }
    # Death, as the patient timeline's cross.
    if (!is.na(geom$death)) {
      parts <- c(parts, pp_cohort_cross_svg(geom$death, h / 2))
    }
  }

  paste0(
    '<svg class="pp-pt-band" width="', width, '" height="', h,
    '" viewBox="0 0 ', width, ' ', h,
    '" preserveAspectRatio="none" aria-hidden="true">',
    paste(parts, collapse = ""), '</svg>'
  )
}

#' Where the axis puts a study day
#'
#' The one place the shared x axis is computed, so the SVG, the attribute and
#' both band kinds can never disagree about where a day sits.
#' @noRd
pp_cohort_x_of <- function(marks, width) {
  day0 <- marks$day0 %||% 0
  span <- (marks$days %||% 1) - day0
  if (!is.finite(span) || span <= 0) span <- 1
  function(d) ((d - day0) / span) * width
}

#' A day's x on the strip, or `NA` when it is off the axis
#' @noRd
pp_cohort_day_x <- function(d, marks, width) {
  if (length(d) != 1L || !is.finite(d) || d < (marks$day0 %||% 0) ||
        d > marks$days) {
    return(NA_real_)
  }
  round(pp_cohort_x_of(marks, width)(d), 2)
}

#' The death cross on a strip, as SVG
#'
#' The patient timeline's cross: ink over a ring of the surface colour.
#' The client draws the same (pp-cohort.js).
#' @noRd
pp_cohort_cross_svg <- function(cx, cy, a = 3) {
  d <- sprintf("M%s %sL%s %sM%s %sL%s %s", cx - a, cy - a, cx + a, cy + a,
               cx + a, cy - a, cx - a, cy + a)
  paste0(
    '<path d="', d, '" stroke="var(--blockr-color-bg-surface)" ',
    'stroke-width="4" stroke-linecap="round" fill="none"/>',
    '<path d="', d, '" stroke="var(--blockr-pharma-cohort-ev)" ',
    'stroke-width="1.5" stroke-linecap="round" fill="none"/>'
  )
}

#' The spans band's geometry, before it is drawn
#'
#' Split out of [pp_cohort_band_svg()] so the SVG and the compact attribute
#' the client draws from ([pp_cohort_band_attr()]) can never disagree about
#' where a span sits. Everything about the axis lives here; both callers only
#' format.
#'
#' @section Merging runs of one colour:
#' Consecutive spans of the same colour that touch or overlap are merged
#' into one. This is not a simplification of the picture -- overlapping spans
#' of one colour paint exactly the merged span -- and it is worth doing
#' because a patient's 25 events are mostly one grade: on the measured study
#' it takes the cohort from 32k rects to a fraction of that.
#'
#' Only CONSECUTIVE spans merge, never all spans sharing a colour. The band
#' paints later over earlier, so merging a red across an intervening blue
#' would bury the blue -- which is the bug the worst-wins binning already made
#' once (see the note above this section of the file).
#'
#' @section Plain vectors, and why:
#' This runs once per patient -- 1251 times per render -- so it holds `x`,
#' `w` and `fill` as three vectors and never builds a per-patient data frame.
#' The first cut merged by `rbind`-ing rows onto a growing frame and cost
#' 1.38s over the cohort, more than the SVG it was meant to replace; the same
#' loop over bare vectors costs 0.1s. The colour resolver is likewise called
#' once per DISTINCT severity, not once per event.
#'
#' @inheritParams pp_cohort_band_svg
#' @return `list(x, w, fill, expo_x, expo_w, death)` in px: the AE spans
#'   (parallel, in paint order), the exposure line's pieces and the death
#'   cross's x (`NA` for none). The last three are empty unless the band is
#'   the overview's.
#' @noRd
pp_cohort_band_geom <- function(sub, marks, color, width = 176,
                                min_px = 1.5) {

  x_of <- pp_cohort_x_of(marks, width)

  x <- numeric()
  w <- numeric()
  fill <- character()

  ev <- sub$events
  if (is.data.frame(ev) && nrow(ev)) {
    x0 <- pmax(x_of(ev$start), 0)
    x1 <- pmin(x_of(ev$end), width)
    ww <- pmax(x1 - x0, min_px)
    keep <- which(x0 < width)
    x <- round(x0[keep], 2)
    w <- round(pmin(ww[keep], width - x0[keep]), 2)
    value <- as.character(ev$value)[keep]
    lvl <- unique(value)
    fill <- vapply(lvl, color, character(1L), sub = sub,
                   USE.NAMES = FALSE)[match(value, lvl)]
  }

  n <- length(x)
  if (n > 1L) {
    # Merge consecutive same-colour spans that touch or overlap. Written as a
    # sequential scan because the running extent of the group being built is
    # what the next span is tested against.
    kx <- numeric(n)
    kw <- numeric(n)
    kf <- character(n)
    k <- 1L
    kx[[1L]] <- x[[1L]]
    kw[[1L]] <- w[[1L]]
    kf[[1L]] <- fill[[1L]]
    for (i in seq_len(n)[-1L]) {
      lo <- kx[[k]]
      hi <- lo + kw[[k]]
      # Overlap or touch, in EITHER direction: adae is in record order, not
      # start order, so the next event can perfectly well begin to the left
      # of the one before it. Extending only the right edge silently dropped
      # the part that stuck out on the left -- 10 of 254 patients on
      # safetyData painted differently before this was two-sided.
      if (fill[[i]] == kf[[k]] && x[[i]] <= hi && x[[i]] + w[[i]] >= lo) {
        start <- min(lo, x[[i]])
        end <- min(max(hi, x[[i]] + w[[i]]), width)
        kx[[k]] <- start
        kw[[k]] <- round(end - start, 2)
      } else {
        k <- k + 1L
        kx[[k]] <- x[[i]]
        kw[[k]] <- w[[i]]
        kf[[k]] <- fill[[i]]
      }
    }
    x <- kx[seq_len(k)]
    w <- kw[seq_len(k)]
    fill <- kf[seq_len(k)]
  }

  x_of <- pp_cohort_x_of(marks, width)
  ex <- sub$expo
  expo_x <- numeric()
  expo_w <- numeric()
  if (length(ex$start)) {
    x0 <- pmax(x_of(ex$start), 0)
    # A period is a day long at least: a single dose still shows.
    x1 <- pmin(x_of(ex$end + 1), width)
    keep <- x0 < width & x1 > 0
    expo_x <- round(x0[keep], 2)
    expo_w <- round(pmax(x1[keep] - x0[keep], min_px), 2)
  }
  list(x = x, w = w, fill = fill, expo_x = expo_x, expo_w = expo_w,
       death = pp_cohort_day_x(sub$death %||% NA_real_, marks, width))
}

#' A monotone cubic path through a series
#'
#' The curve the panel draws, in the strip. The findings charts are echarts
#' lines with `smooth = TRUE, smoothMonotone = "x"` (see pp_render_findings),
#' which is monotone cubic Hermite interpolation: it rounds the corners
#' without ever overshooting a local extreme. A plain Catmull-Rom spline
#' would be smoother and wrong -- it invents a dip below a patient's lowest
#' recorded value, which on a lab strip is a reading nobody took.
#'
#' Tangents are the Fritsch-Carlson harmonic mean, clamped to zero at a
#' turning point, which is what enforces the no-overshoot property.
#'
#' @section Duplicate days:
#' Two records on the same study day give a zero-width interval and an
#' infinite slope. The first is kept and the rest dropped, because the strip
#' has one pixel there either way and a vertical segment inside a cubic is
#' not a curve. The panel, which has room, still draws both.
#'
#' @param x,y Parallel px coordinates, `x` non-decreasing.
#' @return An SVG path `d` string.
#' @noRd
pp_monotone_path <- function(x, y) {

  keep <- c(TRUE, diff(x) > 0)
  x <- x[keep]
  y <- y[keep]
  n <- length(x)

  if (n == 0L) return("")
  if (n == 1L) return(sprintf("M%s %s", x[[1L]], y[[1L]]))
  if (n == 2L) {
    return(sprintf("M%s %sL%s %s", x[[1L]], y[[1L]], x[[2L]], y[[2L]]))
  }

  h <- diff(x)
  d <- diff(y) / h

  m <- numeric(n)
  m[[1L]] <- d[[1L]]
  m[[n]] <- d[[n - 1L]]
  for (i in seq_len(n - 2L) + 1L) {
    if (d[[i - 1L]] * d[[i]] <= 0) {
      # A turning point gets a flat tangent, so the curve cannot sail past
      # the value that turned it.
      m[[i]] <- 0
    } else {
      w1 <- 2 * h[[i]] + h[[i - 1L]]
      w2 <- h[[i]] + 2 * h[[i - 1L]]
      m[[i]] <- (w1 + w2) / (w1 / d[[i - 1L]] + w2 / d[[i]])
    }
  }

  seg <- vapply(seq_len(n - 1L), function(i) {
    dx <- h[[i]] / 3
    sprintf("C%s %s %s %s %s %s",
            round(x[[i]] + dx, 2), round(y[[i]] + dx * m[[i]], 2),
            round(x[[i + 1L]] - dx, 2), round(y[[i + 1L]] - dx * m[[i + 1L]], 2),
            x[[i + 1L]], y[[i + 1L]])
  }, character(1L))

  paste0(sprintf("M%s %s", x[[1L]], y[[1L]]), paste(seg, collapse = ""))
}

#' The series band's geometry, before it is drawn
#'
#' The line's points in px, the reference limit's y, and the x of every value
#' the shared scale had to clip. Same split as [pp_cohort_band_geom()]: the
#' server SVG and the client painter both format this and neither computes.
#'
#' A value outside the scale is drawn AT the edge and ticked, never dropped:
#' a line that silently leaves out its highest point is the one reading a
#' clinician must not get from a liver enzyme.
#'
#' @inheritParams pp_cohort_band_svg
#' @param smooth Whether to round the corners ([pp_monotone_path()]) or join
#'   the points with straight segments. Follows the profile's Straight /
#'   Smooth toggle, the same setting the panels read.
#' @return `list(path, dot, limit, clip, clip_lo)`. `path` is an SVG
#'   `d` string, so the server SVG and the client painter share one curve
#'   rather than each interpolating the points.
#' @noRd
pp_cohort_series_geom <- function(sub, marks, width = 176,
                                  height = pp_cohort_band_h_series,
                                  smooth = TRUE) {

  none <- list(path = "", dot = numeric(), limit = NA_real_,
               limit_lo = NA_real_,
               clip = numeric(), clip_lo = numeric())

  ser <- sub$series
  vlo <- marks$vlo
  vhi <- marks$vhi
  if (!is.finite(vlo %||% NA) || !is.finite(vhi %||% NA) || vhi <= vlo) {
    return(none)
  }

  # Half a pixel of padding top and bottom -- enough that a value sitting on
  # the scale's edge still draws its full 1.1px stroke inside the track, and
  # no more. A full pixel each end cost 2 of the band's 13, which is 15% of
  # the amplitude given away to whitespace.
  y_of <- function(v) {
    round(height - 0.5 - ((pmin(pmax(v, vlo), vhi) - vlo) / (vhi - vlo)) *
            (height - 1), 2)
  }
  # Each edge is drawn only where it lands inside the scale. An edge outside
  # it is not a fact about this cohort worth a pixel: the scale is the
  # cohort's whole range, so a limit beyond it is one no patient approaches.
  edge <- function(v) {
    if (is.finite(v %||% NA) && v > vlo && v < vhi) y_of(v) else NA_real_
  }
  limit <- edge(marks$limit)
  limit_lo <- edge(marks$limit_lo)
  if (!is.data.frame(ser) || !nrow(ser)) {
    none$limit <- limit
    none$limit_lo <- limit_lo
    return(none)
  }

  x_of <- pp_cohort_x_of(marks, width)
  px <- round(pmin(pmax(x_of(ser$day), 0), width), 2)
  py <- y_of(ser$value)

  if (nrow(ser) == 1L) {
    out <- none
    out$limit <- limit
    out$limit_lo <- limit_lo
    out$dot <- c(px[[1L]], py[[1L]])
    return(out)
  }

  # The path, rounded or straight, chosen by the SAME setting the panels
  # read: the gear's Straight / Smooth toggle. A strip curving above a panel
  # drawing straight segments would be two different claims about the same
  # eleven measurements.
  path <- if (isTRUE(smooth)) {
    pp_monotone_path(px, py)
  } else {
    paste0(sprintf("M%s %s", px[[1L]], py[[1L]]),
           paste(sprintf("L%s %s", px[-1L], py[-1L]), collapse = ""))
  }

  # Ticked at BOTH ends. A value below the floor is as clipped as one above
  # the ceiling, and marking only the ceiling made a patient whose albumin
  # fell off the bottom look like one who simply flattened out.
  list(
    path = path,
    dot = numeric(),
    limit = limit,
    limit_lo = limit_lo,
    clip = px[ser$value > vhi],
    clip_lo = px[ser$value < vlo]
  )
}

#' The band as an attribute the client draws from
#'
#' The same geometry [pp_cohort_band_svg()] paints, as the shortest string
#' that carries it: `x,w,fill` per span for a spans band, `x,y` per point for
#' a series, and the extras (end of treatment, reference limit, clipped
#' values) as their own attributes.
#'
#' @section Why the row does not ship its SVG:
#' At 1251 patients the server-rendered bands were 32,232 `<rect>` elements,
#' 33k of the sidebar's 42k DOM nodes and 2.6 MB of its 3.1 MB payload. The
#' nodes are the expensive half: a full-document style recalculation measured
#' 22 ms with the bands in the DOM against 3 ms without, and Shiny's
#' `:has(> *)` rule (blockr.ui#41) makes the whole document restyle on
#' reactive updates -- so every chart redraw anywhere on the board paid for
#' the sidebar's rects. The row keeps its geometry and the client draws the
#' band when the row scrolls into view.
#'
#' The rows themselves are NOT windowed. They are seven nodes each, the
#' search filter and the sort read them in place, and the well's scrollbar
#' has to mean the size of the cohort.
#'
#' @inheritParams pp_cohort_band_svg
#' @return `list(band, expo, death, limit, clip, clip_lo)` -- attribute
#'   strings; `band` is `""` for a patient with nothing to draw, which still
#'   renders the empty track. `limit` and the clip marks are `NULL` for a
#'   spans band; `expo` and `death` are `NULL` but on the overview's.
#' @noRd
pp_cohort_band_attr <- function(sub, marks, color, width = 176,
                                height = NULL, min_px = 1.5,
                                smooth = TRUE) {
  height <- height %||% pp_cohort_band_h_for(marks$kind, marks$overview)
  if (identical(marks$kind, "series")) {
    geom <- pp_cohort_series_geom(sub, marks, width, height, smooth)
    # The path, already interpolated. The curve is computed ONCE, here, and
    # the client only sets it as a `d` -- so the server SVG and the row the
    # browser paints cannot round the same points differently.
    band <- geom$path
    return(list(
      band = band,
      # A one-visit series is a dot, and a zero-length path is not a
      # dependable way to say so across browsers.
      dot = if (length(geom$dot)) paste(geom$dot, collapse = ","),
      limit = if (is.na(geom$limit)) NULL else as.character(geom$limit),
      limit_lo = if (is.na(geom$limit_lo)) {
        NULL
      } else {
        as.character(geom$limit_lo)
      },
      clip = if (length(geom$clip)) paste(geom$clip, collapse = " "),
      clip_lo = if (length(geom$clip_lo)) {
        paste(geom$clip_lo, collapse = " ")
      }
    ))
  }
  geom <- pp_cohort_band_geom(sub, marks, color, width, min_px)
  list(
    band = paste(geom$x, geom$w, geom$fill, sep = ",", collapse = " "),
    dot = NULL,
    expo = if (length(geom$expo_x)) {
      paste(geom$expo_x, geom$expo_w, sep = ",", collapse = " ")
    },
    death = if (is.na(geom$death)) NULL else as.character(geom$death),
    limit = NULL,
    clip = NULL,
    clip_lo = NULL
  )
}


#' The cohort list's rows, as HTML
#'
#' One `sprintf()` over the whole cohort rather than a tag tree per row.
#'
#' @section Why this is not htmltools:
#' The row is nine nested `div`/`span` calls, so 1251 patients built ~11,000
#' small R objects and `renderTags()` then walked the tree to serialise them:
#' 0.92s, the single biggest cost left in a cohort render once the bands were
#' off the wire. The identical markup from one vectorised `sprintf()` costs
#' 0.01s.
#'
#' The price is that htmltools is what escapes interpolated values, so every
#' one of them goes through [htmltools::htmlEscape()] here by hand --
#' `attribute = TRUE` for anything inside quotes. Study data reaches this
#' function (an arm label is free text), so a missed call is broken markup at
#' best. If you add a column to the row, escape it.
#'
#' @param frame A [pp_cohort_frame()] result.
#' @param ord Row order from [pp_cohort_order()].
#' @param disp A [pp_cohort_id_display()] result.
#' @param marks A [pp_cohort_marks()] result.
#' @param color A resolver from [pp_cohort_band_color()].
#' @param arm_col Arm colours from [pp_cohort_arm_colors()].
#' @param picked The selected USUBJID, or `NULL`/`character()`.
#' @param smooth Round a series band's corners; follows the profile's
#'   Straight / Smooth toggle.
#' @param sort_by The current sort key, whose per-patient value the row
#'   prints beside the band.
#' @return An `HTML` string.
#' @noRd
pp_cohort_rows_html <- function(frame, ord, disp, marks, color, arm_col,
                                picked = NULL, smooth = TRUE,
                                sort_by = "id") {

  has <- function(col) col %in% names(frame)
  chr <- function(col) {
    if (has(col)) as.character(frame[[col]])[ord] else rep("", length(ord))
  }
  esc <- function(x) htmltools::htmlEscape(x)
  esca <- function(x) htmltools::htmlEscape(x, attribute = TRUE)

  id <- frame$USUBJID[ord]
  shown <- disp$short[ord]
  arm <- chr("ARM")
  code <- chr("ARMCD")
  demo <- trimws(paste(chr("SEX"), chr("AGE")))

  # The band's geometry, not the band. The client draws it when the row
  # scrolls into view -- see pp_cohort_band_attr() for what shipping 32k
  # rects cost.
  bands <- lapply(id, function(x) {
    pp_cohort_band_attr(
      marks$subjects[[x]] %||% list(events = NULL, series = NULL,
                                    trt_end = NA),
      marks, color, smooth = smooth
    )
  })
  band <- vapply(bands, function(b) b$band, character(1L))
  dot <- vapply(bands, function(b) b$dot %||% "", character(1L))
  expo <- vapply(bands, function(b) b$expo %||% "", character(1L))
  death <- vapply(bands, function(b) b$death %||% "", character(1L))
  limit <- vapply(bands, function(b) b$limit %||% "", character(1L))
  limit_lo <- vapply(bands, function(b) b$limit_lo %||% "", character(1L))
  clip <- vapply(bands, function(b) b$clip %||% "", character(1L))
  clip_lo <- vapply(bands, function(b) b$clip_lo %||% "", character(1L))

  # How many of this patient's records the panel's filter matched. Present
  # only while a filter is running, and printed even when it is zero: an
  # empty band with no number beside it reads as "no data", and the whole
  # point of the count is to tell that apart from "none of what you asked
  # for".
  hits <- marks$hits
  hit_txt <- if (!is.null(hits)) {
    n <- hits[id]
    n[is.na(n)] <- 0L
    sprintf('<span class="pp-pt-hits">%s</span>',
            ifelse(n > 0L, as.character(n), "\u2013"))
  } else {
    # What the list was sorted by, in the same slot. Ordering 254 rows by a
    # peak and printing no peak asks the reader to take the order on faith.
    # The filter count wins the slot when there is one: it is the transient
    # thing, and it answers the question that was just asked.
    val <- pp_cohort_sort_values(frame, ord, sort_by, marks)
    if (is.null(val)) {
      rep("", length(id))
    } else {
      sprintf('<span class="pp-pt-val">%s</span>', esc(val))
    }
  }

  # The chip when the study has a code, a colour swatch when it does not.
  # Same information either way; only one of them needs a legend, which is
  # why the code is worth resolving. The chip style is resolved once per ARM
  # LEVEL, not once per row -- it parses a colour, and a study has a handful
  # of arms and a thousand patients.
  tint <- unname(arm_col[arm])
  tint[is.na(tint)] <- "#9ca3af"
  lvl <- unique(tint)
  chip <- vapply(lvl, pp_cohort_chip_style, character(1L),
                 USE.NAMES = FALSE)[match(tint, lvl)]

  badge <- ifelse(
    nzchar(code),
    sprintf('<span class="pp-pt-code" data-blockr-tooltip="%s" style="%s">%s</span>',
            esca(arm), esca(chip), esc(code)),
    ifelse(
      nzchar(arm),
      sprintf(
        '<span class="pp-pt-swatch" data-blockr-tooltip="%s" style="background:%s"></span>',
        esca(arm), esca(tint)
      ),
      ""
    )
  )

  is_series <- identical(marks$kind, "series")
  h <- pp_cohort_band_h_for(marks$kind, marks$overview)
  kind <- if (is_series) {
    " data-band-kind=\"series\""
  } else if (isTRUE(marks$overview)) {
    " data-band-kind=\"overview\""
  } else {
    ""
  }

  # The empty track, on a spans band only. There it is the treatment window
  # and the row keeps its height whether or not the band has been drawn yet.
  # Behind a line it was a box around a thing that needs no box, and it cost
  # the amplitude that is the whole reading -- see pp_cohort_band_h_spans.
  # The SVG still holds the row open, filled or not.
  track <- if (is_series) {
    ""
  } else {
    paste0('<rect x="0" y="0" width="176" height="', h, '" rx="2"',
           ' fill="var(--blockr-color-bg-hover)"/>')
  }

  html <- sprintf(
    paste0(
      # The selected class is stamped once here and MOVED by the
      # sync_subject message afterwards; the list never re-renders on a pick.
      '<div class="pp-pt%s" data-usubjid="%s"',
      # Search matches the same text a reader sees, the full USUBJID (so a
      # pasted id is found), and the arm, which is not printed in full
      # anywhere in the row.
      ' data-search-text="%s" data-band="%s"%s%s%s%s%s%s%s', kind,
      '>',
      '<div class="pp-pt-line"><span class="pp-pt-id">%s</span>%s',
      '<span class="pp-pt-gap"></span>%s%s</div>',
      # The empty track, always: the row keeps its height whether or not its
      # band has been drawn, so filling one in later never moves the list
      # under the cursor.
      '<svg class="pp-pt-band" width="176" height="', h,
      '" viewBox="0 0 176 ', h, '"',
      ' preserveAspectRatio="none" aria-hidden="true">',
      track, '</svg></div>'
    ),
    ifelse(id %in% picked, " is-selected", ""),
    esca(id),
    esca(tolower(paste(id, shown, demo, arm, code))),
    esca(band),
    ifelse(nzchar(dot), sprintf(' data-dot="%s"', esca(dot)), ""),
    ifelse(nzchar(expo), sprintf(' data-expo="%s"', esca(expo)), ""),
    ifelse(nzchar(death), sprintf(' data-death="%s"', esca(death)), ""),
    ifelse(nzchar(limit), sprintf(' data-limit="%s"', esca(limit)), ""),
    ifelse(nzchar(limit_lo),
           sprintf(' data-limit-lo="%s"', esca(limit_lo)), ""),
    ifelse(nzchar(clip), sprintf(' data-clip="%s"', esca(clip)), ""),
    ifelse(nzchar(clip_lo), sprintf(' data-clip-lo="%s"', esca(clip_lo)), ""),
    esc(shown),
    ifelse(nzchar(demo),
           sprintf('<span class="pp-pt-demo">%s</span>', esc(demo)), ""),
    hit_txt,
    badge
  )

  htmltools::HTML(paste(html, collapse = ""))
}

#' Order the cohort rows
#'
#' The list is only worth scanning if its top is; sorting is what puts the
#' interesting patients there. `id` is the default because it is the order a
#' clinician can predict.
#'
#' @param frame A [pp_cohort_frame()] result.
#' @param by One of `"id"`, `"worst"`, `"ae"`, `"duration"`, `"arm"`.
#' @return An integer index vector.
#' @noRd
pp_cohort_order <- function(frame, by = "id", marks = NULL) {
  n <- nrow(frame)
  if (!n) return(integer())
  has <- function(col) col %in% names(frame)

  # A series key ranks by what the STRIP is drawing, which the frame does not
  # carry -- the frame is adverse-event facts and demography. The per-patient
  # peak and trough come from the marks, computed where the values already
  # were (see pp_cohort_series_marks).
  stat <- marks$stat[[by]]
  if (!is.null(stat)) {
    v <- unname(stat[frame$USUBJID])
    # Highest first, lowest first; a patient with no values for this
    # parameter sorts last either way rather than winning by being empty.
    return(if (identical(by, "low")) {
      order(v, frame$USUBJID, na.last = TRUE)
    } else {
      order(-v, frame$USUBJID, na.last = TRUE)
    })
  }
  # Descending for every signal ordering: the point of sorting by AE burden
  # is to see the burdened patients, not the untouched ones.
  ord <- switch(
    by,
    worst = if (has("AE_WORST")) order(-pp_sev_rank(frame$AE_WORST),
                                       frame$USUBJID) else NULL,
    ae = if (has("AE_N")) order(-frame$AE_N, frame$USUBJID) else NULL,
    duration = if (has("TRTDURD")) order(-frame$TRTDURD, frame$USUBJID,
                                         na.last = TRUE) else NULL,
    arm = if (has("ARM")) order(as.character(frame$ARM), frame$USUBJID)
          else NULL,
    NULL
  )
  ord %||% if (has("SUBJID")) {
    pp_subject_label_order(frame$SUBJID)
  } else {
    order(frame$USUBJID)
  }
}

#' The sort keys the list offers, given what the strip is drawing
#'
#' Sorting is not ordering for its own sake: it is what puts the patients
#' worth looking at at the top of 254. Which ones those are depends entirely
#' on the picture, so the ladder follows the band rather than being fixed.
#'
#' It was fixed, and written when the strip was always adverse events -- so a
#' profile showing a liver enzyme still offered to sort by worst severity and
#' event count, neither of which was on screen.
#'
#' @section Peak and trough, not a direction:
#' A series is worth ranking from both ends: a peak matters for a liver
#' enzyme, a trough for haemoglobin or neutrophils. That could be one key and
#' an ascending / descending switch, and should not be -- a direction control
#' asks the reader to work out what is being ordered and which way round.
#' Two rungs that say what you get need no explanation.
#'
#' They are named as values, "Peak value" and "Lowest value", because the
#' rung beside them is "Patient id": a pill cycling id, Highest, Lowest reads
#' as three unrelated words, where three noun phrases read as one ladder.
#'
#' THREE at most, still, and that is a consequence of the control: the sort is
#' a click-through pill, so every extra rung is another click to walk past on
#' the way to the one you want.
#'
#' @param frame A [pp_cohort_frame()] result.
#' @param kind The band's kind (`"spans"`, `"series"`, or `"none"`).
#' @noRd
#' The sort key, in the form the caption row prints it
#'
#' The control reads "by peak", not "by Peak value": it is a clause in a
#' sentence that already says what the strip draws, so the rung's full name
#' would repeat the word value twice in eight words.
#'
#' @param key A key from [pp_cohort_sort_choices()].
#' @return A lower-case fragment.
#' @noRd
pp_cohort_sort_short <- function(key) {
  switch(key,
    id = "patient id",
    high = "peak",
    low = "lowest",
    worst = "severity",
    ae = "event count",
    duration = "exposure",
    arm = "arm",
    key
  )
}

#' What one patient's row prints for the current sort key
#'
#' Sorting by peak ALT and not printing the peak asks the reader to take the
#' order on faith. Every key here is already computed -- a series key from
#' the marks, an adverse-event key from the frame -- so the row spends a
#' lookup rather than a derivation.
#'
#' `NULL` when the key ranks by something the row already prints (the id) or
#' by nothing the reader would read as a value.
#'
#' @param frame A [pp_cohort_frame()] result.
#' @param ord Row order from [pp_cohort_order()].
#' @param by The current sort key.
#' @param marks A [pp_cohort_marks()] result.
#' @return A character vector, one per row, or `NULL`.
#' @noRd
pp_cohort_sort_values <- function(frame, ord, by, marks = NULL) {
  if (identical(by, "id")) return(NULL)
  stat <- marks$stat[[by]]
  if (!is.null(stat)) {
    v <- unname(stat[frame$USUBJID[ord]])
    # One at a time, because format() on a vector pads to a common width and
    # printed a peak of 51.2 as 51.20 to line up with 4.99 -- three
    # significant digits, and no more than the value has.
    return(vapply(v, function(x) {
      if (is.na(x)) "\u2013" else format(signif(x, 3L), trim = TRUE)
    }, character(1L), USE.NAMES = FALSE))
  }
  if (identical(by, "worst") && "AE_WORST" %in% names(frame)) {
    # One at a time: pp_sev_label() branches on its argument, so handing it
    # 254 severities took the first one's branch for all of them -- and
    # under R 4.2 threw, which blanked the whole list.
    sev <- as.character(frame$AE_WORST)[ord]
    return(vapply(sev, function(x) {
      if (is.na(x) || !nzchar(x)) "\u2013" else pp_sev_label(x)
    }, character(1L), USE.NAMES = FALSE))
  }
  if (identical(by, "ae") && "AE_N" %in% names(frame)) {
    n <- frame$AE_N[ord]
    return(ifelse(is.na(n), "\u2013", as.character(n)))
  }
  NULL
}

pp_cohort_sort_choices <- function(frame, kind = "spans") {
  out <- c(id = "Patient id")
  if (identical(kind, "series")) {
    return(c(out, high = "Peak value", low = "Lowest value"))
  }
  if ("AE_WORST" %in% names(frame)) out <- c(out, worst = "Worst severity")
  if ("AE_N" %in% names(frame)) out <- c(out, ae = "Event count")
  out
}


#' Chip colours for an arm
#'
#' The house badge is LIGHT: a tinted background with the colour carrying the
#' text, not a saturated block with white text on it. A list of 200 rows each
#' carrying a solid colour chip reads as a wall of paint, and the chip is
#' meant to be the quietest thing in the row after the band.
#'
#' The tint is the arm colour at 12% over the sidebar, and the text is the
#' same colour darkened enough to hold contrast on it -- so the two are
#' visibly the same colour, and the colour still matches the charts.
#'
#' @param hex A colour.
#' @return A CSS declaration string for the chip's `style` attribute.
#' @noRd
pp_cohort_chip_style <- function(hex) {
  rgb <- tryCatch(grDevices::col2rgb(hex)[, 1L], error = function(e) NULL)
  if (is.null(rgb)) {
    return("background:#f3f4f6;color:#374151")
  }
  dark <- grDevices::rgb(
    t(round(rgb * 0.72)), maxColorValue = 255
  )
  paste0(
    "background:rgba(", rgb[["red"]], ",", rgb[["green"]], ",",
    rgb[["blue"]], ",0.12);color:", dark
  )
}

#' Colours for the arm levels in the cohort list
#'
#' The board scale map first, so an arm is the same colour in the sidebar as
#' in every chart on the board (a board's scale map registers `TRT`
#' precisely so the assignment is stable across views). Without a map, a
#' fixed palette keyed by the SORTED levels -- stable for one cohort, and
#' honestly not comparable across boards, which is the argument for
#' declaring the binding.
#'
#' @param frame A [pp_cohort_frame()] result.
#' @param map A board scale map, or `NULL`.
#' @param dm_obj The normalized dm (the map resolves against the real column).
#' @param arm_col The resolved arm column, or `NULL`.
#' @return A named character vector, arm level -> hex colour. Empty when the
#'   frame carries no arm.
#' @noRd
pp_cohort_arm_colors <- function(frame, map = NULL, dm_obj = NULL,
                                 arm_col = NULL) {

  if (!"ARM" %in% names(frame) || !nrow(frame)) {
    return(stats::setNames(character(), character()))
  }

  levels <- sort(unique(as.character(frame$ARM)))
  levels <- levels[!is.na(levels) & nzchar(levels)]
  if (!length(levels)) {
    return(stats::setNames(character(), character()))
  }

  if (!is.null(arm_col) && inherits(dm_obj, "dm")) {
    adsl <- tryCatch(
      dm::dm_get_tables(dm_obj)[[pp_subject_tbl_name(
        names(dm::dm_get_tables(dm_obj))
      )]],
      error = function(e) NULL
    )
    if (!is.null(adsl) && arm_col %in% colnames(adsl)) {
      res <- tryCatch(
        pp_resolve_scales_col(
          map, arm_col, adsl[[arm_col]],
          data_colors = pp_data_colors(adsl, arm_col)
        )$color,
        error = function(e) NULL
      )
      if (length(res) && !is.null(names(res))) {
        hit <- levels[levels %in% names(res)]
        if (length(hit)) {
          out <- stats::setNames(rep("#9ca3af", length(levels)), levels)
          out[hit] <- unname(res[hit])
          return(out)
        }
      }
    }
  }

  pal <- c("#2563eb", "#059669", "#d97706", "#7c3aed", "#db2777", "#0891b2",
           "#65a30d", "#dc2626")
  stats::setNames(pal[((seq_along(levels) - 1L) %% length(pal)) + 1L], levels)
}

#' Validate a clicked patient against the cohort
#'
#' The whole guard behind the row click, as a function rather than a
#' condition buried in an observer, so the rule is testable without a
#' session: a click may only select someone the cohort actually holds. A
#' forged or stale id is dropped rather than wedging the block on a patient
#' it cannot render (the same rule `input$pp_subject` applies for the header
#' picker).
#'
#' @param sel The clicked value, as it arrives from the client.
#' @param ids The cohort's USUBJIDs.
#' @return The id when it is in the cohort, otherwise `NULL`.
#' @noRd
pp_cohort_pick <- function(sel, ids) {
  sel <- as.character(sel)
  if (length(sel) != 1L || is.na(sel) || !nzchar(sel)) return(NULL)
  if (!sel %in% ids) return(NULL)
  sel
}

#' Split a cohort's ids into the part that is shared and the part that varies
#'
#' A prod USUBJID is around twenty characters and most of them are constant:
#' `STUDY0001-01-703-1129` is study, then site, then subject, and the study is
#' the same for every row of the board. Printing it 254 times is what pushes
#' the row past the sidebar's width.
#'
#' So this is not truncation. Nothing that distinguishes two patients is ever
#' hidden -- only a prefix that is byte-identical across the whole cohort is
#' lifted out; the full id is in each row's tooltip and in the profile's
#' title once a patient is picked. An
#' ellipsis at either end would be worse in both directions: cutting the tail
#' hides the subject number, and cutting the head hides which site.
#'
#' @section Why it trims to a separator, and keeps two segments:
#' The common prefix of a cohort at one site is `STUDY0001-01-703-1` -- one
#' character into the subject number. Cutting there would leave `129`, which
#' is not an id anyone recognises, so the prefix is trimmed back to the last
#' separator it contains.
#'
#' It also never strips so far that fewer than two segments remain. Without
#' that floor a patient reads as `703-1129` in the whole cohort and `1129`
#' once you filter to their site, and the id under the cursor changes as you
#' filter. Two segments is stable across every narrowing.
#'
#' @param ids Character vector of USUBJIDs.
#' @param min_prefix Shortest prefix worth lifting. Below this the row is not
#'   meaningfully shorter and the header gains a line for nothing.
#' @return `list(prefix, short)` -- the lifted prefix (`""` when nothing is
#'   shared) and the ids as they should be displayed.
#' @noRd
pp_cohort_id_display <- function(ids, min_prefix = 4L) {

  ids <- as.character(ids)
  none <- list(prefix = "", short = ids)
  if (length(ids) < 2L || anyNA(ids)) return(none)

  chars <- strsplit(ids, "", fixed = TRUE)
  n <- min(lengths(chars))
  if (n == 0L) return(none)

  first <- chars[[1L]]
  same <- vapply(seq_len(n), function(i) {
    all(vapply(chars, function(x) identical(x[[i]], first[[i]]), logical(1)))
  }, logical(1))
  k <- if (all(same)) n else which(!same)[[1L]] - 1L
  if (k <= 0L) return(none)

  prefix <- substr(ids[[1L]], 1L, k)

  # Back off to the last separator, so the cut never lands mid-segment.
  seps <- gregexpr("[-_./ ]", prefix)[[1L]]
  if (seps[[1L]] == -1L) return(none)
  prefix <- substr(prefix, 1L, max(seps))

  # ...and back off further while fewer than two segments would remain, so
  # the displayed id does not change as the cohort narrows.
  repeat {
    if (!nzchar(prefix)) return(none)
    short <- substring(ids, nchar(prefix) + 1L)
    if (min(lengths(strsplit(short, "[-_./ ]"))) >= 2L) break
    inner <- gregexpr("[-_./ ]", substr(prefix, 1L, nchar(prefix) - 1L))[[1L]]
    if (inner[[1L]] == -1L) return(none)
    prefix <- substr(prefix, 1L, max(inner))
  }

  if (nchar(prefix) < min_prefix) return(none)
  list(prefix = prefix, short = short)
}

#' One patient's arm, for the header
#'
#' The row shows the arm CODE because 232px fits nothing longer; the header
#' has room for the name, which is the form a clinician reads.
#' @noRd
pp_subject_arm <- function(dm_obj, id, arm_col = NULL) {
  if (!inherits(dm_obj, "dm") || is.null(arm_col)) return(NA_character_)
  tbls <- dm::dm_get_tables(dm_obj)
  adsl <- as.data.frame(tbls[[pp_subject_tbl_name(names(tbls))]])
  if (!all(c("USUBJID", arm_col) %in% colnames(adsl))) return(NA_character_)
  at <- match(id, as.character(adsl$USUBJID))
  if (is.na(at)) return(NA_character_)
  as.character(adsl[[arm_col]][[at]])
}

#' The header's sentence
#'
#' The facts about the patient on screen that are nowhere else on it, as one
#' sentence under the subject id (design system, "The sentence and its
#' slots"): the arm in full, sex and age, the days on treatment, and how many
#' adverse events the patient has had with the worst grade among them, e.g.
#' "Drug A Low Dose · F, 80 years · 27 days on treatment · discontinued,
#' end of study D46 · 6 adverse events, worst Severe". It wraps rather than
#' clipping in a narrow panel.
#'
#' The disposition and death are said here rather than marked on the
#' overview: end of study is a disposition date, mostly the day of the last
#' dose, and the patient timeline marks neither it nor a death without a
#' date.
#'
#' Every fact is dropped rather than printed empty when the study lacks the
#' column: a sentence that does not mention days tells a reader nothing
#' false.
#'
#' @param frame A [pp_cohort_frame()] result.
#' @param at The picked patient's row in `frame`, or `NA`.
#' @param arm The arm name, or `NA`.
#' @param color A resolver from [pp_cohort_sev_color()], for the worst grade.
#' @return A tag, or `NULL` when there is nothing to say.
#' @noRd
pp_subject_sentence_ui <- function(frame, at, arm, color) {

  val <- function(col) {
    if (is.na(at) || !col %in% names(frame)) return(NULL)
    v <- frame[[col]][[at]]
    if (is.na(v) || !nzchar(as.character(v))) return(NULL)
    v
  }
  count <- function(n, one, many) {
    paste(n, if (identical(as.numeric(n), 1)) one else many)
  }

  # One string, escaped piece by piece: htmltools puts a line break between
  # the children of a tag, which a reader sees as a space before a comma.
  esc <- htmltools::htmlEscape
  parts <- new.env(parent = emptyenv())
  parts$values <- character()
  add <- function(x) {
    parts$values <- c(parts$values, x)
  }

  if (!is.na(arm) && nzchar(arm)) add(esc(arm))
  sex <- val("SEX")
  age <- val("AGE")
  if (!is.null(sex) || !is.null(age)) {
    add(esc(paste(c(sex, if (!is.null(age)) paste(age, "years")),
                  collapse = ", ")))
  }
  dur <- val("TRTDURD")
  if (!is.null(dur)) add(esc(count(dur, "day on treatment", "days on treatment")))
  # Study days, as the axis labels them.
  day_of <- function(col) {
    d <- val(col)
    t0 <- val("TRTSDT")
    if (is.null(d) || is.null(t0)) return(NULL)
    dy <- pp_date_to_day(d, t0)
    if (is.na(dy)) NULL else paste0("D", dy)
  }
  stt <- toupper(trimws(as.character(val("EOSSTT") %||% "")))
  eos <- day_of("RFENDT")
  if (identical(stt, "COMPLETED")) {
    add("completed")
  } else if (identical(stt, "DISCONTINUED")) {
    add(esc(paste0("discontinued", if (!is.null(eos)) paste(", end of study", eos))))
  } else if (!is.null(eos)) {
    add(esc(paste("end of study", eos)))
  }
  dth <- day_of("DTHDT")
  if (!is.null(dth)) {
    add(esc(paste("died", dth)))
  } else if (isTRUE(aet_flag(val("DTHFL") %||% NA))) {
    add("died, date not recorded")
  }
  n_ae <- val("AE_N")
  if (!is.null(n_ae)) {
    worst <- val("AE_WORST")
    if (identical(as.numeric(n_ae), 0)) {
      add("no adverse events")
    } else if (is.null(worst)) {
      add(esc(count(n_ae, "adverse event", "adverse events")))
    } else {
      add(paste0(
        esc(count(n_ae, "adverse event", "adverse events")), ", worst ",
        '<span class="pp-head-swatch" style="background:',
        esc(color(worst), attribute = TRUE), '"></span>',
        esc(pp_sev_label(worst))
      ))
    }
  }
  if (!length(parts$values)) return(NULL)

  shiny::div(class = "pp-head-sentence",
             shiny::HTML(paste(parts$values, collapse = " \u00b7 ")))
}

#' The header's title: the subject on screen
#'
#' The id in full, as the output title. Without a pick there is no title;
#' the chart area below says that nobody is picked.
#'
#' @param id The picked USUBJID, or `NULL`.
#' @noRd
pp_subject_title_ui <- function(id) {
  if (length(id) != 1L || !nzchar(id)) {
    return(NULL)
  }
  shiny::div(class = "pp-head-title", id)
}
