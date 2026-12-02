# The patient timeline's frame: one long frame, one record per thing drawn,
# for the spans column of new_timeline_block(). The AE, con-med and
# dose-bar records come from R/patient-timeline-events.R, the response and
# drug lines from R/patient-timeline-efficacy.R.
#
# Treatment and the response draw on the patient row only (no row of their
# own); AEs and con meds open into a row per term, under a section title.
#
#   Treatment                  a thin lane per drug: the swimmer's drug
#                              lines (swimmer_drug_rows()), or the
#                              timeline's dose bars
#   Response                   ADRS overall response, a run of the same read
#                              from its first assessment to the next
#                              different one, as on the swimmer; the first
#                              progression as a mark
#   Discontinuation and death  death as a cross, the treatment
#                              discontinuation reason as a two-letter tag
#                              at the last dose, the end-of-study reason at
#                              the end of study
#   Adverse events             as on the timeline, coloured by the study's
#                              severity column (the "study_roles" board
#                              option, as the patient profile reads it)
#   Con meds                   as on the timeline
#
# AEs and con meds can be narrowed to picked terms, at any coding level, with
# the patient profile's find picks (pp_find_match()).

# The layers, in the order their stripes stack on a patient row.
PT_LAYERS <- c("Response", "Treatment", "Discontinuation and death",
               "Adverse events", "Con meds")
PT_TRT_DRAW <- c("lines per drug", "bars by dose")
# The layers drawn as full bars under the drug lanes, the first the main one.
PT_FULL_LANES <- c("Response", "Adverse events", "Con meds")
PT_ORDER <- c("days on treatment", "number of AEs", "number of events",
              "worst AE", "best response", "first progression",
              "ongoing AEs", "first onset", "number of con meds", "subject")

#' Patient timeline frame from ADaM
#'
#' Turns ADSL, ADRS, ADEX, ADAE and ADCM into the long frame the patient
#' timeline block draws ([new_timeline_block()]). It is that block's
#' prepare step and needs no prep of its inputs. Tables and columns may be
#' named as the patient profile allows.
#'
#' @param data A `dm` (or a named list of data frames) with `adsl` and the
#'   tables of the layers drawn.
#' @param layers Any of `"Response"`, `"Treatment"`, `"Discontinuation and
#'   death"`, `"Adverse events"` and `"Con meds"`.
#' @param group The ADSL column the patients are grouped by, in `.arm`, as
#'   [patient_timeline_groups()] offers them; `"(none)"`: no grouping.
#'   Empty: the population filter's `Group` column when ADSL has one, else
#'   the arm of the board's "study_roles" option, else `ACTARM`, `TRT01A` or
#'   `ARM`. Every ADSL column is on each patient's record.
#' @param response The ADRS parameter of the overall response.
#' @param ae_colour The field that colours the AEs: a column of ADAE as
#'   [timeline_colour_fields()] lists them, or `"one colour"`. `"study
#'   severity"`, and a column the data lacks: the severity column of the
#'   board's "study_roles" option, else the first of `ASEV`, `AESEV`,
#'   `ATOXGR` and `AETOXGR`, as the patient profile picks it. `"grade"` and
#'   `"severity"` still work.
#' @param scale_map The board's scale map ([timeline_scale_map()]): a
#'   colour field's levels draw in the order it pins them, the last the
#'   worst.
#' @param treatment_as `"lines per drug"`: a thin line per drug in its
#'   colour, as the swimmer draws it. `"bars by dose"`: each drug's dose
#'   records as bars coloured by `trt_colour`, as the timeline draws them.
#'   Either way each drug has a lane of its own.
#' @param drugs The drugs drawn, as [timeline_drug_choices()] offers them.
#'   `NULL`: all. The others' lines, dose tags and legend entries go.
#' @param doses Ignored. Drug lines draw the ADEX records as they are (a
#'   one-day record a ring), so there is no choice of how to show cycles.
#'   Kept so saved boards and old calls still run.
#' @param dose_tags With lines per drug, a small tag with the new dose where
#'   a drug's dose changes.
#' @param ae_terms,cm_terms Only the AEs or con meds matching any of these,
#'   as [patient_timeline_terms()] offers them ("System organ class: Cardiac
#'   disorders"), and only the patients who have one. Picked in both, a
#'   patient needs one of each. Empty: all. A patient left with one row of
#'   AEs or con meds, and no treatment or response drawn, has its records on
#'   the patient row, which then does not open.
#' @param order_by Patient order, one of `"days on treatment"`, `"number of
#'   AEs"`, `"number of events"`, `"worst AE"`, `"best response"`, `"first
#'   progression"`, `"ongoing AEs"`, `"first onset"`, `"number of con meds"`
#'   and `"subject"`.
#' @param roles The study's roles, as [patient_timeline_roles()] reads them
#'   from the board. `NULL`: none declared.
#' @param ae_records `"treatment-emergent"` (`TRTEMFL`) or `"all"`.
#' @param ae_show `"all AEs"`, `"serious AEs"` or `"ongoing AEs"`.
#' @param ae_lanes The ADAE column an opened patient has one row per:
#'   `"AEDECOD"` and any column [timeline_lane_choices()] offers. A column
#'   the data lacks falls back to `AEDECOD`, then `AETERM`.
#' @param serious `"outlined"`, `"marked at onset"` or `"unmarked"`.
#' @param cm_records `"active on treatment"` (ends on or after the first dose,
#'   or ongoing) or `"all"` (the axis then starts at day -30, as the patient
#'   profile's does).
#' @param cm_colour The field that colours the con meds: a column of ADCM
#'   (`"CMCLAS"`, `"CMINDC"`, `"CMROUTE"`), `"before or on treatment"` or
#'   `"one colour"`. A column keeps its most common levels and folds the
#'   rest into "Other", so the colours stay within what a legend can show.
#'   `"class"` and `"indication"` still work.
#' @param cm_lanes The ADCM column an opened patient has one row per:
#'   `"CMDECOD"` (the reported name where uncoded), `"CMTRT"`, `"CMCLAS"` or
#'   any column [timeline_lane_choices()] offers. A column the data lacks
#'   falls back to `CMDECOD`.
#' @param cm_prior Con meds that start before the axis: `"clipped at the
#'   start"` or `"hidden"`.
#' @param trt_colour With bars by dose: `"dose level"` (more than five doses
#'   fall into dose ranges), `"drug"` (more than five fold into "Other drug")
#'   or `"one colour"`.
#' @param origin Day 1 is the `"first dose"` (`TRTSDT`) or `"randomisation"`
#'   (`RANDDT`).
#' @param cutoff The data cutoff, a date. `NULL` or `NA`: the last date in
#'   the data.
#' @param ongoing A record without an end runs to `"last contact"`
#'   (`LSTALVDT`, else the last dose) or the `"data cutoff"`.
#' @param disc_show The discontinuation reasons tagged: `"both"`,
#'   `"treatment"` (ADSL `DCTREAS`, at the last dose) or `"end of study"`
#'   (`DCSREAS`, at `EOSDT`, else `RFENDT`). Each is read from its own
#'   column, or a column labelled as that reason. With treatment drawn,
#'   a drug that DS (or ADDS) names in `DSSCAT` also gets its own reason at
#'   the end of its line.
#' @param day_from,day_to The first and the last study day of the axis, as
#'   the axis labels them (day 1 is "D1"). `NULL` or `NA`: the data's. A bar
#'   across an end is cut there; what lies wholly outside is not drawn. The
#'   listing columns still count every record.
#' @details Time is in study days. The colour column holds at most 15 levels
#'   over all layers, the most the table draws. Each level carries its
#'   default colour (`blockr_colors`) and the data variable and value it
#'   stands for (`blockr_scale_keys`, e.g. `ASEV` `"MILD"`, `CMCLAS`,
#'   `EXTRT`), so a colour the board's scale map sets for that value wins.
#' @return A data frame, one record per drawn piece.
#' @examples
#' if (requireNamespace("pharmaverseadam", quietly = TRUE)) {
#'   d <- list(adsl = pharmaverseadam::adsl, adae = pharmaverseadam::adae)
#'   head(patient_timeline_frame(d))
#' }
#' @export
patient_timeline_frame <- function(data,
                                   layers = c("Adverse events",
                                              "Discontinuation and death"),
                                   group = "",
                                   response = "OVR",
                                   ae_records = "treatment-emergent",
                                   ae_show = "all AEs",
                                   ae_colour = "study severity",
                                   ae_lanes = "AEDECOD",
                                   ae_terms = NULL,
                                   serious = "outlined",
                                   cm_records = "active on treatment",
                                   cm_colour = "before or on treatment",
                                   cm_lanes = "CMDECOD",
                                   cm_terms = NULL,
                                   cm_prior = "clipped at the start",
                                   treatment_as = "lines per drug",
                                   drugs = NULL,
                                   doses = "Gaps", dose_tags = FALSE,
                                   trt_colour = "dose level",
                                   origin = "first dose",
                                   cutoff = NULL,
                                   ongoing = "last contact",
                                   disc_show = "both",
                                   day_from = NULL, day_to = NULL,
                                   order_by = "number of AEs",
                                   roles = NULL,
                                   scale_map = NULL) {
  layers <- intersect(PT_LAYERS, as.character(unlist(layers)))
  if (!length(layers)) stop("Pick at least one layer.", call. = FALSE)
  arg <- function(x, choices) match.arg(as.character(x)[1L], choices)
  # A lane column is any column (timeline_lane_choices() offers the level
  # columns a table marks); one the table lacks falls back in the frame.
  col <- function(x, default) {
    x <- as.character(unlist(x))[1L]
    if (length(x) && !is.na(x) && nzchar(x)) x else default
  }
  roles <- roles %||% list()
  opt <- list(
    ae_records = arg(ae_records, TL_AE_RECORDS),
    ae_show = arg(ae_show, TL_AE_SHOW),
    ae_colour = as.character(unlist(ae_colour))[1L],
    ae_lanes = col(ae_lanes, "AEDECOD"),
    serious = arg(serious, TL_SERIOUS),
    death = "Discontinuation and death" %in% layers,
    disc_show = arg(disc_show, PT_DISC_SHOW),
    cm_records = arg(cm_records, TL_CM_RECORDS),
    cm_colour = tl_cm_word(tl_cm_colour_value(cm_colour)),
    cm_lanes = col(cm_lanes, "CMDECOD"),
    cm_prior = arg(cm_prior, TL_CM_PRIOR),
    trt_colour = arg(trt_colour, TL_TRT_COLOUR),
    treatment_as = arg(treatment_as, PT_TRT_DRAW),
    dose_tags = isTRUE(as.logical(dose_tags)[1L]),
    origin = arg(origin, TL_ORIGIN),
    ongoing = arg(ongoing, c("last contact", "data cutoff")),
    order_by = arg(order_by, PT_ORDER),
    response = as.character(unlist(response %||% "OVR"))[1L],
    # What tl_finish() does differently for this frame.
    src_order = c("Response", "Treatment", "AE", "CM"),
    lanes = c("Treatment", PT_FULL_LANES),
    full_lanes = PT_FULL_LANES,
    ae_palette = pt_ae_palette(),
    extra = c(".tag", ".tag_group", ".bor", ".status", ".full")
  )
  tb <- pt_tables(data, layers)
  opt$scale_map <- scale_map
  # The source tables, for the level colours they carry in their provenance
  # (tl_apply_data_colors()). Read off the tables as they arrive, before any
  # subset could drop the attribute.
  opt$colour_tables <- tl_colour_tables(tb)
  opt$cmfield <- tl_cm_field(tb$adcm, tl_cm_colour_value(cm_colour))
  group <- pt_group(group, roles, tb$adsl)
  sl <- tl_subjects(tb, group, opt$origin, all_cols = TRUE)
  cutoff <- aet_date(cutoff)
  if (!length(cutoff) || is.na(cutoff[[1L]])) cutoff <- tl_cutoff(tb, sl)
  cutoff <- cutoff[[1L]]
  sl <- aet_cap_at(sl, cutoff)

  parts <- list()
  records <- NULL
  # The layers whose picks narrow what is drawn.
  picked <- list(ae = FALSE, cm = FALSE)
  if ("Response" %in% layers && !is.null(tb$adrs)) {
    parts$resp <- tl_response(tb$adrs, sl, opt, cutoff)
  }
  if ("Adverse events" %in% layers && !is.null(tb$adae)) {
    ae <- tb$adae
    opt$ae_field <- tl_ae_field(ae, ae_colour, roles)
    ae$.pt_rid <- seq_len(nrow(ae))
    parts$ae <- tl_ae(ae, sl, opt, cutoff)
    keep <- pt_pick_keep(ae, ae_terms, "ae", opt$ae_lanes, parts$ae$Row)
    if (!is.null(keep)) {
      parts$ae <- tl_keep(parts$ae, keep[parts$ae$.rid])
      ae <- ae[keep, , drop = FALSE]
      picked$ae <- TRUE
    }
    ae$.pt_rid <- NULL
    records <- pt_ae_records(ae, opt, roles)
  }
  if ("Treatment" %in% layers) {
    parts$trt <- if (identical(opt$treatment_as, "lines per drug")) {
      pt_drug_lines(tb, sl, opt, cutoff)
    } else {
      pt_dose_bars(tb$adex, sl, opt, cutoff)
    }
    if (!is.null(drugs) &&
          !is.null(aet_col(tb$adex, c("EXTRT", "CMDECOD")))) {
      parts$trt <- pt_drug_pick(parts$trt, drugs)
    }
    # The study lane (the ADSL reasons) heads the drugs' lanes.
    lanes <- attr(parts$trt, "pt_lanes")
    opt$sub_lanes <- c(if (length(lanes)) PT_STUDY_LANE, lanes)
    opt$trt_palette <- attr(parts$trt, "pt_palette")
  }
  lo <- tl_axis_start(parts)
  if ("Con meds" %in% layers && !is.null(tb$adcm)) {
    if (identical(opt$cm_records, "all")) lo <- min(lo, -30)
    cm <- tb$adcm
    cm$.pt_rid <- seq_len(nrow(cm))
    if (nrow(cm)) parts$cm <- tl_cm(cm, sl, opt, cutoff, lo)
    keep <- pt_pick_keep(cm, cm_terms, "cm", opt$cm_lanes, parts$cm$Row)
    if (!is.null(keep)) {
      if (!is.null(parts$cm)) {
        parts$cm <- tl_keep(parts$cm, keep[parts$cm$.rid])
      }
      picked$cm <- TRUE
    }
  }
  parts <- Filter(function(p) !is.null(p) && length(p$USUBJID), parts)
  opt$field_palettes <- tl_field_palettes(parts)
  # What the response part carries besides its records; tl_keep() drops it.
  resp_events <- attr(parts$resp, "pt_events")
  trt_events <- attr(parts$trt, "pt_events")
  resp_bor <- attr(parts$resp, "pt_bor")

  # Patients with a response, an AE or a con med drawn; treatment alone, or
  # discontinuation and death alone, draw every patient they have.
  ev <- unique(unlist(lapply(parts[intersect(c("resp", "ae", "cm"),
                                             names(parts))],
                             `[[`, "USUBJID")))
  ids <- if (length(ev)) {
    ev
  } else if (!is.null(parts$trt)) {
    unique(parts$trt$USUBJID)
  } else if (opt$death) {
    sl$USUBJID
  }
  # Picked terms keep the patients who have them, in each layer picked in.
  have <- lapply(names(picked)[unlist(picked)], function(nm) {
    as.character(parts[[nm]]$USUBJID)
  })
  if (length(have)) {
    ids <- Reduce(intersect, have, unique(as.character(ids)))
    if (!length(ids)) {
      stop("No patient has the picked terms.", call. = FALSE)
    }
  }
  if (!length(ids)) stop("Nothing to draw.", call. = FALSE)
  pcols <- attr(sl, "pcols")
  sl <- sl[sl$USUBJID %in% ids, , drop = FALSE]
  attr(sl, "pcols") <- pcols
  parts <- lapply(parts, function(p) tl_keep(p, p$USUBJID %in% sl$USUBJID))
  # The terms drawn, per patient, before a row goes flat: what the
  # subtitle's "showing" words offer (patient_timeline_terms()).
  seen <- pt_terms_seen(parts)
  parts <- tl_unique_rows(parts)
  parts <- pt_flat_rows(parts)
  # Treatment and the response draw on the patient row only: an opened
  # patient lists its AE terms and con meds, which the stripes cannot name.
  for (nm in intersect(c("trt", "resp"), names(parts))) {
    parts[[nm]]$Row <- rep(NA_character_, length(parts[[nm]]$USUBJID))
  }
  rec <- tl_bind(parts)
  extra <- list(
    if (!is.null(rec)) tl_event_rows(rec, sl, opt),
    if (!is.null(resp_events)) {
      tl_keep(resp_events, resp_events$USUBJID %in% sl$USUBJID)
    },
    if (!is.null(trt_events)) {
      tl_keep(trt_events, trt_events$USUBJID %in% sl$USUBJID)
    },
    if (opt$death) {
      pt_disc_rows(tb$adsl, sl, parts$trt, opt$disc_show, cutoff, tb$ds)
    },
    pt_patient_rows(sl, opt, resp_bor)
  )
  out <- tl_bind(c(list(rec), extra))
  # Death before progression, so it keeps the timeline's cross.
  opt$events <- c("Serious AE", "Fatal AE", "Death", "Progression",
                  pt_reason_levels(out$.event))
  out <- tl_finish(out, sl, opt, group)
  # The legend heads the tagged events (reasons, dose changes) with it.
  if (!is.null(out$.tag)) attr(out$.tag, "label") <- "Tag"
  # The reason tags' legend groups, treatment first; the end-of-study tags
  # draw inverted (the lane's event_tag_group).
  if (!is.null(out$.tag_group)) {
    out$.tag_group <- factor(out$.tag_group, levels = unname(PT_DISC_TYPE))
  }
  # The section an opened row is listed under (the table's row_sections).
  open <- !is.na(out$Row) & out$.lane %in% c("Adverse events", "Con meds")
  out$.section <- ifelse(open, as.character(out$.lane), NA_character_)
  # The patient columns' labels name them in the column picker and headers;
  # subsetting the patients on the way dropped them.
  for (nm in intersect(attr(sl, "pcols"), names(tb$adsl))) {
    lab <- attr(tb$adsl[[nm]], "label", exact = TRUE)
    if (!is.null(lab) && nm %in% names(out)) attr(out[[nm]], "label") <- lab
  }
  # The rows name patients by SUBJID (pp_subject_label()); the block groups
  # by it. USUBJID stays in the frame as the key clicks and records match on.
  out$SUBJID <- pp_subject_label(tb$adsl, out$USUBJID)
  attr(out$SUBJID, "label") <- "Patient"
  out <- pt_with_records(out, records, sl)
  out <- pt_day_range(out, day_from, day_to)
  attr(out, "pt_terms") <- seen
  out
}

# The axis range the reader set (`day_from`, `day_to`, either NULL or NA for
# the data's end), as the start column's `blockr_domain`: the timeline column
# (blockr.viz's spans) cuts its axis there.
pt_day_range <- function(frame, day_from = NULL, day_to = NULL) {
  num <- function(x) {
    x <- suppressWarnings(as.numeric(unlist(x)))[1L]
    if (length(x) && is.finite(x)) x else NA_real_
  }
  lim <- c(num(day_from), num(day_to))
  if (all(is.na(lim)) || !"Start" %in% names(frame)) return(frame)
  attr(frame$Start, "blockr_domain") <- lim
  frame
}

# --- inputs ----------------------------------------------------------------

# The tables, normalised as the patient profile does: ADSL and those of the
# layers drawn.
pt_tables <- function(data, layers) {
  if (is.data.frame(data)) data <- list(adae = data)
  tabs <- if (inherits(data, "dm")) dm::dm_get_tables(data) else data
  if (!is.list(tabs)) {
    stop("The patient timeline needs a dm with adsl.", call. = FALSE)
  }
  names(tabs) <- tolower(names(tabs))
  tabs <- pp_normalize_tables(tabs)$tables
  get <- function(nm) {
    x <- tabs[[nm]]
    if (!is.null(x)) as.data.frame(x)
  }
  out <- list(adsl = get("adsl"), adae = get("adae"), adcm = get("adcm"),
              adex = get("adex"), adrs = get("adrs"),
              ds = get("adds") %||% get("ds"))
  if (is.null(out$adsl) && is.null(out$adae)) {
    stop("The patient timeline needs adsl in its input.", call. = FALSE)
  }
  need <- c(Response = "adrs", "Adverse events" = "adae",
            "Con meds" = "adcm")
  need <- need[names(need) %in% layers]
  others <- setdiff(layers, names(need))
  if (length(need) && !length(others) &&
        all(vapply(out[need], is.null, NA))) {
    stop("The patient timeline needs ", paste(need, collapse = " or "),
         " in its input.", call. = FALSE)
  }
  out
}

# The column the patients are grouped by: the setting (`PT_NO_GROUP`: none),
# else the population filter's `Group`, else the study's arm
# (pt_arm_column()).
pt_group <- function(group, roles, adsl) {
  group <- as.character(unlist(group %||% character()))
  group <- group[!is.na(group) & nzchar(trimws(group))]
  if (length(group)) {
    group <- trimws(group[[1L]])
    if (identical(group, PT_NO_GROUP)) return(NULL)
    return(group)
  }
  if ("Group" %in% names(adsl)) return("Group")
  pt_arm_column(roles, adsl)
}

# The study's arm: the declared one, else the first usual one ADSL has.
pt_arm_column <- function(roles, adsl) {
  if (length(roles$arm) && nzchar(roles$arm)) return(roles$arm)
  hit <- intersect(c("ACTARM", "TRT01A", "ARM"), names(adsl))
  if (length(hit)) hit[[1L]]
}

# The "Group by" value of no grouping.
PT_NO_GROUP <- "(none)"

#' What the patient timeline can group its patients by
#'
#' The "Group by" choices of the patient timeline's gear: no grouping, first
#' as in the other selects, then the population filter's `Group` column when
#' ADSL has one, the study's arm, and every other ADSL column. Each named by
#' the column's label and name.
#'
#' @param data The block's input dm.
#' @param roles The study's roles ([patient_timeline_roles()]).
#' @return A named character vector, the second the default.
#' @export
patient_timeline_groups <- function(data, roles = NULL) {
  adsl <- tryCatch(pt_tables(data, "Treatment")$adsl, error = function(e) NULL)
  cols <- names(adsl)
  first <- c(if ("Group" %in% cols) "Group", pt_arm_column(roles, adsl))
  cols <- unique(c(first, setdiff(cols, c("USUBJID", TL_FRAME_OWN))))
  lab <- vapply(cols, function(nm) {
    l <- attr(adsl[[nm]], "label", exact = TRUE)
    if (identical(nm, "Group")) return("Group (population filter)")
    if (is.character(l) && length(l) == 1L && nzchar(l) && l != nm) {
      paste0(l, " (", nm, ")")
    } else {
      nm
    }
  }, "")
  stats::setNames(c(PT_NO_GROUP, cols), c("No grouping", lab))
}

# The study's roles from the board's "study_roles" option, NULL outside a
# board or when the board has none.

#' The study's roles, as the board declares them
#'
#' Reads the "study_roles" board option ([new_study_roles_option()]) of the
#' board the calling block sits on, so the patient timeline picks the arm
#' and severity columns the patient profile picks. Called in the block's
#' prepare script.
#'
#' @return A list (`arm`, `severity`, `timeline`, `indication`, `subject`;
#'   `NULL` where not declared), or `NULL` outside a board.
#' @export
patient_timeline_roles <- function() {
  session <- tryCatch(blockr.core::get_session(), error = function(e) NULL)
  if (is.null(session)) return(NULL)
  val <- tryCatch(
    blockr.core::get_board_option_or_null("study_roles", session),
    error = function(e) NULL
  )
  if (is.null(val)) return(NULL)
  val <- study_roles_normalize(val)
  lapply(val, function(v) if (length(v) && nzchar(v)) v)
}

# --- AEs: colour and term picks ---------------------------------------------

# The patient profile's severity colours (pp_sev_colors), under the
# timeline's level names: what both draw where the board's scale map does not
# bind the severity column.
pt_ae_palette <- function() {
  c(Mild = pp_sev_colors[["MILD"]], Moderate = pp_sev_colors[["MODERATE"]],
    Severe = pp_sev_colors[["SEVERE"]],
    stats::setNames(unname(pp_sev_colors[as.character(1:5)]),
                    paste("Grade", 1:5)),
    AE = AET_COLOURS[["AE"]])
}

#' The terms a patient timeline can narrow its AEs or con meds to
#'
#' Every value of each coding level the study carries, coarsest first, as
#' "Body System or Organ Class: Cardiac disorders". The levels are the
#' patient profile's find box levels, each named by the data's label for its
#' column, else as the profile names it ("System organ class").
#'
#' With `level`, the rows the timeline draws at that level, from the records
#' it draws: the block's input as filtered upstream, its own patients, and
#' the record settings passed in `...` (`ae_records`, `ae_show`,
#' `cm_records`). These are the choices of the subtitle's "showing" word.
#' They come most patients first, and carry two attributes for the word's
#' menu: `labels`, the terms alone ("Cardiac disorders"), and `notes`, how
#' many patients have each ("12 patients").
#'
#' @param data The block's input dm.
#' @param what `"ae"` or `"cm"`.
#' @param level A term column, as [timeline_lane_choices()] offers them, or
#'   `NULL` for every level.
#' @param ... With `level`, settings of [patient_timeline_frame()] that
#'   decide which records are drawn.
#' @return A character vector; one placeholder when the table is missing.
#' @export
patient_timeline_terms <- function(data, what = c("ae", "cm"), level = NULL,
                                   ...) {
  what <- match.arg(what)
  tb <- tryCatch(pt_tables(data, character()), error = function(e) NULL)
  tbl <- if (identical(what, "ae")) tb$adae else tb$adcm
  none <- paste("No", if (what == "ae") "AE" else "con med",
                "terms in the data")
  level <- as.character(unlist(level))
  if (length(level)) {
    return(pt_level_terms(data, tbl, toupper(level[[1L]]), what, ...) %||%
             none)
  }
  levels <- if (identical(what, "ae")) PP_AE_LEVELS else PP_CM_LEVELS
  groups <- if (!is.null(tbl)) pp_find_vocab(tbl, levels)
  out <- unlist(lapply(groups, function(g) {
    v <- vapply(g$options, `[[`, character(1L), "value")
    paste0(g$label, ": ", aet_title(v))
  }), use.names = FALSE)
  if (length(out)) out else none
}

# The rows the timeline draws at one level, most patients first, as "Label:
# term" with the terms alone and their patient counts as attributes. Read
# off the frame of that one layer. NULL with nothing drawn.
pt_level_terms <- function(data, tbl, col, what, ...) {
  if (!is.data.frame(tbl) || !nrow(tbl)) return(NULL)
  # A column the table lacks would draw the preferred terms instead.
  if (!col %in% toupper(names(tbl))) return(NULL)
  layer <- if (identical(what, "ae")) "Adverse events" else "Con meds"
  args <- c(list(data, layers = layer), list(...))
  args[[paste0(what, "_lanes")]] <- col
  args[c("ae_terms", "cm_terms")] <- NULL
  f <- tryCatch(do.call(patient_timeline_frame, args),
                error = function(e) NULL)
  seen <- attr(f, "pt_terms")
  seen <- seen[seen$what %in% what & !seen$term %in% PP_LANE_UNCODED, ,
               drop = FALSE]
  if (!nrow(seen)) return(NULL)
  n <- table(seen$term)
  ord <- order(-as.integer(n), names(n))
  terms <- names(n)[ord]
  n <- as.integer(n)[ord]
  names(tbl) <- toupper(names(tbl))
  levels <- pt_term_levels(tbl, what)
  label <- names(levels)[match(col, levels)]
  if (is.na(label)) label <- col
  out <- paste0(label, ": ", terms)
  attr(out, "labels") <- terms
  attr(out, "notes") <- paste(n, ifelse(n == 1L, "patient", "patients"))
  out
}

# Every term column the timeline's picks may name, label -> column: the
# lanes, labelled by the data where it labels them, then the profile's own
# names, so a pick written either way is read.
pt_term_levels <- function(tbl, what) {
  lanes <- if (identical(what, "ae")) {
    c(PP_AE_LANES, "System organ class" = "AESOC")
  } else {
    PP_CM_LANES
  }
  if (is.data.frame(tbl)) {
    names(tbl) <- toupper(names(tbl))
    # AESOC stands in for AEBODSYS only where the table lacks it.
    if ("AEBODSYS" %in% names(tbl) || !"AESOC" %in% names(tbl)) {
      lanes <- lanes[lanes != "AESOC"]
    }
    lanes <- c(pp_level_labels(tbl, lanes), lanes)
  }
  lanes[!duplicated(paste(names(lanes), lanes))]
}

#' The term columns a timeline's opened patients can take a row per
#'
#' The choices of the timeline's "Open into one row per" word: for AEs the
#' reported term up to the system organ class, for con meds the reported and
#' standardized name and the class, specific to broad. Only the columns the
#' data has values in are offered, labelled by the data's own column labels
#' where it has them.
#'
#' @param data The block's input dm.
#' @param what `"ae"` or `"cm"`.
#' @return A named character vector, labels as names and columns as values,
#'   with a `"default"` attribute: the position of the coded name
#'   (`AEDECOD`, `CMDECOD`), else 1. With no table or none of the columns,
#'   all of them.
#' @export
timeline_lane_choices <- function(data, what = c("ae", "cm")) {
  what <- match.arg(what)
  # The profile's lanes (pp-lanes.R), with AESOC for a table without
  # AEBODSYS: the timeline reads the dm as it comes.
  all <- if (identical(what, "ae")) {
    c(PP_AE_LANES, "System organ class" = "AESOC")
  } else {
    PP_CM_LANES
  }
  tb <- tryCatch(pt_tables(data, character()), error = function(e) NULL)
  tbl <- if (identical(what, "ae")) tb$adae else tb$adcm
  out <- all
  if (is.data.frame(tbl)) {
    names(tbl) <- toupper(names(tbl))
    have <- all[all %in% names(tbl)]
    have <- have[vapply(have, function(col) pp_has_values(tbl[[col]]),
                        logical(1L))]
    if (all(c("AEBODSYS", "AESOC") %in% have)) have <- have[have != "AESOC"]
    if (length(have)) out <- pp_level_labels(tbl, have)
  }
  at <- match(if (identical(what, "ae")) "AEDECOD" else "CMDECOD", out)
  attr(out, "default") <- if (is.na(at)) 1L else at
  out
}

#' The drugs a patient timeline can narrow its treatment to
#'
#' Each drug ADEX names (`EXTRT`), as the drug lines name it: the choices of
#' the block's "Drugs" row.
#'
#' @param data The block's input dm.
#' @return A character vector, sorted; one placeholder without ADEX or drugs.
#' @export
timeline_drug_choices <- function(data) {
  tb <- tryCatch(pt_tables(data, character()), error = function(e) NULL)
  raw <- if (!is.null(tb$adex)) aet_col(tb$adex, c("EXTRT", "CMDECOD"))
  out <- unique(swimmer_drug_name(as.character(raw)))
  out <- sort(out[!is.na(out) & nzchar(out)])
  if (length(out)) out else "No drugs in the data"
}

# Term choices back to find picks: "Body System or Organ Class: Cardiac
# disorders" is list(col = "AEBODSYS", value = "Cardiac disorders"). A level
# reads as the data's label for its column, else as the lanes or the profile
# name it.
pt_picks <- function(terms, what, tbl = NULL) {
  terms <- as.character(unlist(terms))
  terms <- terms[!is.na(terms) & nzchar(terms)]
  if (!length(terms)) return(list())
  levels <- pt_term_levels(tbl, what)
  old <- if (identical(what, "ae")) PP_AE_LEVELS else PP_CM_LEVELS
  old <- c(pp_level_names(tbl, old), old)
  levels <- c(levels, stats::setNames(names(old), unname(old)))
  lab <- sub(": .*$", "", terms)
  val <- sub("^[^:]*: ", "", terms)
  col <- unname(levels)[match(lab, names(levels))]
  keep <- !is.na(col)
  unname(Map(function(c, v) list(col = c, value = v), col[keep], val[keep]))
}

# Which records of `tbl` the picks keep, or NULL when they keep all. A pick
# at the level the rows open into names a row as drawn (an uncoded con med
# by its reported name); one at another level a value of its column. Every
# drawn row picked is no pick: the reader ticked All.
pt_pick_keep <- function(tbl, terms, what, lane, drawn) {
  picks <- pt_picks(terms, what, tbl)
  if (!length(picks) || !is.data.frame(tbl)) return(NULL)
  at_lane <- vapply(picks, function(p) identical(p$col, lane), NA)
  vals <- toupper(vapply(picks[at_lane], `[[`, "", "value"))
  drawn <- unique(toupper(as.character(drawn)))
  if (all(at_lane) && length(drawn) && all(drawn %in% vals)) return(NULL)
  row <- if (identical(what, "ae")) pt_ae_row else pt_cm_row
  keep <- rep(FALSE, nrow(tbl))
  if (any(at_lane)) keep <- keep | toupper(row(tbl, lane)) %in% vals
  if (!all(at_lane)) {
    search <- if (identical(what, "ae")) PP_AE_SEARCH else PP_CM_SEARCH
    keep <- keep | pp_find_match(tbl, picks[!at_lane], search)
  }
  keep
}

# The AE and con med rows drawn, one record per patient and row.
pt_terms_seen <- function(parts) {
  out <- lapply(intersect(c("ae", "cm"), names(parts)), function(nm) {
    p <- parts[[nm]]
    unique(data.frame(what = rep(nm, length(p$USUBJID)),
                      USUBJID = as.character(p$USUBJID),
                      term = as.character(p$Row),
                      stringsAsFactors = FALSE))
  })
  do.call(rbind, out)
}

# A patient whose AEs or con meds all sit on one row, with nothing else of
# theirs drawn in lanes (treatment, response), would show that row twice: as
# the patient row's summary and as the one row it opens into. Its records
# move onto the patient row instead, which then has nothing to open.
pt_flat_rows <- function(parts) {
  open <- intersect(c("ae", "cm"), names(parts))
  if (!length(open)) return(parts)
  lanes <- unique(unlist(lapply(parts[intersect(c("trt", "resp"),
                                                names(parts))],
                                `[[`, "USUBJID")))
  id <- unlist(lapply(parts[open], `[[`, "USUBJID"), use.names = FALSE)
  row <- unlist(lapply(parts[open], function(p) as.character(p$Row)),
                use.names = FALSE)
  part <- rep(open, vapply(parts[open], function(p) length(p$USUBJID), 1L))
  n <- tapply(paste(part, row, sep = "\r"), id,
              function(x) length(unique(x)))
  flat <- setdiff(names(n)[n == 1L], lanes)
  for (nm in open) {
    p <- parts[[nm]]
    at <- p$USUBJID %in% flat
    if (any(at)) {
      p$Row[at] <- NA_character_
      parts[[nm]] <- p
    }
  }
  parts
}

# --- response ---------------------------------------------------------------

# Response runs from ADRS (swimmer_resp_rows()), on a row "Response". The
# first progression and each patient's best response travel as attributes:
# the progression marks the patient row, the best response its listing.
tl_response <- function(adrs, sl, opt, cutoff) {
  rs <- swimmer_response(adrs, opt$response)
  rs <- rs[rs$USUBJID %in% sl$USUBJID & !is.na(sl$T0[match(rs$USUBJID,
                                                          sl$USUBJID)]), ,
           drop = FALSE]
  if (!is.na(cutoff)) rs <- rs[rs$ADT <= cutoff, , drop = FALSE]
  if (!nrow(rs)) return(NULL)
  ids <- sl$USUBJID
  t0 <- stats::setNames(sl$T0, ids)
  # The last run ends at last contact (or the cutoff), never before the last
  # assessment.
  end <- if (identical(opt$ongoing, "last contact")) {
    lc <- sl$LSTALVDT
    lc[is.na(lc)] <- sl$TRTEDT[is.na(lc)]
    lc
  } else {
    rep(cutoff, length(ids))
  }
  fu <- stats::setNames(as.numeric(end), ids)
  last <- tapply(as.numeric(rs$ADT), rs$USUBJID, max)
  fu[names(last)] <- pmax(fu[names(last)], last, na.rm = TRUE)
  r <- swimmer_resp_rows(rs, fu, t0)
  n <- length(r$USUBJID)
  read <- as.character(r$colour)
  p <- list(
    USUBJID = r$USUBJID, Row = rep("Response", n),
    .src = rep("Response", n), Start = r$start,
    End = pmax(r$end, r$start + 0.6), .open = rep(FALSE, n),
    .colour = read, .label = r$label, Type = rep("Response", n),
    Details = ifelse(read == "Not assessed", NA_character_,
                     paste0(read, " (", opt$response, ")")),
    Days = paste0("Day ", r$start, " to ", round(r$end)),
    .svar = ifelse(read == "Not assessed", NA_character_, "response"),
    .skey = ifelse(read == "Not assessed", NA_character_, read)
  )
  p <- tl_keep(p, is.finite(p$Start))
  pd <- swimmer_pd_rows(rs, t0)
  if (!is.null(pd)) {
    m <- length(pd$USUBJID)
    attr(p, "pt_events") <- list(
      USUBJID = pd$USUBJID, Row = rep(NA_character_, m),
      .event_x = pd$event_day, .event = rep("Progression", m)
    )
  }
  attr(p, "pt_bor") <- stats::setNames(swimmer_bor_of(rs, ids), ids)
  p
}

# --- discontinuation, patient records ---------------------------------------

# The discontinuation reasons as two-letter tags, in the swimmer's
# categories (swimmer_reason_category()): why treatment stopped (ADSL
# DCTREAS) at the last dose, and why the patient left the study (DCSREAS) at
# the end of study (EOSDT, else RFENDT). Each is read from its own column.
# A completed or ongoing disposition, or a death, has no tag; an end-of-study
# tag that repeats the treatment reason's category is left out. With
# treatment drawn, both sit on the unnamed lane above the drugs: ADSL says
# why treatment stopped, not which drug. A drug's own reason, when DS names
# the drug, tags the end of its line (pt_drug_reason_rows()). `show` is one
# of PT_DISC_SHOW.
pt_disc_rows <- function(adsl, sl, trt = NULL, show = "both",
                         cutoff = NA, ds = NULL) {
  at <- match(sl$USUBJID, as.character(adsl$USUBJID))
  one <- function(col, date, kind) {
    raw <- aet_col(adsl, col)
    why <- swimmer_reason(raw)
    if (is.null(why)) return(NULL)
    why <- why[at]
    cat <- swimmer_reason_category(why)
    x <- aet_day(date, sl$T0)
    keep <- !is.na(cat$tag) & is.finite(x)
    if (!is.na(cutoff)) keep <- keep & !is.na(date) & date <= cutoff
    if (!any(keep)) return(NULL)
    list(USUBJID = sl$USUBJID[keep], .event_x = x[keep],
         .event = pt_disc_level(cat$name[keep], kind), .tag = cat$tag[keep],
         Type = rep(PT_DISC_TYPE[[kind]], sum(keep)),
         .tag_group = rep(PT_DISC_TYPE[[kind]], sum(keep)),
         Details = why[keep])
  }
  eos_dt <- aet_date(aet_col(adsl, c("EOSDT", "RFENDT")))
  out <- list(
    trt = if (show %in% c("both", "treatment")) {
      one("DCTREAS", sl$TRTEDT, "trt")
    },
    eos = if (show %in% c("both", "end of study") && !is.null(eos_dt)) {
      one("DCSREAS", eos_dt[at], "eos")
    }
  )
  if (!is.null(out$trt) && !is.null(out$eos)) {
    e <- out$eos
    k <- match(e$USUBJID, out$trt$USUBJID)
    same <- out$trt$.tag[k] == e$.tag
    same[is.na(same)] <- FALSE
    out$eos <- if (all(same)) NULL else lapply(e, `[`, !same)
  }
  # A patient without drug lines keeps the tags on the main lane.
  lined <- if (is.null(trt)) character() else unique(trt$USUBJID)
  for (kind in intersect(c("trt", "eos"), names(out))) {
    if (is.null(out[[kind]])) next
    out[[kind]]$.lane_at <- ifelse(out[[kind]]$USUBJID %in% lined,
                                   PT_STUDY_LANE, NA_character_)
  }
  if (show %in% c("both", "treatment")) {
    out$drug <- pt_drug_reason_rows(ds, sl, trt, cutoff, out$trt)
  }
  out <- Filter(Negate(is.null), out)
  if (!length(out)) return(NULL)
  nms <- names(out[[1L]])
  rows <- lapply(nms, function(nm) {
    unlist(lapply(out, `[[`, nm), use.names = FALSE)
  })
  stats::setNames(rows, nms)
}

# A drug's own discontinuation reason: a DS (or ADaM ADDS) disposition event
# whose DSSCAT names the drug as ADEX does (case aside), tagged at the end of
# that drug's line, on its lane (pp_ds_drug_reasons() reads DS). Only
# drugs drawn (and picked) have a line, so a DSSCAT that names none, or a
# drug still on, tags nothing. A tag that repeats `adsl_trt` (the ADSL
# reason, same patient, day and category, on the lane above) is left out.
pt_drug_reason_rows <- function(ds, sl, trt, cutoff = NA, adsl_trt = NULL) {
  if (is.null(trt) || !length(trt$USUBJID)) return(NULL)
  r <- pp_ds_drug_reasons(ds)
  if (is.null(r)) return(NULL)
  r <- r[r$USUBJID %in% sl$USUBJID, , drop = FALSE]
  if (!is.na(cutoff)) r <- r[is.na(r$date) | r$date <= cutoff, , drop = FALSE]
  # Each drug's line end, by patient and lowercased lane; a drug with an
  # open record is still on.
  lane <- as.character(trt$.lane_at)
  key <- paste(trt$USUBJID, tolower(lane), sep = "\r")
  end <- tapply(trt$End, key, max, na.rm = TRUE)
  op <- trt$.open %||% rep(FALSE, length(lane))
  on <- tapply(op %in% TRUE, key, any)
  lane_of <- tapply(lane, key, `[[`, 1L)
  k <- paste(r$USUBJID, r$key, sep = "\r")
  keep <- k %in% names(end)
  keep[keep] <- !on[k[keep]] & is.finite(end[k[keep]])
  if (!any(keep)) return(NULL)
  r <- r[keep, , drop = FALSE]
  k <- k[keep]
  rows <- list(
    USUBJID = r$USUBJID, .event_x = unname(end[k]),
    .event = pt_disc_level(r$name, "trt"), .tag = r$tag,
    Type = rep(PT_DISC_TYPE[["trt"]], nrow(r)),
    .tag_group = rep(PT_DISC_TYPE[["trt"]], nrow(r)),
    Details = r$reason, .lane_at = unname(lane_of[k])
  )
  if (!is.null(adsl_trt)) {
    a <- paste(adsl_trt$USUBJID, adsl_trt$.event_x, adsl_trt$.tag)
    b <- paste(rows$USUBJID, rows$.event_x, rows$.tag)
    rows <- lapply(rows, `[`, !b %in% a)
    if (!length(rows$USUBJID)) return(NULL)
  }
  rows
}

# The lane above the drugs that carries the ADSL reasons: why treatment
# stopped and why the patient left the study. viz draws a thin lane without
# its name, so this is a key only.
PT_STUDY_LANE <- "Study"

# Which discontinuation reasons the timeline tags.
PT_DISC_SHOW <- c("both", "treatment", "end of study")
PT_DISC_TYPE <- c(trt = "Treatment discontinuation", eos = "End of study")

# A reason's event level: the category for treatment, prefixed for the end
# of study so the two never share a level. The legend shows the category
# alone, under its group.
pt_disc_level <- function(name, kind) {
  if (identical(kind, "eos")) paste("End of study:", name) else name
}

# --- treatment --------------------------------------------------------------

# A thin line per drug: its ADEX records as the patient profile draws them
# (pp_ex_runs()), a one-day record a ring, moved from the days from the
# first dose to the timeline's (from `opt$origin`). Nothing is inferred from
# the gaps between doses. The drugs' order and colours travel as attributes.
pt_drug_lines <- function(tb, sl, opt, cutoff) {
  if (is.null(tb$adex)) return(NULL)
  ss <- swimmer_subjects(tb$adsl)
  ss <- ss[ss$USUBJID %in% sl$USUBJID & !is.na(ss$TRTSDT), , drop = FALSE]
  ex <- swimmer_exposure(tb$adex, ss, role = "study")
  if (is.null(ex) || !nrow(ex)) return(NULL)
  ex <- swimmer_close_study(ex, ss)
  if (!is.na(cutoff)) {
    ex <- ex[ex$start <= cutoff, , drop = FALSE]
    ex$end[!is.na(ex$end) & ex$end > cutoff] <- NA
  }
  if (!nrow(ex)) return(NULL)
  ex$open <- is.na(ex$end)
  ex$end[ex$open] <- if (is.na(cutoff)) ex$start[ex$open] else cutoff
  t0 <- stats::setNames(ss$TRTSDT, ss$USUBJID)
  # Every drug has its lane: swimmer_fold() only orders study drugs.
  ex <- swimmer_fold(ex, Inf, t0)
  r <- pp_ex_runs(data.frame(
    USUBJID = ex$USUBJID, drug = ex$drug, start = as.numeric(ex$start),
    end = as.numeric(ex$end), dose = ex$dose, unit = ex$unit,
    open = ex$open, stringsAsFactors = FALSE
  ))
  if (is.null(r)) return(NULL)
  # Day 1 is the first dose here; the timeline's day 1 is the origin.
  shift_of <- function(ids) {
    aet_day(t0[ids], sl$T0[match(ids, sl$USUBJID)]) - 1
  }
  tt <- as.numeric(t0[r$USUBJID])
  st <- swimmer_x(r$start, tt)
  en <- swimmer_x(r$end, tt)
  shift <- shift_of(r$USUBJID)
  lane <- r$drug
  n <- nrow(r)
  dose <- ifelse(nzchar(r$txt), paste0(", ", r$txt), "")
  days <- ifelse(
    r$dot, swimmer_day_txt(st),
    paste0(swimmer_day_txt(st), " to ",
           sub("^Day ", "", swimmer_day_txt(en, r$open)))
  )
  raw <- unique(as.character(aet_col(tb$adex, c("EXTRT", "CMDECOD"))))
  k <- match(lane, swimmer_drug_name(raw))
  p <- list(
    USUBJID = r$USUBJID, Row = lane, .src = rep("Treatment", n),
    Start = st + shift, End = en + shift,
    .open = r$open, .colour = lane,
    .style = ifelse(r$dot, "dot", NA_character_), .label = lane,
    Type = rep("Treatment", n),
    Details = paste0(lane, dose, ifelse(r$daily, " daily", "")),
    Days = paste0(days, ifelse(r$changed, paste0(", from ", r$prev), "")),
    .svar = ifelse(is.na(k), NA_character_, "drug"), .skey = raw[k],
    .lane_at = lane
  )
  drugs <- levels(ex$lane)
  drugs <- drugs[drugs %in% lane]
  attr(p, "pt_lanes") <- drugs
  attr(p, "pt_palette") <- pt_drug_palette(drugs)
  ch <- if (isTRUE(opt$dose_tags)) which(r$changed) else integer()
  attr(p, "pt_events") <- if (length(ch)) {
    x <- st[ch]
    pt_change_events(list(
      USUBJID = r$USUBJID[ch], event_day = x,
      event = rep("Dose change", length(ch)),
      tag = sub(" .*$", "", r$txt[ch]), lane = lane[ch],
      tip = paste0("Dose change, ", tolower(swimmer_day_txt(x)),
                   " \u00b7 ", lane[ch], ", ", r$prev[ch], " to ", r$txt[ch])
    ), shift[ch])
  }
  p
}

# Dose changes (tagged events on a drug's lane) as the timeline's events, moved by `shift` days. NULL without any.
pt_change_events <- function(ch, shift) {
  m <- length(ch$USUBJID)
  if (!m) return(NULL)
  tip <- as.character(ch$tip)
  list(
    USUBJID = ch$USUBJID, Row = rep(NA_character_, m),
    .event_x = ch$event_day + shift,
    .event = as.character(ch$event), .tag = as.character(ch$tag),
    .lane_at = as.character(ch$lane), Type = rep("Treatment", m),
    Details = sub("^.*? \u00b7 ", "", tip),
    Days = paste("Day", ifelse(ch$event_day + shift >= 1,
                               ch$event_day + shift,
                               ch$event_day + shift - 1))
  )
}

# The swimmer's drug colours: its drug palette in lane order, placebo and
# "Other" grey.
pt_drug_palette <- function(drugs) {
  col <- stats::setNames(rep_len(SWIMMER_DRUGS, length(drugs)), drugs)
  col[grepl("placebo", drugs, ignore.case = TRUE)] <- "#8f9bb3"
  col[drugs == "Other"] <- "#a3a9b4"
  col
}

# The treatment part with the picked drugs only (ADEX names, as
# timeline_drug_choices() offers them): the others' lines or bars, dose
# changes, lanes and colours go. The picked keep the colours they have among
# all drugs.
pt_drug_pick <- function(p, drugs) {
  if (is.null(p)) return(NULL)
  keep <- swimmer_drug_name(as.character(unlist(drugs)))
  ev <- attr(p, "pt_events")
  lanes <- attr(p, "pt_lanes")
  pal <- attr(p, "pt_palette")
  p <- tl_keep(p, p$.lane_at %in% keep)
  if (!is.null(ev)) {
    ev <- tl_keep(ev, ev$.lane_at %in% keep)
    if (!length(ev$USUBJID)) ev <- NULL
  }
  attr(p, "pt_events") <- ev
  attr(p, "pt_lanes") <- lanes[lanes %in% keep]
  attr(p, "pt_palette") <- pal[names(pal) %in% keep]
  p
}

# The timeline's dose bars (tl_treatment()), each drug on a lane of its own.
pt_dose_bars <- function(adex, sl, opt, cutoff) {
  p <- tl_treatment(adex, sl, opt, cutoff)
  if (is.null(p) || !length(p$USUBJID)) return(NULL)
  p$.lane_at <- p$Row
  attr(p, "pt_lanes") <- sort(unique(p$Row))
  p
}

# One record per patient with no row: days on treatment, status and best
# response.
pt_patient_rows <- function(sl, opt, bor = NULL) {
  p <- tl_patient_rows(sl, opt)
  p$.status <- ifelse(!is.na(sl$DTHDT), "Died",
                      ifelse(is.na(sl$TRTEDT), "On treatment",
                             "Off treatment"))
  p$.bor <- if (length(bor)) unname(bor[sl$USUBJID]) else
    rep(NA_character_, nrow(sl))
  p
}

# The discontinuation categories drawn, the treatment reasons before the
# end-of-study ones, each the most frequent first.
pt_reason_levels <- function(ev) {
  ev <- ev[!is.na(ev)]
  why <- ev[!ev %in% c("Serious AE", "Fatal AE", "Progression", "Death")]
  if (!length(why)) return(character())
  tab <- table(why)
  eos <- startsWith(names(tab), pt_disc_level("", "eos"))
  names(tab)[order(eos, -tab, names(tab))]
}

# --- order -----------------------------------------------------------------

# The listing columns the patients can be sorted by, and how: the summary of
# patient_timeline_columns() named, its value per patient and its direction.
PT_SORTS <- list(
  `Days on treatment` = list(f = function(d) d$.days_trt, fn = "max",
                             desc = TRUE),
  `Best response` = list(f = function(d) match(d$.bor, SWIMMER_BOR),
                         fn = "min", desc = FALSE),
  Status = list(f = function(d) d$.status, fn = "first", desc = FALSE),
  AEs = list(f = function(d) d$.ae %in% 1, fn = "sum", desc = TRUE),
  Ongoing = list(f = function(d) d$.ae_open %in% 1, fn = "sum", desc = TRUE),
  Serious = list(f = function(d) d$.ae_ser %in% 1, fn = "sum", desc = TRUE),
  `Worst AE` = list(f = function(d) as.integer(d$.worst), fn = "max",
                    desc = TRUE),
  `Con meds` = list(f = function(d) d$.cm %in% 1, fn = "sum", desc = TRUE),
  `New on treatment` = list(f = function(d) d$.cm_new %in% 1, fn = "sum",
                            desc = TRUE)
)

# The column each saved "Sort patients by" now sorts by.
PT_ORDER_COLUMNS <- c(
  "days on treatment" = "Days on treatment", "number of AEs" = "AEs",
  "worst AE" = "Worst AE", "best response" = "Best response",
  "ongoing AEs" = "Ongoing", "number of con meds" = "Con meds"
)

#' Sort the patient timeline's patients by a listing column
#'
#' The last step of the patient timeline's prepare script: the patients in
#' the order of the first listing column, each patient's records kept
#' together and in order. The gear sets `by` to that column, so a column the
#' script adds sorts too.
#'
#' @param frame The frame of [patient_timeline_frame()], with any columns
#'   the script adds.
#' @param by A listing column of the gear ("AEs", "Worst AE", ...; counts,
#'   days and the worst AE largest first, the best response best first) or
#'   a column of `frame` (its first value per patient, smallest or first
#'   level first). Empty, or a column the frame lacks: by patient.
#' @return `frame`, its rows reordered.
#' @export
patient_timeline_sort <- function(frame, by = "") {
  by <- as.character(unlist(by %||% ""))[1L]
  id <- as.character(frame$USUBJID)
  if (!length(id)) return(frame)
  ids <- unique(id)
  first_of <- function(x) {
    has <- !is.na(x)
    x[has][match(ids, id[has])]
  }
  per <- function(x, fn) {
    if (fn == "first") return(first_of(x))
    x <- as.numeric(x)
    v <- vapply(split(x, factor(id, levels = ids)), function(z) {
      z <- z[!is.na(z)]
      if (!length(z)) return(NA_real_)
      switch(fn, sum = sum(z), max = max(z), min = min(z))
    }, numeric(1L))
    unname(v)
  }
  s <- if (!is.na(by) && nzchar(by)) PT_SORTS[[by]]
  key <- if (!is.null(s)) {
    v <- per(s$f(frame), s$fn)
    if (s$desc) {
      if (is.numeric(v)) -v else stats::setNames(-xtfrm(v), NULL)
    } else {
      v
    }
  } else if (!is.na(by) && nzchar(by) && by %in% names(frame)) {
    x <- frame[[by]]
    v <- first_of(x)
    if (is.factor(x)) as.integer(factor(v, levels = levels(x))) else v
  }
  ord <- if (is.null(key)) order(ids) else order(key, ids, na.last = TRUE)
  o <- order(match(id, ids[ord]), seq_along(id))
  out <- frame[o, , drop = FALSE]
  # `[` drops a column's label and colour attributes, and the frame's own.
  for (nm in names(frame)) {
    at <- attributes(frame[[nm]])
    at <- at[setdiff(names(at), c("names", "dim", "dimnames"))]
    if (length(at)) attributes(out[[nm]]) <- c(attributes(out[[nm]]), at[
      setdiff(names(at), names(attributes(out[[nm]])))])
  }
  keep <- setdiff(names(attributes(frame)), c("names", "row.names", "class"))
  for (a in keep) attr(out, a) <- attr(frame, a)
  rownames(out) <- NULL
  out
}
