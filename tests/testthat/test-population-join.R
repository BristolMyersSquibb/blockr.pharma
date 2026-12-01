# join_population(): restore the subjects an event table never mentions.
#
# The numbers here are the reason the block exists. On pharmaverseadam, 29 of
# 254 safety subjects have no adverse event, and they are not spread evenly:
# dividing by "subjects in ADAE" instead of "subjects treated" inflates placebo
# by ~4.8 points and the high-dose arm by ~0.7. Same direction every time --
# it shrinks the apparent difference between arms.

ev <- data.frame(
  USUBJID = c("S1", "S1", "S2"),
  AEDECOD = c("Diarrhoea", "Diarrhoea", "Nausea"),
  AESEV   = c("MILD", "SEVERE", "MILD"),
  stringsAsFactors = FALSE
)
pop <- data.frame(
  USUBJID = c("S1", "S2", "S3", "S4"),
  TRT01A  = c("A", "A", "B", "B"),
  SAFFL   = "Y",
  stringsAsFactors = FALSE
)

test_that("absent subjects come back, with no event columns", {
  out <- join_population(ev, pop)
  expect_equal(nrow(out), 5L)
  expect_setequal(unique(out$USUBJID), c("S1", "S2", "S3", "S4"))
  added <- out[out$USUBJID %in% c("S3", "S4"), ]
  expect_true(all(is.na(added$AEDECOD)))
  expect_true(all(is.na(added$AESEV)))
  # ...and WITH the population's columns, or they could not be grouped.
  expect_equal(added$TRT01A, c("B", "B"))
})

test_that("the events themselves are untouched", {
  out <- join_population(ev, pop)
  kept <- out[!is.na(out$AEDECOD), c("USUBJID", "AEDECOD", "AESEV")]
  rownames(kept) <- NULL
  expect_equal(kept, ev)
})

test_that("counting distinct subjects gives the population, not the events", {
  out <- join_population(ev, pop)
  by_arm <- tapply(out$USUBJID, out$TRT01A, function(x) length(unique(x)))
  expect_equal(as.integer(by_arm[["A"]]), 2L)
  expect_equal(as.integer(by_arm[["B"]]), 2L)  # neither B subject has an event

  # The bug this replaces. Counting from the events alone, arm B does not
  # exist at all -- its two subjects are only in the population -- so a
  # per-arm rate there is either a division by zero or a missing panel.
  ev_arm <- merge(ev, pop[, c("USUBJID", "TRT01A")], by = "USUBJID")
  expect_false("B" %in% ev_arm$TRT01A)
})

test_that("a column the events already carry is NOT joined or renamed", {
  # On ADAE this is the whole point: it carries its own TRT01A and SAFFL, so a
  # blind join produces a .x/.y pair on exactly the two columns the caller
  # needs, and nothing says which to group by.
  ev2 <- transform(ev, TRT01A = "A", SAFFL = "Y")
  out <- join_population(ev2, pop)
  expect_false(any(grepl("\\.(x|y)$", names(out))))
  expect_equal(sum(names(out) == "TRT01A"), 1L)
  # The appended rows still get theirs, from the population side.
  expect_equal(out$TRT01A[out$USUBJID == "S3"], "B")
})

test_that("nothing to add is a no-op, not an error", {
  out <- join_population(ev, pop[pop$USUBJID %in% c("S1", "S2"), ])
  expect_equal(nrow(out), nrow(ev))
})

test_that("a missing identifier is refused, in either input", {
  expect_error(join_population(ev, pop, id = "SUBJID"), "must be present")
  expect_error(join_population(ev[, -1], pop), "must be present")
  expect_error(join_population(ev, "not a frame"), "data frames")
})

test_that("the frame is a valid source for a subject-level denominator", {
  # Two consumers read this frame differently -- a chart counts distinct
  # subjects per panel, a table derives one row per subject and counts those --
  # and they have to agree, or one view's percentages contradict another's.
  # Deduplicating on the identifier is what the table side does.
  out <- join_population(ev, pop)

  chart <- tapply(out$USUBJID, out$TRT01A, function(x) length(unique(x)))

  denom <- unique(out[, c("USUBJID", "TRT01A", "SAFFL")])
  expect_equal(nrow(denom), length(unique(pop$USUBJID)))
  expect_false(any(duplicated(denom$USUBJID)))   # genuinely subject-level
  expect_false(anyNA(denom$TRT01A))              # every subject has an arm
  tbl <- table(denom$TRT01A)

  expect_equal(as.integer(tbl[["A"]]), as.integer(chart[["A"]]))
  expect_equal(as.integer(tbl[["B"]]), as.integer(chart[["B"]]))
})

test_that("the real gap is uneven across arms, which is why it matters", {
  skip_if_not_installed("pharmaverseadam")
  adsl <- pharmaverseadam::adsl
  adae <- pharmaverseadam::adae
  p <- adsl[adsl$SAFFL == "Y", c("USUBJID", "TRT01A", "SAFFL")]
  out <- join_population(adae[, c("USUBJID", "AEDECOD")], p)
  expect_equal(length(unique(out$USUBJID)), nrow(p))
  # Every safety subject present; the ones ADAE never mentions came back.
  expect_equal(sum(is.na(out$AEDECOD)),
               sum(!p$USUBJID %in% adae$USUBJID))
  n_pop <- tapply(out$USUBJID, out$TRT01A, function(x) length(unique(x)))
  n_ev <- tapply(out$USUBJID[!is.na(out$AEDECOD)],
                 out$TRT01A[!is.na(out$AEDECOD)],
                 function(x) length(unique(x)))
  expect_gt(as.integer(n_pop[["Placebo"]]) - as.integer(n_ev[["Placebo"]]),
            as.integer(n_pop[["Xanomeline High Dose"]]) -
              as.integer(n_ev[["Xanomeline High Dose"]]))
})

test_that("the events' filter trail survives the join", {
  ev <- data.frame(USUBJID = c("S1", "S2"), AEDECOD = c("Nausea", "Rash"))
  attr(ev, "blockr_filters") <- c(ae_flags = "TRTEMFL")
  pop <- data.frame(USUBJID = c("S1", "S2", "S3"), TRT01A = "A")
  out <- join_population(ev, pop)
  expect_equal(unname(blockr.dm::filter_trail(out)), "TRTEMFL")
})

test_that("population group pools survive the join", {
  ev <- data.frame(
    USUBJID = c("S1", "S2"),
    AEDECOD = c("Nausea", "Rash"),
    Group = c("A", "B"),
    stringsAsFactors = FALSE
  )
  pop <- data.frame(
    USUBJID = c("S1", "S2", "S3"),
    TRT = c("A", "B", "C"),
    stringsAsFactors = FALSE
  )
  pop$Group <- stamp_group(
    pop$TRT,
    "TRT",
    groups = list(
      show = c("A", "B", "C"),
      pools = list(list(name = "A+B", members = c("A", "B")))
    )
  )

  out <- join_population(ev, pop)

  expect_true(attr(out$Group, "blockr_groups", exact = TRUE)$overlap)
  expect_equal(
    group_by_args(out)$levels,
    c("A", "B", "C", "A+B")
  )
})

test_that("the population's filter trail survives the join too", {
  ev <- data.frame(USUBJID = c("S1", "S2"), AEDECOD = c("Nausea", "Rash"))
  attr(ev, "blockr_filters") <- c(global = "SEX = F", ae_flags = "TRTEMFL")
  pop <- data.frame(USUBJID = c("S1", "S2", "S3"), TRT01A = "A")
  attr(pop, "blockr_filters") <- c(global = "SEX = F", saf = "SAFFL")
  out <- join_population(ev, pop)
  expect_identical(
    as.vector(blockr.dm::filter_trail(out)),
    c("SEX = F", "TRTEMFL", "SAFFL")
  )

  # Wired the other way round, the events' filters still arrive.
  back <- join_population(pop, ev)
  expect_setequal(as.vector(blockr.dm::filter_trail(back)),
                  c("SEX = F", "TRTEMFL", "SAFFL"))

  # No trail on either side, no attribute.
  expect_null(blockr.dm::filter_trail(
    join_population(data.frame(USUBJID = "S1"), data.frame(USUBJID = "S1"))
  ))
})

test_that("the events' provenance survives the join", {
  ev <- data.frame(USUBJID = c("S1", "S2"), AEDECOD = c("Nausea", "Rash"))
  attr(ev, "blockr_provenance") <- list(dataset = "adae", note = "Cut 1")
  pop <- data.frame(USUBJID = c("S1", "S2", "S3"), TRT01A = "A")
  attr(pop, "blockr_provenance") <- list(dataset = "adsl")
  out <- join_population(ev, pop)
  expect_identical(attr(out, "blockr_provenance", exact = TRUE),
                   list(dataset = "adae", note = "Cut 1"))

  # Kept alongside a trail.
  attr(ev, "blockr_filters") <- c(ae_flags = "TRTEMFL")
  out <- join_population(ev, pop)
  expect_identical(attr(out, "blockr_provenance", exact = TRUE)$dataset, "adae")
  expect_equal(unname(blockr.dm::filter_trail(out)), "TRTEMFL")

  # Events without one take the population's.
  attr(ev, "blockr_provenance") <- NULL
  out <- join_population(ev, pop)
  expect_identical(attr(out, "blockr_provenance", exact = TRUE)$dataset, "adsl")
})

test_that("column labels survive the join", {
  ev <- data.frame(
    USUBJID = c("S1", "S1", "S2"),
    AEDECOD = c("Nausea", "Rash", "Rash"),
    stringsAsFactors = FALSE
  )
  attr(ev$AEDECOD, "label") <- "Dictionary-Derived Term"
  attr(ev$USUBJID, "label") <- "Unique Subject Identifier"
  pop <- data.frame(
    USUBJID = c("S1", "S2", "S3"),
    TRT = factor(c("A", "B", "A")),
    stringsAsFactors = FALSE
  )
  attr(pop$TRT, "label") <- "Actual Treatment"

  out <- join_population(ev, pop)
  expect_identical(attr(out$AEDECOD, "label"), "Dictionary-Derived Term")
  expect_identical(attr(out$USUBJID, "label"), "Unique Subject Identifier")
  # A column the population supplied takes the population's label, and
  # keeps its structure.
  expect_identical(attr(out$TRT, "label"), "Actual Treatment")
  expect_identical(levels(out$TRT), c("A", "B"))
})

test_that("the column kinds survive the join, in their order", {
  ev_k <- ev
  attr(ev_k, "blockr_kinds") <- c(AEDECOD = "level", AESEV = "group",
                                  USUBJID = "id")
  pop_k <- pop
  attr(pop_k, "blockr_kinds") <- c(TRT01A = "group", USUBJID = "id")
  out <- join_population(ev_k, pop_k)
  expect_equal(attr(out, "blockr_kinds"),
               c(AEDECOD = "level", AESEV = "group", USUBJID = "id",
                 TRT01A = "group"))
  # Inputs without marks give a frame without marks.
  expect_null(attr(join_population(ev, pop), "blockr_kinds"))
})

test_that("the events' own table attributes survive the join", {
  ev_m <- ev
  attr(ev_m, "app_meta") <- list(order = c("B", "A"))
  pop_m <- pop
  attr(pop_m, "pop_meta") <- "subject table"
  out <- join_population(ev_m, pop_m)
  expect_identical(attr(out, "app_meta"), list(order = c("B", "A")))
  # The population's table metadata describes the subject table: not copied.
  expect_null(attr(out, "pop_meta"))
  # Structure is the join's own, not the input's.
  expect_identical(class(out), "data.frame")
  expect_identical(attr(out, "row.names"), seq_len(nrow(out)))
})

test_that("a copied attribute does not override the join's own", {
  ev_m <- ev
  attr(ev_m, "blockr_filters") <- c(ae_flags = "TRTEMFL")
  pop_m <- pop
  attr(pop_m, "blockr_filters") <- c(saf = "SAFFL")
  out <- join_population(ev_m, pop_m)
  # Both trails, as join_trails() merges them, not just the events' one.
  expect_identical(names(attr(out, "blockr_filters")), c("ae_flags", "saf"))
})
