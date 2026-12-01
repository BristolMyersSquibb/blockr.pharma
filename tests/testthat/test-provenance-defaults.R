with_defaults <- function(data, block, value) {
  prov <- attr(data, "blockr_provenance", exact = TRUE) %||% list()
  prov$defaults[[block]] <- value
  attr(data, "blockr_provenance") <- prov
  data
}

prov_adae <- function() {
  adae <- data.frame(
    USUBJID = c("a", "b", "c"),
    PREFL = c("Y", "N", "N"),
    TRTEMFL = c("N", "Y", "Y"),
    stringsAsFactors = FALSE
  )
  attr(adae, "blockr_provenance") <- list(dataset = "adae", note = "test")
  with_defaults(adae, "flag_filter", list(
    selected = "TRTEMFL",
    footnotes = c(TRTEMFL = "Treatment-emergent")
  ))
}

test_that("provenance_defaults reads one block's entry", {
  adae <- prov_adae()
  expect_equal(provenance_defaults(adae, "flag_filter")$selected, "TRTEMFL")
  expect_null(provenance_defaults(adae, "population_filter"))
  expect_null(provenance_defaults(data.frame(x = 1), "flag_filter"))
  bad <- data.frame(x = 1)
  attr(bad, "blockr_provenance") <- list(defaults = "nope")
  expect_null(provenance_defaults(bad, "flag_filter"))
})

test_that("flag defaults fill only what the block was not given", {
  defs <- list(columns = c("PREFL", "TRTEMFL"), selected = "TRTEMFL",
               footnotes = list(TRTEMFL = "Treatment-emergent"))
  avail <- c("PREFL", "TRTEMFL")
  empty <- list(columns = character(), selected = character(),
                footnotes = list())

  out <- flag_fill_defaults(empty, defs, avail)
  expect_equal(out$columns, c("PREFL", "TRTEMFL"))
  expect_equal(out$selected, "TRTEMFL")
  expect_equal(out$footnotes, list(TRTEMFL = "Treatment-emergent"))

  given <- list(columns = "PREFL", selected = "PREFL",
                footnotes = list(TRTEMFL = "Own text"))
  out <- flag_fill_defaults(given, defs, avail)
  expect_equal(out, given)

  # Columns given and nothing ticked is a choice, and stays.
  out <- flag_fill_defaults(
    list(columns = "PREFL", selected = character(), footnotes = list()),
    defs, avail
  )
  expect_equal(out$selected, character())
  expect_equal(out$footnotes, list(TRTEMFL = "Treatment-emergent"))

  # A tick is always shown, and a column the table lacks is never ticked.
  out <- flag_fill_defaults(
    list(columns = character(), selected = character(), footnotes = list()),
    list(selected = c("TRTEMFL", "NOSUCH")), avail
  )
  expect_equal(out$columns, "TRTEMFL")
  expect_equal(out$selected, "TRTEMFL")
})

test_that("a restored board with nothing ticked stays unticked", {
  d <- data.frame(PREFL = c("Y", ""), TRTEMFL = c("", "Y"))
  attr(d, "blockr_provenance") <- list(
    dataset = "ae",
    defaults = list(flag_filter = list(columns = c("PREFL", "TRTEMFL"),
                                       selected = "TRTEMFL"))
  )
  blk <- new_flag_filter_block(columns = c("PREFL", "TRTEMFL"),
                               selected = character())
  shiny::testServer(blk$expr_server, args = list(data = shiny::reactive(d)), {
    session$flushReact()
    expect_equal(session$returned$state$selected(), character(0))
  })
})

test_that("the flag filter starts on the table's defaults", {
  blk <- new_flag_filter_block()
  shiny::testServer(
    blockr.core:::get_s3_method("block_server", blk),
    args = list(x = blk, data = list(data = function() prov_adae())),
    {
      session$flushReact()
      st <- session$returned$state
      expect_equal(st$selected(), "TRTEMFL")
      expect_true("TRTEMFL" %in% st$columns())
      expect_equal(st$footnotes(), list(TRTEMFL = "Treatment-emergent"))
      result <- eval(session$returned$expr(),
                     list(data = prov_adae(), `.` = identity))
      expect_equal(result$USUBJID, c("b", "c"))
    }
  )
})

test_that("constructor values win over the table's defaults", {
  blk <- new_flag_filter_block(columns = c("PREFL", "TRTEMFL"),
                               selected = "PREFL")
  shiny::testServer(
    blockr.core:::get_s3_method("block_server", blk),
    args = list(x = blk, data = list(data = function() prov_adae())),
    {
      session$flushReact()
      expect_equal(session$returned$state$selected(), "PREFL")
    }
  )
})

test_that("an unticked box stays unticked when the data refreshes", {
  blk <- new_flag_filter_block()
  rv <- shiny::reactiveVal(prov_adae())
  shiny::testServer(
    blockr.core:::get_s3_method("block_server", blk),
    args = list(x = blk, data = list(data = rv)),
    {
      session$flushReact()
      expect_equal(session$returned$state$selected(), "TRTEMFL")
      session$returned$state$selected(character())
      d <- prov_adae()
      d <- d[1:2, ]
      rv(d)
      session$flushReact()
      expect_equal(session$returned$state$selected(), character())
    }
  )
})

prov_study_dm <- function(featured) {
  adsl <- data.frame(
    USUBJID = c("a", "b", "c"),
    TRT = c("Placebo", "Active", "Active"),
    SEX = c("F", "M", "F"),
    stringsAsFactors = FALSE
  )
  adsl <- with_defaults(adsl, "population_filter", list(featured = featured))
  ae <- data.frame(USUBJID = c("a", "b"), AEDECOD = c("x", "y"))
  dm::dm_add_fk(
    dm::dm_add_pk(dm::dm(adsl = adsl, ae = ae), adsl, USUBJID),
    ae, USUBJID, adsl
  )
}

test_that("fill_featured uses the defaults only when nothing was given", {
  adsl <- with_defaults(data.frame(x = 1), "population_filter",
                        list(featured = c("TRT", "SEX")))
  expect_equal(fill_featured("SUBJID", adsl), c("TRT", "SEX", "SUBJID"))
  expect_equal(fill_featured(c("AGE", "SUBJID"), adsl), c("AGE", "SUBJID"))
  expect_equal(fill_featured("SUBJID", data.frame(x = 1)), "SUBJID")
})

test_that("the population filter reads featured from the subject table", {
  blk <- new_population_filter_block()
  shiny::testServer(
    blockr.core:::get_s3_method("block_server", blk),
    args = list(x = blk, data = list(
      data = function() prov_study_dm(c("TRT", "SEX"))
    )),
    {
      session$flushReact()
      expect_equal(session$returned$state$featured(),
                   c("TRT", "SEX", "SUBJID"))
    }
  )

  blk <- new_population_filter_block(featured = "SEX")
  shiny::testServer(
    blockr.core:::get_s3_method("block_server", blk),
    args = list(x = blk, data = list(
      data = function() prov_study_dm(c("TRT", "SEX"))
    )),
    {
      session$flushReact()
      expect_equal(session$returned$state$featured(), c("SEX", "SUBJID"))
    }
  )
})

test_that("a block added on a dm gets the table's default ticks", {
  adsl <- data.frame(USUBJID = c("a", "b", "c"))
  dm_in <- dm::dm(adsl = adsl, adae = prov_adae())
  blk <- new_flag_filter_block()
  shiny::testServer(
    blockr.core:::get_s3_method("block_server", blk),
    args = list(x = blk, data = list(data = function() dm_in)),
    {
      session$flushReact()
      st <- session$returned$state
      expect_equal(st$table(), "adae")
      expect_equal(st$selected(), "TRTEMFL")
      expect_true(all(c("PREFL", "TRTEMFL") %in% st$columns()))
    }
  )
})
