# Level colors the data carries in blockr_provenance: map first, then data,
# then the clinical defaults.

skip_without_data_colors <- function() {
  skip_if_not(pp_theme_supports_data_colors(),
              "installed blockr.theme lacks data_colors")
}

with_colors <- function(tbl, colors) {
  attr(tbl, "blockr_provenance") <- list(colors = colors)
  tbl
}

adrs_tbl <- function() {
  with_colors(
    data.frame(
      USUBJID = "S1",
      PARAMCD = "OVR",
      AVALC = c("CR", "PD", "SD"),
      ADT = as.Date(c("2024-02-01", "2024-04-01", "2024-06-01")),
      stringsAsFactors = FALSE
    ),
    list(AVALC = c(CR = "#111111", PD = "#222222"))
  )
}

adrs_dm <- function(adrs) {
  adsl <- data.frame(USUBJID = "S1", TRTSDT = as.Date("2024-01-01"))
  dm::dm(adsl = adsl, adrs = adrs)
}

test_that("pp_data_colors reads the column, then its source, else NULL", {
  tbl <- data.frame(A = c("x", "y"), B = c("x", "y"))
  tbl <- with_colors(tbl, list(A = c(x = "#aaaaaa")))
  expect_identical(pp_data_colors(tbl, "A"), c(x = "#aaaaaa"))
  expect_null(pp_data_colors(tbl, "B"))

  attr(tbl$B, "blockr_source") <- "A"
  expect_identical(pp_data_colors(tbl, "B"), c(x = "#aaaaaa"))

  expect_null(pp_data_colors(data.frame(A = 1), "A"))
  expect_null(pp_data_colors(with_colors(tbl, list(A = list(1))), "A"))
})

test_that("response colors: data colors apply without a map", {
  skip_without_data_colors()
  cols <- pp_resp_scale_colors(NULL, adrs_dm(adrs_tbl()))
  expect_equal(cols[["CR"]], "#111111")
  expect_equal(cols[["PD"]], "#222222")
  # Not in the data's colors: clinical default.
  expect_equal(cols[["SD"]], pp_resp_fallback_color("SD"))
})

test_that("response colors: data beats the clinical defaults, map beats data", {
  skip_without_data_colors()
  map <- blockr.theme::new_scale_map(
    blockr.theme::scale_binding("AVALC", color = c(CR = "#abcdef"))
  )
  cols <- pp_resp_scale_colors(map, adrs_dm(adrs_tbl()))
  expect_equal(cols[["CR"]], "#abcdef")
  expect_equal(cols[["PD"]], "#222222")
  expect_equal(cols[["SD"]], pp_resp_fallback_color("SD"))
})

test_that("response colors survive the PARAMCD subset", {
  skip_without_data_colors()
  cols <- pp_resp_scale_colors(NULL, adrs_dm(adrs_tbl()), paramcds = "OVR")
  expect_equal(cols[["CR"]], "#111111")
})

test_that("response colors without data colors or map are the defaults", {
  tbl <- adrs_tbl()
  attr(tbl, "blockr_provenance") <- NULL
  cols <- pp_resp_scale_colors(NULL, adrs_dm(tbl))
  expect_equal(cols[["CR"]], pp_resp_fallback_color("CR"))
})

test_that("severity colors come from the data when the board has no map", {
  skip_without_data_colors()
  adae <- with_colors(
    data.frame(USUBJID = "S1", AESEV = c("MILD", "SEVERE")),
    list(AESEV = c(MILD = "#010101", SEVERE = "#020202"))
  )
  cols <- pp_sev_scale_colors(NULL, dm::dm(adae = adae), "AESEV")
  expect_equal(cols[["MILD"]], "#010101")
  expect_equal(cols[["SEVERE"]], "#020202")
})

test_that("indication colors come from the data, palette fills the rest", {
  skip_without_data_colors()
  adcm <- with_colors(
    data.frame(USUBJID = "S1", CMINDC = c("PAIN", "NAUSEA", "FEVER")),
    list(CMINDC = c(PAIN = "#030303"))
  )
  cols <- pp_indc_scale_colors(NULL, dm::dm(adcm = adcm), "CMINDC")
  expect_equal(cols[["PAIN"]], "#030303")
  expect_setequal(names(cols), c("PAIN", "NAUSEA", "FEVER"))
  expect_false(anyNA(cols))
})

test_that("arm colors come from the data on a board with no map", {
  skip_without_data_colors()
  adsl <- with_colors(
    data.frame(USUBJID = c("S1", "S2"), ARM = c("A", "B")),
    list(ARM = c(A = "#040404", B = "#050505"))
  )
  frame <- data.frame(USUBJID = c("S1", "S2"), ARM = c("A", "B"))
  cols <- pp_cohort_arm_colors(frame, map = NULL, dm_obj = dm::dm(adsl = adsl),
                               arm_col = "ARM")
  expect_equal(cols[["A"]], "#040404")
  expect_equal(cols[["B"]], "#050505")
})
