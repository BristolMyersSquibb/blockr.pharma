# The timeline takes level colours from the source tables' provenance
# (blockr_provenance$colors): the map's fixed colours first, then the data's,
# then the timeline's own.

with_colors <- function(d, table, colors) {
  attr(d[[table]], "blockr_provenance") <- list(colors = colors)
  d
}

resolve <- function(f, map = NULL) {
  viz <- asNamespace("blockr.viz")
  viz$groups_theme_keyed(attr(f$Colour, "blockr_colors"), map, f$Colour)
}

test_that("the response lane takes the data's colours", {
  d <- with_colors(pt_toy(), "adrs",
                   list(AVALC = c(PR = "#111111", CR = "#222222")))
  f <- patient_timeline_frame(d, layers = "Response")
  own <- attr(f$Colour, "blockr_colors")
  expect_identical(own[["PR"]], "#111111")
  expect_identical(own[["CR"]], "#222222")
  # A level the data does not colour keeps the default.
  expect_identical(own[["PD"]], SWIMMER_RESPONSE[["PD"]])
  skip_if_not_installed("blockr.viz")
  expect_identical(resolve(f)[["PR"]], "#111111")
})

test_that("a pin in the map beats the data's colour", {
  d <- with_colors(pt_toy(), "adrs",
                   list(AVALC = c(PR = "#111111", CR = "#222222")))
  map <- blockr.theme::new_scale_map(
    blockr.theme::scale_binding("response", color = c(PR = "#FFD700"))
  )
  f <- patient_timeline_frame(d, layers = "Response", scale_map = map)
  skip_if_not_installed("blockr.viz")
  got <- resolve(f, map)
  expect_identical(got[["PR"]], "#FFD700")
  expect_identical(got[["CR"]], "#222222")
})

test_that("a pool in the map does not repaint the data's colour", {
  d <- with_colors(pt_toy(), "adrs", list(AVALC = c(CR = "#222222")))
  map <- blockr.theme::new_scale_map(
    blockr.theme::scale_binding("AVALC", color = c("#aa0000", "#00aa00"))
  )
  f <- patient_timeline_frame(d, layers = "Response", scale_map = map)
  skip_if_not_installed("blockr.viz")
  expect_identical(resolve(f, map)[["CR"]], "#222222")
})

test_that("AE grades take the data's colours, a map pin still wins", {
  d <- with_colors(pt_toy(), "adae",
                   list(ATOXGR = c(`1` = "#0000aa", `3` = "#aa0000")))
  roles <- list(severity = "ATOXGR")
  f <- patient_timeline_frame(d, layers = "Adverse events", roles = roles)
  own <- attr(f$Colour, "blockr_colors")
  expect_identical(own[["Grade 1"]], "#0000aa")
  expect_identical(own[["Grade 3"]], "#aa0000")
  expect_identical(own[["Grade 2"]], unname(pp_sev_colors[["2"]]))

  map <- blockr.theme::new_scale_map(
    blockr.theme::scale_binding("AETOXGR", color = c(`3` = "#FBE38A"))
  )
  f <- patient_timeline_frame(d, layers = "Adverse events", roles = roles,
                              scale_map = map)
  skip_if_not_installed("blockr.viz")
  got <- resolve(f, map)
  expect_identical(got[["Grade 3"]], "#FBE38A")
  expect_identical(got[["Grade 1"]], "#0000aa")
})

test_that("without data colours the colours and keys are unchanged", {
  keys <- data.frame(level = "PR", var = "AVALC", key = "PR")
  own <- c(PR = "#74bf95")
  plain <- list(data.frame(AVALC = "PR"))
  expect_identical(tl_apply_data_colors(own, keys, plain),
                   list(colors = own, keys = keys))
  expect_identical(tl_apply_data_colors(own, keys, list()),
                   list(colors = own, keys = keys))
})
