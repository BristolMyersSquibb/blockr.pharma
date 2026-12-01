#' Block defaults a table carries in its provenance
#'
#' `blockr_provenance` is the named list a reader puts on each table (today
#' `dataset` and `note`). It survives filters, dplyr verbs and the population
#' join, so it is where the data source tells the blocks downstream what it
#' knows about the data. Its `defaults` entry holds start values for blocks,
#' keyed by block, so the fields of two blocks cannot collide:
#'
#' ```r
#' attr(adae, "blockr_provenance")$defaults <- list(
#'   flag_filter = list(
#'     selected  = "TRTEMFL",
#'     footnotes = c(TRTEMFL = "Treatment-emergent")
#'   )
#' )
#' attr(adsl, "blockr_provenance")$defaults <- list(
#'   population_filter = list(featured = c("TRT01A", "SEX", "AGEGR1"))
#' )
#' ```
#'
#' A block reads them once, when its first data arrives, and only fills in
#' what it was not given: constructor values and a restored board's state
#' win.
#'
#' @param data A data frame.
#' @param block The block's key, e.g. `"flag_filter"`.
#' @return The block's entry, a list, or `NULL` when the table carries none.
#' @examples
#' adae <- data.frame(TRTEMFL = c("Y", "N"))
#' attr(adae, "blockr_provenance") <- list(
#'   dataset = "adae",
#'   defaults = list(flag_filter = list(selected = "TRTEMFL"))
#' )
#' provenance_defaults(adae, "flag_filter")
#' @export
provenance_defaults <- function(data, block) {
  prov <- attr(data, "blockr_provenance", exact = TRUE)
  if (!is.list(prov) || !is.list(prov$defaults)) {
    return(NULL)
  }
  out <- prov$defaults[[block]]
  if (is.list(out) && length(out)) out else NULL
}
