#' Level colors a table carries in its provenance
#'
#' Upstream blocks stamp `attr(tbl, "blockr_provenance")$colors`, a named
#' list keyed by column name, each entry a named character vector
#' (level -> color). A copied column (a renamed arm, say) has no entry of its
#' own and points at its origin through its `blockr_source` attribute, so
#' that key is tried second.
#'
#' Read this from the table as it arrives. `as.data.frame()` and row
#' subsets can drop the attribute.
#'
#' @param tbl A table, usually one table of the board's dm.
#' @param col Column name.
#' @return A named character vector (level -> color), or `NULL`.
#' @noRd
pp_data_colors <- function(tbl, col) {
  if (is.null(tbl) || is.null(col) || length(col) != 1L || is.na(col)) {
    return(NULL)
  }
  colors <- attr(tbl, "blockr_provenance", exact = TRUE)$colors
  if (!is.list(colors)) return(NULL)

  valid <- function(x) {
    if (is.character(x) && length(x) && !is.null(names(x))) x else NULL
  }
  hit <- valid(colors[[col]])
  if (!is.null(hit)) return(hit)

  if (col %in% colnames(tbl)) {
    src <- attr(tbl[[col]], "blockr_source", exact = TRUE)
    if (is.character(src) && length(src) == 1L && nzchar(src)) {
      return(valid(colors[[src]]))
    }
  }
  NULL
}

#' blockr.theme resolvers that take data colors when the theme supports it
#'
#' `data_colors` is passed only when the installed blockr.theme has the
#' argument, so an older theme keeps working (it simply ignores the data's
#' colors).
#' @noRd
pp_theme_supports_data_colors <- function() {
  all(c(
    "data_colors" %in% names(formals(blockr.theme::resolve_scales)),
    "data_colors" %in% names(formals(blockr.theme::resolve_scales_col))
  ))
}

#' @noRd
pp_resolve_scales_col <- function(map, var, column, palette = NULL,
                                  data_colors = NULL) {
  args <- list(map, var, column, palette = palette)
  if (pp_theme_supports_data_colors()) {
    args$data_colors <- data_colors
  }
  do.call(blockr.theme::resolve_scales_col, args)
}
