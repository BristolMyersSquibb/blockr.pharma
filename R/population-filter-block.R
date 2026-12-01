# Population filter block -------------------------------------------------
#
# WHY THIS EXISTS, and why it is not in blockr.dm.
#
# A clinical board is read one split at a time: every chart colours by the
# treatment arm, every summary table puts it in the columns, every model uses
# it as a factor. Which column that is has to be a single board-wide choice --
# the arm, or sex, or race -- and the exhibits have to find it under a name
# they can all bind, which is `Group`.
#
# Both halves of that are conventions of this board, not of crossfiltering, so
# neither belongs in blockr.dm: the generic block knows only that one dimension
# can be pinned and picked from a list (`featured` / `pinned`). This block adds
# the two pharma-specific parts on top -- the name people read in the dock, and
# the `Group` column the pick is copied into -- and inherits everything else.
#
# The stamp is attached through `expr_server()`, the blockr.core generic whose
# default method runs the block's own server. Wrapping the returned expression
# is all it takes, so no crossfilter code is copied or exported for it.

#' Stamp the board's group column
#'
#' Copies `col` into a column named `as` on the parent table of `data`, so that
#' every exhibit downstream can bind one name (`Group`) instead of the name of
#' whichever column the board is currently split by.
#'
#' A pool in `groups` is also written into the filter trail, keyed by `as`, as
#' "Pool1 = A + B", so every `{filters}` caption and every download made from
#' it says what the pooled column holds. See `blockr.dm::filter_trail()`.
#'
#' Only the parent table is stamped. Event tables reach the same value through
#' the join a flatten performs anyway, and stamping them too would give
#' `dm_flatten_to_tbl()` the same column twice: it renames the pair to
#' `Group.adsl` / `Group.ae` and every chart binding `Group` loses its column.
#'
#' @param data A [dm][dm::dm()] or a data frame.
#' @param col Column to copy. A column no table carries is a no-op, so a board
#'   whose study lacks it still renders.
#' @param as Name of the copy.
#' @param groups The group definition for `col`, as the population filter's
#'   `groups` state holds it: `list(show = <levels with a column of their
#'   own>, pools = list(list(name = , members = ), ...))`. `NULL` copies `col`
#'   as it is. See [stamp_group()].
#'
#' @return `data`, with the copy added.
#' @export
dm_stamp_group <- function(data, col, as = "Group", groups = NULL) {
  if (is.null(col) || !length(col) || !nzchar(col[[1L]])) {
    return(data)
  }
  col <- col[[1L]]

  if (is.data.frame(data)) {
    if (col %in% names(data)) {
      clause <- pool_clause(data[[col]], groups)
      data[[as]] <- stamp_group(data[[col]], col, groups)
      data <- mark_group_kind(data, as)
      data <- blockr.dm::add_filter_trail(data, as, clause)
    }
    return(data)
  }

  tbls <- names(dm::dm_get_tables(data))
  carriers <- tbls[vapply(tbls, function(tb) col %in% colnames(data[[tb]]),
                          logical(1))]
  if (!length(carriers)) {
    return(data)
  }

  target <- stamp_target(data, carriers)

  # do.call rather than the tidyselect / `:=` spellings: the table and the new
  # column name are values here, not literals, and passing symbols through
  # do.call keeps this readable without pulling rlang in for two operators.
  zoomed <- do.call(dm::dm_zoom_to, list(data, as.symbol(target)))
  zoomed <- do.call(
    dplyr::mutate,
    c(
      list(zoomed),
      stats::setNames(
        list(
          as.call(
            list(quote(blockr.pharma::stamp_group), as.symbol(col), col, groups)
          )
        ),
        as
      )
    )
  )
  # The pool clause goes on every table, not only the stamped one: a flatten
  # that starts at an event table carries that table's trail, and the Group
  # column reaches it through the join. See `blockr.dm::filter_trail()`.
  out <- blockr.dm::add_filter_trail(
    dm::dm_update_zoomed(zoomed), as, pool_clause(data[[target]][[col]], groups)
  )
  mark_group_kind(out, as)
}

# The table a stamp goes on: the parent first. With a star schema that is the
# subject table, which is where a stratifier lives. Falling back to the first
# candidate keeps a keyless dm working rather than silently doing nothing.
stamp_target <- function(data, candidates) {
  fks <- dm::dm_get_all_fks(data)
  if (nrow(fks) > 0) {
    counts <- table(as.character(fks$parent_table))
    parents <- names(sort(counts, decreasing = TRUE))
    hit <- intersect(parents, candidates)
    if (length(hit)) {
      return(hit[[1L]])
    }
  }
  candidates[[1L]]
}

#' Stamp an ungrouped board's group column
#'
#' What the population filter writes when its Group by select is set to
#' "(none)": the column `as`, `NA` in every row, on the parent table of `data`.
#' The exhibits keep the column they bind by name, and read a column that is
#' `NA` in every row as no split: a chart draws one panel, one colour and one
#' box, a table block does not group by it, and [group_by_args()] gives a
#' composer table one column over every subject. Leaving the column out
#' instead would not do: a table script falls back to the study arm when
#' `Group` is missing.
#'
#' @param data A [dm][dm::dm()] or a data frame.
#' @param as Name of the column.
#'
#' @return `data`, with the column added.
#' @export
dm_stamp_none <- function(data, as = "Group") {
  if (is.data.frame(data)) {
    data[[as]] <- rep(NA_character_, nrow(data))
    return(mark_group_kind(data, as))
  }
  tbls <- names(dm::dm_get_tables(data))
  if (!length(tbls)) {
    return(data)
  }
  target <- stamp_target(data, tbls)
  zoomed <- do.call(dm::dm_zoom_to, list(data, as.symbol(target)))
  zoomed <- do.call(
    dplyr::mutate,
    c(list(zoomed), stats::setNames(list(NA_character_), as))
  )
  mark_group_kind(dm::dm_update_zoomed(zoomed), as)
}

# The pools of a definition as one trail clause: one pool per line.
# A column named after what it holds (a level under its own name, an unnamed
# pool) is left out, since its header already says it. NULL when nothing is
# left, which adds nothing to the trail.
pool_clause <- function(x, groups) {
  def <- group_definition(x, groups)
  if (is.null(def)) {
    return(NULL)
  }
  members <- vapply(def$groups, paste, character(1), collapse = " + ")
  named <- names(def$groups) != members
  if (!any(named)) {
    return(NULL)
  }
  paste(names(def$groups)[named], members[named], sep = " = ", collapse = "\n")
}

# The chart's role dropdowns offer the columns a board marks as the "group"
# kind (`blockr_kinds` on each frame, see blockr.viz::mark_column_kinds()). A
# column the stamp creates is marked by nobody, so Group and Subgroup were
# missing from every Facet and Colour list. Marked here on every table that
# already carries marks: the column lives on the subject table, but a flatten
# keeps the start table's marks, and a mark naming a column a table does not
# have is ignored until a join brings it in. A frame with no marks is left
# alone, since its dropdowns offer every column and one mark would cut that
# to one.
mark_group_kind <- function(data, col) {
  mark <- function(x) {
    kinds <- attr(x, "blockr_kinds", exact = TRUE)
    if (!length(kinds) || col %in% names(kinds)) {
      return(x)
    }
    # Appended: the marks keep their order, which is the order a kind's
    # columns are offered in.
    attr(x, "blockr_kinds") <- c(kinds, stats::setNames("group", col))
    x
  }

  if (is.data.frame(data)) {
    return(mark(data))
  }

  tbls <- dm::dm_get_tables(data)
  changed <- Filter(Negate(is.null), lapply(names(tbls), function(nm) {
    marked <- mark(tbls[[nm]])
    if (identical(marked, tbls[[nm]])) NULL else stats::setNames(list(marked), nm)
  }))
  if (!length(changed)) {
    return(data)
  }
  do.call(dm::dm_mutate_tbl, c(list(data), unlist(changed, recursive = FALSE)))
}

#' Build the board's group column from a group definition
#'
#' The population filter lets a reader pool, drop, rename and reorder the
#' levels of the column the board is split by. This turns that definition into
#' the `Group` column. Every subject keeps one row whatever the definition, so
#' nothing that counts across groups (a Total column, the crossfilter) can
#' count a subject twice.
#'
#' * No definition, or one that shows every level in level order with no
#'   pools: a plain copy of `x`, as before groups existed.
#' * A partition (no level in two groups): the group name, `NA` for a level in
#'   no group.
#' * Overlapping groups (a level in two, e.g. both doses pooled and the high
#'   dose again on its own): the raw level. The groups travel as the
#'   `blockr_groups` attribute and the consumers that split by `Group` expand
#'   the rows themselves: composer tables through [group_by_args()], charts
#'   through `blockr.viz::expand_groups()`.
#'
#' @param x The column the board is split by.
#' @param col Its name, kept as the `blockr_source` attribute.
#' @param groups `list(columns = list(list(name = , members = ), ...))`, the
#'   columns in table order, an empty name meaning one level under its own
#'   name; the older `list(show = , pools = )`, read as its levels followed by
#'   its pools; or `NULL`.
#'
#' @return The group column: character, carrying `blockr_source` and, for a
#'   definition that changes anything, `blockr_groups` =
#'   `list(groups = <name -> raw members, in column order>, overlap = )`.
#' @export
stamp_group <- function(x, col, groups = NULL) {
  def <- group_definition(x, groups)
  if (is.null(def)) {
    return(stamp_source(x, col))
  }

  raw <- as.character(x)
  out <- if (def$overlap) {
    raw
  } else {
    to <- rep(names(def$groups), lengths(def$groups))
    unname(stats::setNames(to, unlist(def$groups, use.names = FALSE))[raw])
  }

  attr(out, "label") <- attr(x, "label", exact = TRUE)
  attr(out, "blockr_groups") <- def
  stamp_source(out, col)
}

# The definition resolved against the data: which groups exist, in column
# order, each with its raw members, and whether any level sits in two of them.
# NULL when it changes nothing, so an untouched board stamps exactly as before.
group_definition <- function(x, groups) {
  if (is.null(groups)) {
    return(NULL)
  }
  levels <- blockr.dm::crossfilter_level_order(x)

  cols <- lapply(group_columns(groups, levels), function(p) {
    list(name = p$name, members = intersect(p$members, levels))
  })
  cols <- Filter(function(p) length(p$members) > 0L, cols)

  singles <- !nzchar(vapply(cols, `[[`, character(1), "name"))
  if (all(singles) &&
      identical(unlist(lapply(cols, `[[`, "members")) %||% character(),
                levels)) {
    return(NULL)
  }

  # The editor refuses a typed name another column has, but a level put back
  # on its own can still meet a pool that took its name meanwhile. The board
  # splits on these names, so the later one gets a number rather than the
  # whole board failing on a name.
  names <- character()
  for (p in cols) {
    base <- if (nzchar(p$name)) p$name else paste(p$members, collapse = " + ")
    name <- base
    k <- 2L
    while (name %in% names) {
      name <- paste(base, k)
      k <- k + 1L
    }
    names <- c(names, name)
  }

  cols <- stats::setNames(lapply(cols, `[[`, "members"), names)

  list(
    groups = cols,
    overlap = anyDuplicated(unlist(cols, use.names = FALSE)) > 0L
  )
}

# A definition's columns, in table order, as list(name, members): an empty
# name is one level under its own name. The older shape is `show` (missing:
# every level) followed by `pools`, which is how it always came out.
group_columns <- function(groups, levels) {
  chr <- function(x) as.character(unlist(x, use.names = FALSE))
  name_of <- function(p) {
    n <- chr(p$name)
    if (length(n) && !is.na(n[[1L]])) n[[1L]] else ""
  }
  if (!is.null(groups$columns)) {
    return(lapply(groups$columns, function(p) {
      list(name = name_of(p), members = chr(p$members))
    }))
  }
  show <- if (is.null(groups$show)) levels else chr(groups$show)
  c(
    lapply(show, function(v) list(name = "", members = v)),
    lapply(groups$pools %||% list(), function(p) {
      list(name = name_of(p), members = chr(p$members))
    })
  )
}

#' Column arguments for a composer table split by the board's group
#'
#' What a table script passes to `composer::by()` so its columns follow the
#' groups defined in the population filter:
#' `composer::colgroup(do.call(composer::by, group_by_args(data)))`.
#'
#' * No group definition: the levels present, sorted, as the tables have
#'   always done it.
#' * A partition: the group names, in the order the reader set.
#' * Overlapping groups: the group names, and `pools` for every group that is
#'   not a raw level under its own name. composer builds each pool from the
#'   raw rows, so a subject counts once per column it belongs to.
#' * An ungrouped board (`Group` by "(none)", [dm_stamp_none()]): no group
#'   columns, only the `total` column over every subject.
#'
#' When the board also has a subgroup (a `Subgroup` column, stamped only when
#' one is picked), the result carries a nested `composer::by()` for it, as an
#' unevaluated call that `do.call()` evaluates: the table gets the subgroup's
#' columns under each group, and this package needs no composer dependency.
#' A subgroup partition gives its group names as the nested levels. Overlapping
#' subgroup pools also use their group names as levels; callers that need those
#' columns in composer tables should first materialize the subgroup rows with
#' `add_total_group_denominator(..., col = "Subgroup", total = NULL)`, because
#' composer supports `pools =` on the outermost `by()` only.
#'
#' `total` adds a column over every subject, as a pool of the raw group members.
#' That is the way to a Total column once pools can overlap: composer's own
#' `total_col` is computed over the pooled rows and counts a subject in two
#' pools twice. For the same reason no column may be called "Total": composer
#' computes a column of that name its own way, whatever it is defined as, so the
#' name is refused with an error.
#'
#' @param data A data frame carrying the group column.
#' @param col Name of the group column.
#' @param sub Name of the subgroup column, nested under `col` when `data` has
#'   it. `NULL` never nests.
#' @param total Name of a column over every subject, added last, for example
#'   `"All Patients"`. `NULL` (the default) adds none, except on an ungrouped
#'   board, which gets "All Patients" as its one column. Its pool is `NULL`
#'   (composer's "all raw levels") when there are no members to list.
#'
#' @return `list(variable = , levels = )`, plus `pools = ` for overlapping
#'   groups or a `total` column and an unnamed `composer::by()` call for the
#'   subgroup. When `col` is `NA` in every row, the ungrouped board of
#'   [dm_stamp_none()], the one column is `total`, or "All Patients" when
#'   `total` is `NULL`, over every subject.
#' @export
group_by_args <- function(data, col = "Group", sub = "Subgroup",
                          total = NULL) {
  x <- data[[col]]
  def <- attr(x, "blockr_groups", exact = TRUE)

  # An ungrouped board (dm_stamp_none()): no group columns, only the column
  # over every subject. composer refuses a table with no colgroup(), so the
  # board gets one, named `total` or "All Patients". Its pool is NULL, which
  # composer reads as every row.
  ungrouped <- is.null(def) && length(x) && all(is.na(x))
  if (ungrouped && is.null(total)) {
    total <- "All Patients"
  }

  args <- if (ungrouped) {
    list(variable = col, levels = character())
  } else if (is.null(def)) {
    x <- as.character(x)
    list(variable = col, levels = sort(unique(x[!is.na(x) & nzchar(x)])))
  } else if (!isTRUE(def$overlap)) {
    list(variable = col, levels = names(def$groups))
  } else {
    raw <- mapply(
      function(name, members) identical(members, name),
      names(def$groups), def$groups
    )
    list(variable = col, levels = names(def$groups), pools = def$groups[!raw])
  }

  if (!is.null(total)) {
    total_members <- if (!is.null(def) && isTRUE(def$overlap)) {
      unique(unlist(def$groups, use.names = FALSE))
    } else {
      args$levels
    }
    # composer reads a NULL pool as all raw levels and refuses character(0).
    if (!length(total_members)) {
      total_members <- NULL
    }
    args$levels <- c(args$levels, total)
    args$pools <- c(args$pools, stats::setNames(list(total_members), total))
  }

  sub_levels <- if (!is.null(sub) && !identical(sub, col) &&
                    sub %in% names(data)) {
    subgroup_levels(data[[sub]])
  }

  if ("Total" %in% c(args$levels, sub_levels)) {
    stop(
      "A column of this table is named \"Total\". composer computes a column ",
      "of that name as its own Total, which counts a subject in two pools ",
      "twice. Rename it, for example to \"All Patients\" (the `total` ",
      "argument, or the pool's name in the population filter).",
      call. = FALSE
    )
  }

  if (length(sub_levels)) {
    args <- c(
      args,
      list(composer_by_call(variable = sub, levels = sub_levels))
    )
  }

  args
}

composer_by_call <- function(variable, levels) {
  as.call(list(
    as.call(list(as.name("::"), as.name("composer"), as.name("by"))),
    variable = variable,
    levels = levels
  ))
}

#' Add explicit group-pool rows to a composer denominator
#'
#' `composer::by(pools = )` can create a total column from raw rows for a
#' table-level denominator, but a denominator passed directly to a block is
#' validated as-is. This helper makes synthetic group levels explicit there.
#'
#' @param denominator A data frame, typically from `composer::make_denom()`.
#' @param col Grouping column to overwrite in the duplicated rows.
#' @param total Total level name. `NULL` returns `denominator` unchanged.
#'
#' @return `denominator`, plus duplicated rows with `col` set to the synthetic
#'   group names. A pool with no members adds no rows. A factor `col` keeps its
#'   levels and gains the declared group and pool names, so a level with no
#'   rows still has a column. Every column keeps its attributes, so the
#'   result can go through a second call for another column.
#' @export
add_total_group_denominator <- function(denominator, col = "Group",
                                        total = "All Patients") {
  if (!col %in% names(denominator)) {
    return(denominator)
  }

  x <- denominator[[col]]
  x_chr <- as.character(x)
  def <- attr(x, "blockr_groups", exact = TRUE)
  pools <- list()

  if (!is.null(def) && isTRUE(def$overlap)) {
    for (nm in names(def$groups)) {
      members <- def$groups[[nm]]
      if (!identical(members, nm)) {
        pools[[nm]] <- members
      }
    }
  }

  if (!is.null(total) && length(total) && nzchar(total[[1L]])) {
    pools[[total[[1L]]]] <- if (!is.null(def) && isTRUE(def$overlap)) {
      unique(unlist(def$groups, use.names = FALSE))
    } else {
      unique(x_chr[!is.na(x_chr) & nzchar(x_chr) & x_chr != total[[1L]]])
    }
  }

  if (!length(pools)) {
    return(denominator)
  }

  attrs <- attributes(denominator)
  extra <- lapply(names(pools), function(nm) {
    rows <- denominator[x_chr %in% pools[[nm]], , drop = FALSE]
    rows[[col]] <- rep(nm, nrow(rows))
    rows
  })
  extra <- do.call(rbind, extra)

  out <- unique(rbind(denominator, extra))
  for (nm in setdiff(names(attrs), c("names", "row.names"))) {
    attr(out, nm) <- attrs[[nm]]
  }

  # A factor keeps its levels, the declared groups and the pools, so a level
  # with no rows still has a column. Its own levels are not copied back: the
  # pool rows would lose their codes.
  if (is.factor(x)) {
    lvls <- unique(c(levels(x), names(def$groups), names(pools)))
    out[[col]] <- factor(as.character(out[[col]]), levels = lvls)
  }

  # Subsetting and rbind() drop the attributes of plain columns, so every
  # column gets its own back: a second call for the subgroup needs the
  # definition on `Subgroup`, and the table needs the one on `Group`.
  for (v in names(denominator)) {
    out[[v]] <- restore_column_attrs(out[[v]], denominator[[v]])
  }
  out
}

restore_column_attrs <- function(new, old) {
  keep <- setdiff(names(attributes(old)), c("names", "dim", "dimnames"))
  if (is.factor(old) || is.factor(new)) {
    keep <- setdiff(keep, c("levels", "class"))
  }
  for (nm in keep) {
    attr(new, nm) <- attr(old, nm, exact = TRUE)
  }
  new
}

# The columns of the nested subgroup by(). A partition is already written into
# the column (stamp_group()), so its group names are the levels. Overlapping
# pools would need `pools =` on the inner by(), which composer refuses.
subgroup_levels <- function(x) {
  def <- attr(x, "blockr_groups", exact = TRUE)
  if (is.null(def)) {
    return(blockr.dm::crossfilter_level_order(x))
  }
  names(def$groups)
}

#' Mark which column a copy came from
#'
#' The `Group` column names no study variable, so anything downstream that has
#' to report or filter on the real one (a composer table's `by =`, a drill
#' claim) reads it back off this attribute. Kept as a function rather than a
#' bare `attr<-` so the stamp is one expression inside a `mutate()`.
#'
#' @param x A column.
#' @param col Name of the column it was copied from.
#'
#' @return `x`, carrying a `blockr_source` attribute.
#' @export
stamp_source <- function(x, col) {
  attr(x, "blockr_source") <- col
  x
}

#' Label subjects by SUBJID wherever they are shown
#'
#' Marks every `USUBJID` column of `data` with a `blockr_display` attribute
#' naming `SUBJID`. blockr.viz reads it: a chart with one bar or lane per
#' patient groups, sorts and drills on USUBJID and prints the SUBJID of each
#' (see `R/display-labels.R` in blockr.viz). Saved charts keep their
#' `category = "USUBJID"`; only the text changes.
#'
#' Every table is marked, not only the subject table: a flatten keeps the key
#' column of the table it starts from. A study without SUBJID is left alone,
#' and its charts print USUBJID.
#'
#' @param data A [dm][dm::dm()] or a data frame.
#'
#' @return `data`, its USUBJID columns marked.
#' @export
dm_label_subjects <- function(data) {
  mark <- function(tbl) {
    if (!"USUBJID" %in% colnames(tbl) ||
          identical(attr(tbl$USUBJID, "blockr_display", exact = TRUE),
                    "SUBJID")) {
      return(tbl)
    }
    attr(tbl$USUBJID, "blockr_display") <- "SUBJID"
    tbl
  }
  if (is.data.frame(data)) {
    return(if ("SUBJID" %in% names(data)) mark(data) else data)
  }
  tbls <- dm::dm_get_tables(data)
  has <- function(col) {
    vapply(tbls, function(tb) col %in% colnames(tb), logical(1L))
  }
  if (!any(has("SUBJID"))) {
    return(data)
  }
  changed <- Filter(Negate(is.null), lapply(names(tbls)[has("USUBJID")],
                                            function(nm) {
    marked <- mark(tbls[[nm]])
    if (identical(marked, tbls[[nm]])) NULL else stats::setNames(list(marked), nm)
  }))
  if (!length(changed)) {
    return(data)
  }
  do.call(dm::dm_mutate_tbl, c(list(data), unlist(changed, recursive = FALSE)))
}

#' Population filter block
#'
#' The crossfilter block with the two conventions a clinical board runs on: the
#' pinned card holds the study's stratifier, and whatever it holds is copied
#' into a `Group` column that every chart, table and model on the board binds
#' by name. Switching the pick in the card header re-points the whole board.
#'
#' `featured` is the vocabulary the block offers up front: the columns that
#' appear as one-click chips, and, for those on the subject table, the choices
#' in the pinned card's picker. Everything else stays reachable through the
#' gear.
#'
#' `SUBJID` is always added at the end, so every board has a chip that picks
#' single patients, by the id clinicians use. A study without `SUBJID` gets
#' no such chip: the crossfilter drops a featured column no table carries.
#'
#' # Defaults from the data
#'
#' The subject table (`adsl`, or a single data frame) can carry `featured` in
#' its `blockr_provenance` attribute, under `defaults$population_filter`. See
#' [provenance_defaults()]. It is read once, when the first data arrives, and
#' used only when the block was given no `featured` of its own. `SUBJID` is
#' added as above.
#'
#' @param featured Columns worth showing up front, e.g.
#'   `c("TRT", "SEX", "RACE", "AETOXGR")`.
#' @param pinned The column the board is split by at start, one of `featured`.
#' @param subgroup A second column the board is split by, stamped as
#'   `Subgroup` when set: tables nest it under the group, charts facet by it.
#'   `NULL` (the default) stamps nothing, and a chart faceted by `Subgroup`
#'   then draws one panel.
#' @param groups How the levels of the pinned column and the subgroup become
#'   the board's groups and subgroups, keyed by column: `list(TRT = list(show
#'   = , pools = list(list(name = , members = , custom = ))))`. Edited under
#'   `Group by` and `Subgroup by`; see [stamp_group()] for what it does to
#'   `Group` and `Subgroup`.
#' @param group_none Whether `Group by` offers "(none)". Picked, the board
#'   is ungrouped: `Group` is NA in every row ([dm_stamp_none()]), which
#'   charts read as no split and tables as the total only. Off (the default),
#'   a board with no pick carries no `Group` column, as before. Set in the
#'   gear.
#' @param ... Forwarded to [blockr.dm::new_crossfilter_block()]. Pass
#'   `stamp_as` here to write the pick to a column other than `Group`, or
#'   `stamp_as = NULL` for no stamp at all, which leaves the plain
#'   crossfilter under this block's name.
#'
#' @return A crossfilter block carrying a `population_filter_block` subclass.
#' @importFrom blockr.core expr_server
#' @export
new_population_filter_block <- function(featured = character(),
                                        pinned = NULL,
                                        groups = list(),
                                        subgroup = NULL,
                                        group_none = FALSE,
                                        ...) {
  # Serialization identity and class, both set AT CONSTRUCTION. The framework
  # injects ctor / ctor_pkg itself on a restore, and block metadata is looked
  # up from class[1] inside new_block(), so a class prepended afterwards would
  # take the crossfilter's registry entry instead of this block's. `stamp_as`
  # rides in `...` rather than as a formal: constructor formals are read back
  # out of the SERVER's environment for the initial state, and the server
  # belongs to blockr.dm, which knows nothing about stamping.
  # The patient chip, on every board. Appended rather than replacing, and
  # deduplicated, because a restored board passes its saved `featured` back
  # in, chip included.
  featured <- unique(c(as.character(unlist(featured)), "SUBJID"))
  args <- list(...)
  if (!"ctor" %in% names(args)) {
    args$ctor <- "new_population_filter_block"
    args$ctor_pkg <- utils::packageName()
  }
  if (!"class" %in% names(args)) {
    args$class <- c("population_filter_block", "crossfilter_block")
  }
  # The header counts patients, not rows across the tables: the subject table
  # is ADSL, one row a patient. A clinical word, so it is set here and not in
  # blockr.dm's generic block.
  if (!"subject_unit" %in% names(args)) {
    args$subject_unit <- "patients"
  }
  if (!"stamp_as" %in% names(args)) {
    args$stamp_as <- "Group"
  } else if (is.null(args$stamp_as)) {
    # An attribute set to NULL is an attribute removed, which reads back as
    # "not supplied" and would stamp anyway. Empty string carries the refusal.
    args$stamp_as <- ""
  }

  do.call(
    blockr.dm::new_crossfilter_block,
    c(
      list(featured = featured, pinned = pinned, groups = groups,
           subgroup = subgroup, group_none = group_none),
      args
    )
  )
}

#' @method expr_server population_filter_block
#' @export
expr_server.population_filter_block <- function(x, data, ...) {
  out <- NextMethod()
  stamp_as <- attr(x, "stamp_as") %||% "Group"

  featured_from_provenance(out[["state"]][["featured"]], data[["data"]])

  # Hold the inherited reactives in their own names: reading them back out of
  # `out` inside the wrapper would make the wrapper call itself.
  filtered <- out[["expr"]]
  # Charts downstream print SUBJID for USUBJID (dm_label_subjects()). A
  # reactive of its own, so an unchanged filter keeps handing back the same
  # expression object.
  inner_expr <- shiny::reactive(
    bquote(blockr.pharma::dm_label_subjects(.(filtered())))
  )

  if (is.null(stamp_as) || !nzchar(stamp_as)) {
    out[["expr"]] <- inner_expr
    return(out)
  }

  pinned <- out[["state"]][["pinned"]]
  groups <- out[["state"]][["groups"]]
  subgroup <- out[["state"]][["subgroup"]]
  group_none <- out[["state"]][["group_none"]]

  out[["expr"]] <- shiny::reactive({
    inner <- inner_expr()
    pin <- pinned()
    # No group. With "(none)" offered (the gear's switch), the column is
    # still there, NA in every row; see dm_stamp_none() for why it is not
    # left out. Without it, a board that pins nothing carries no column.
    if (is.null(pin) || !length(pin) || is.na(pin[[1L]]) || !nzchar(pin[[1L]])) {
      if (is.function(group_none) && isTRUE(group_none())) {
        return(bquote(blockr.pharma::dm_stamp_none(.(inner), .(stamp_as))))
      }
      return(inner)
    }
    def <- stamp_groups_arg(pinned_group_entry(groups(), pin[[1L]]))
    # Self-qualified: the expression is also what a report or an export shows,
    # and it has to run outside this package's namespace.
    stamped <- if (is.null(def)) {
      bquote(
        blockr.pharma::dm_stamp_group(.(inner), .(pin[[1L]]), .(stamp_as))
      )
    } else {
      bquote(
        blockr.pharma::dm_stamp_group(
          .(inner), .(pin[[1L]]), .(stamp_as), groups = .(def)
        )
      )
    }

    # The subgroup is stamped only when one is picked. No column is the "no
    # subgroup" state every consumer already reads: a chart faceted by a
    # column the data lacks draws one panel, and group_by_args() nests nothing.
    sub <- as.character(unlist(subgroup()))
    if (!length(sub) || is.na(sub[[1L]]) || !nzchar(sub[[1L]]) ||
        identical(sub[[1L]], pin[[1L]])) {
      return(stamped)
    }
    # Pooled exactly like the group, from the subgroup column's own entry.
    sub_def <- stamp_groups_arg(pinned_group_entry(groups(), sub[[1L]]))
    if (is.null(sub_def)) {
      bquote(
        blockr.pharma::dm_stamp_group(.(stamped), .(sub[[1L]]), "Subgroup")
      )
    } else {
      bquote(
        blockr.pharma::dm_stamp_group(
          .(stamped), .(sub[[1L]]), "Subgroup", groups = .(sub_def)
        )
      )
    }
  })

  out
}

# Fill `featured` from the subject table's provenance defaults, once, when the
# first data arrives. A block that holds only the automatic SUBJID chip was
# given nothing, so the defaults go in front of it; anything else, from the
# constructor or a restored board, is left alone. The crossfilter redraws its
# chips when `featured` changes.
featured_from_provenance <- function(featured, data) {
  if (!is.function(featured) || !is.function(data)) {
    return(invisible(NULL))
  }
  done <- new.env(parent = emptyenv())
  done$value <- FALSE
  shiny::observe({
    if (done$value) return()
    tbl <- population_subject_table(tryCatch(data(), error = function(e) NULL))
    if (!is.data.frame(tbl)) return()
    done$value <- TRUE
    shiny::isolate(featured(fill_featured(featured(), tbl)))
  })
  invisible(NULL)
}

# The featured vocabulary after the defaults are applied.
fill_featured <- function(featured, tbl) {
  featured <- as.character(unlist(featured))
  def <- provenance_defaults(tbl, "population_filter")$featured
  def <- as.character(unlist(def))
  if (!length(def) || length(setdiff(featured, "SUBJID"))) {
    return(featured)
  }
  unique(c(def, "SUBJID"))
}

# The table the population defaults are read from: a data frame itself, or
# the subject table of a dm.
population_subject_table <- function(data) {
  if (is.data.frame(data)) return(data)
  if (!inherits(data, "dm")) return(NULL)
  tbl <- dm_population_table(data)
  if (is.null(tbl)) return(NULL)
  dm::dm_get_tables(data)[[tbl]]
}

# The state entry as the expression carries it: what the stamp needs and
# nothing of the editor's (`custom` only says whether a pool name follows its
# members). Plain vectors, so the expression deparses into readable code.
stamp_groups_arg <- function(entry) {
  if (is.null(entry)) {
    return(NULL)
  }
  # A level on its own is just its name in the code; a pool names itself.
  if (!is.null(entry$columns)) {
    return(list(columns = lapply(entry$columns, function(p) {
      name <- as.character(p$name)[1L]
      members <- as.character(unlist(p$members))
      if (is.na(name) || !nzchar(name)) list(members = members)
      else list(name = name, members = members)
    })))
  }
  list(
    show = as.character(unlist(entry$show)),
    pools = lapply(entry$pools %||% list(), function(p) {
      list(name = as.character(p$name)[1L],
           members = as.character(unlist(p$members)))
    })
  )
}

# The group entry for a pinned column, or NULL when the pin cannot be resolved:
# `NA`, or a column name the current group definition no longer carries (e.g. a
# saved board pinned a column that a later group-structure change dropped or
# renamed). `groups` is keyed by column name; indexing it with `[[` on an NA or
# absent key errors ("subscript out of bounds"), so guard the lookup and let the
# caller fall through to stamping the group name without a pooled definition.
pinned_group_entry <- function(groups, key) {
  if (is.null(key) || length(key) != 1L || is.na(key) ||
      !is.list(groups) || !(key %in% names(groups))) {
    return(NULL)
  }
  groups[[key]]
}

#' @noRd
population_filter_arguments <- function() {
  new_arg_specs(
    featured = new_arg_spec(
      paste0(
        "Columns worth a one-click chip above the filter cards, and, for the ",
        "categorical ones on the subject table, the choices in the pinned ",
        "card's picker."
      ),
      example = list("TRT", "SEX", "RACE", "AETOXGR"),
      type = arg_array(arg_string())
    ),
    pinned = new_arg_spec(
      paste0(
        "Column the board is split by: held in an always-open card at the ",
        "top and copied into `Group`. One of `featured`, on the subject ",
        "table."
      ),
      example = "TRT",
      type = arg_string()
    ),
    subgroup = new_arg_spec(
      paste0(
        "A second column the board is split by, under `pinned`: copied into ",
        "`Subgroup`, which tables nest under the group and charts facet by. ",
        "A categorical column of the subject table, not the pinned one. Null ",
        "for none."
      ),
      example = "SEX",
      type = arg_string()
    ),
    # arbitrary-key map (column -> definition); type omitted.
    groups = new_arg_spec(
      paste0(
        "How the levels of the pinned column and the subgroup become the ",
        "board's groups and subgroups. Object: ",
        "column name -> {columns: array of {name, members, custom}, in the ",
        "order the table shows them}. An empty name is one level on its own; ",
        "a named column pools its members (custom: true once the name was ",
        "typed). A level may be in two columns (both doses pooled, and the ",
        "high dose again on its own). A level in no column is not shown. A ",
        "column with no entry shows every level on its own."
      ),
      example = list(TRT = list(columns = list(
        list(name = "", members = list("Placebo"), custom = FALSE),
        list(
          name = "All Xanomeline",
          members = list("Xanomeline Low Dose", "Xanomeline High Dose"),
          custom = FALSE
        ),
        list(name = "", members = list("Xanomeline High Dose"),
             custom = FALSE)
      )))
    )
  )
}
