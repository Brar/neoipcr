# Disclosure control of the SSI rate per 100 procedures: the minimum cell,
# the pooling of the groups below it, and the withholding cascade over the
# table. Pure functions over counts: they take the per-department surgical
# procedures of each table cell, both before and after the exclusions of the
# rate definition, and decide which cells the reference may print. A cell's
# SSIs are never an input: the rule protects the SSIs by testing the procedures.

ssi_min_procedures <- 16L

#' Whether x is a vector of counts: numeric (not logical), free of NA, finite,
#' non-negative, and whole within the integer range. Refused rather than coerced
#' so a summing join upstream is named, not silently absorbed or turned into a
#' bare NA where a condition was expected.
#' @noRd
.ssi_is_count <- function(x) {
  is.numeric(x) && !is.logical(x) && !anyNA(x) && all(is.finite(x)) &&
    all(x >= 0) && !anyNA(as.integer(x)) && all(x == as.integer(x))
}

#' The department test of the minimum-cell rule (the §13.10.4 conditions that do
#' not concern the cell's own size): TRUE when at least 3 departments contribute,
#' none holds more than half the procedures, and the departments beyond the two
#' largest together reach at least 10% of the largest one's count — the p% rule at
#' p = 10 — and FALSE otherwise. `department_counts` is the positive counts, the
#' zero departments already left out. It runs in double: doubling the largest and
#' scaling the rest beyond the two largest by ten can pass the integer maximum,
#' where integer overflow yields NA where a logical is needed; double holds every
#' such product exactly, so the comparison is exact. The caller's minimum on the
#' total is its own concern, not part of this test.
#' @noRd
.passes_department_test <- function(department_counts) {
  if (length(department_counts) < 3L) {
    return(FALSE)
  }
  total <- sum(as.numeric(department_counts))
  largest <- as.numeric(sort(department_counts, decreasing = TRUE))
  # The largest department may hold exactly half.
  if (2 * largest[1] > total) {
    return(FALSE)
  }
  # The departments beyond the two largest together reach at least 10% of the
  # largest: their sum times 10 reaches the largest department's count.
  rest_beyond_two <- max(total - largest[1] - largest[2], 0)
  rest_beyond_two * 10 >= largest[1]
}

#' The four conditions of the minimum cell as one test over a cell's procedures
#' per contributing department: at least 16 of them, from at least 3 departments,
#' none contributing more than half, and the departments beyond the two largest
#' together at least 10% of the largest one's — the p% rule of statistical
#' disclosure control at p = 10. `procedures` is the per-department counts after
#' the exclusions have left; `before` is the cell's procedures before them, and a
#' cell whose procedures all left counts below the minimum, not empty. When
#' `before` is omitted it is taken as the procedures that remain, which makes a
#' cell empty exactly where it has none.
#' @noRd
ssi_cell_class <- function(procedures, before = NULL) {
  if (!.ssi_is_count(procedures)) {
    rlang::abort(
      "The minimum cell needs a count of procedures per department.",
      class = "neoipcr_ssi_min_cell_count",
      .internal = TRUE)
  }
  if (is.null(before)) {
    before <- sum(as.integer(procedures[procedures > 0L]))
  } else if (!.ssi_is_count(before) || length(before) != 1L) {
    rlang::abort(
      "The procedures before the exclusions must be a single count of procedures.",
      class = "neoipcr_ssi_min_cell_count",
      .internal = TRUE)
  }
  procedures <- as.integer(procedures[procedures > 0L])
  if (before <= 0L) {
    # An empty cell has no surgical procedure before the exclusions. It needs
    # no protection, counts as no suppressed cell, makes no other cell
    # suppressed, and joins no pool.
    return("empty")
  }
  if (length(procedures) == 0L) {
    # Procedures before the exclusions and none left: a cell below the minimum,
    # whose SSIs present at surgery are withheld with it.
    return("below")
  }
  # The cell's own minimum on its total, beside the department test it shares with
  # every other rate table; the department test itself lives in
  # .passes_department_test(), which reads the positive counts below.
  total <- sum(as.numeric(procedures))
  if (total < ssi_min_procedures) {
    return("below")
  }
  if (.passes_department_test(procedures)) {
    "open"
  } else {
    "below"
  }
}

#' The union of several cells as one cell — "meet the minimum together," and a
#' pool's cell: a department's procedures across the cells are the sum (the cells
#' partition the procedures, a procedure belongs to exactly one cell and one
#' department). Takes the cells as per-department count vectors.
#' @noRd
ssi_union_of_counts <- function(counts) {
  if (length(counts) == 0L) {
    return(integer(0))
  }
  departments <- unlist(lapply(counts, names), use.names = FALSE)
  values <- unlist(counts, use.names = FALSE)
  by_department <- split(as.integer(values), departments)
  out <- vapply(by_department, sum, integer(1L), USE.NAMES = FALSE)
  stats::setNames(as.integer(out), names(by_department))
}

#' Whether two per-department count vectors agree over the union of their
#' departments, the entries one side omits read as zero: a department one cell
#' lists at zero and the other omits describes the same procedures, so a name-set
#' equality would call unlike what is the same. Returns NULL when they agree, else
#' the first department that differs with each side's value, as `left` and `right`.
#' @noRd
.ssi_counts_union_mismatch <- function(left, right) {
  departments <- union(names(left), names(right))
  left_aligned <- as.numeric(left[departments])
  right_aligned <- as.numeric(right[departments])
  left_aligned[is.na(left_aligned)] <- 0
  right_aligned[is.na(right_aligned)] <- 0
  bad <- which(left_aligned != right_aligned)
  if (length(bad) == 0L) {
    return(NULL)
  }
  list(department = departments[[bad[[1L]]]],
       left = left_aligned[[bad[[1L]]]],
       right = right_aligned[[bad[[1L]]]])
}

#' Whether a parent cell's per-department counts equal the sum of its partition
#' children's in one column. Returns NULL when they agree, else the first
#' department that differs with the parent's count and the children's sum.
#' `counts_map` gives each cell's counts for the column, named by cell id.
#' @noRd
.ssi_partition_mismatch <- function(parent_counts, children, counts_map) {
  children_sum <- ssi_union_of_counts(lapply(children, function(c) counts_map[[c]]))
  mismatch <- .ssi_counts_union_mismatch(parent_counts, children_sum)
  if (is.null(mismatch)) {
    return(NULL)
  }
  list(department = mismatch$department,
       parent = mismatch$left,
       children = mismatch$right)
}

#' The cells of a withheld set whose procedures are summed once for "meet the
#' minimum together": those with no withheld cell above them. A cell and its own
#' withheld children would otherwise count the shared procedures twice, and a
#' doubled sum can declare the set open when its procedures are really below.
#' `parent` is the cell's parent id, named by cell id, `NA_character_` for the
#' overall row.
#' @noRd
ssi_withheld_roots <- function(withheld, parent) {
  is_withheld <- stats::setNames(rep(FALSE, length(parent)), names(parent))
  is_withheld[withheld] <- TRUE
  keeps <- vapply(
    withheld,
    function(cell) {
      ancestor <- parent[[cell]]
      # The walk stops at the table's own depth. decide refuses a missing or
      # dangling parent but not a cycle among ids that all exist as cells, so
      # this bound — not the validation — is what keeps a self-ancestral parent
      # map from spinning here; a cell in such a cycle then returns as its own
      # root rather than hang.
      steps <- 0L
      while (!is.na(ancestor) && nzchar(ancestor) &&
             steps < length(parent) && ancestor %in% names(parent)) {
        if (is_withheld[[ancestor]]) {
          return(FALSE)
        }
        ancestor <- parent[[ancestor]]
        steps <- steps + 1L
      }
      TRUE
    },
    logical(1L))
  withheld[keeps]
}

#' The cell a growing set takes next: the one with the fewest procedures among
#' those with which the set would meet the minimum, or, where none would, the one
#' with the fewest; ties by the row order.
#' @noRd
ssi_pick_to_meet <- function(aggregate, candidate_rows, candidate_orders,
                             candidate_counts) {
  meets <- vapply(
    seq_along(candidate_counts),
    function(i) identical(
      ssi_cell_class(ssi_union_of_counts(
        c(list(aggregate), list(candidate_counts[[i]])))),
      "open"),
    logical(1L))
  taken <- if (any(meets)) which(meets) else seq_along(candidate_counts)
  totals <- vapply(candidate_counts[taken], sum, numeric(1L))
  ord <- order(totals, candidate_orders[taken])
  candidate_rows[[taken[[ord[[1L]]]]]]
}

#' The decision over one SSI rate table. `rows` describes the table's cells:
#' columns `row` (a stable id), `kind` ("overall", "depth", "group", "stratum",
#' "remainder"), `parent` (NA for the overall row, the overall row for its groups
#' and depths, the group for its strata and remainder), `order` (the fixed group
#' order, the stratum number, the remainder last within its group), `department`,
#' `procedures` (per department after the exclusions), and optionally
#' `procedures_before_exclusions` (per department before them, defaulting to
#' `procedures`). One row per cell and contributing department, departments at
#' zero omitted, exactly one row per cell and department, and no NA department.
#' Returns one row per cell: `status` ("printed", "withheld", "pooled", "empty"),
#' `is_pool` (the cell sits in the pooled row), and `shows_footnote` (the
#' remainder's number of procedures may print).
#' @noRd
decide_ssi_disclosure <- function(rows) {
  required <- c("row", "kind", "parent", "order", "department", "procedures")
  if (!all(required %in% names(rows))) {
    rlang::abort(
      "`rows` must carry the columns row, kind, parent, order, department, and procedures.",
      class = "neoipcr_ssi_min_rows",
      .internal = TRUE)
  }
  if (!("procedures_before_exclusions" %in% names(rows))) {
    rows$procedures_before_exclusions <- rows$procedures
  }
  if (!.ssi_is_count(rows$procedures) ||
      !.ssi_is_count(rows$procedures_before_exclusions)) {
    rlang::abort(
      "Every row count must be a count of procedures.",
      class = "neoipcr_ssi_min_cell_count",
      .internal = TRUE)
  }
  if (anyNA(rows$department)) {
    rlang::abort(
      paste0(
        "The cell `", unique(rows$row[is.na(rows$department)][[1L]]),
        "` has a row with no department; one row per department is required."),
      class = "neoipcr_ssi_min_rows",
      .internal = TRUE)
  }
  # A separator that cannot appear in a cell id or a department: joining with a
  # space would let one id-and-department pair collide with another across the
  # boundary and misreport a duplicate that is not there.
  duplicated_cell <- duplicated(paste0(rows$row, "\u001f", rows$department))
  if (any(duplicated_cell)) {
    rlang::abort(
      paste0(
        "The cell `", unique(rows$row[duplicated_cell][[1L]]),
        "` has two rows for one department; the procedures must be summed upstream."),
      class = "neoipcr_ssi_min_rows",
      .internal = TRUE)
  }
  # Only the five kinds the decision handles are accepted. A row of any other kind
  # is governed by none of the rules and would print by default, so a disclosure
  # check would fail open on a malformed table; it is refused here by name, as a
  # bad department or a dangling parent is.
  bad_kind <- rows$row[!rows$kind %in%
                         c("overall", "depth", "group", "stratum", "remainder")]
  if (length(bad_kind) > 0L) {
    rlang::abort(
      paste0(
        "The cell `", unique(bad_kind)[[1L]],
        "` has a kind the decision does not handle."),
      class = "neoipcr_ssi_min_rows",
      .internal = TRUE)
  }
  overall_rows <- unique(rows$row[rows$kind == "overall"])
  if (length(overall_rows) != 1L) {
    rlang::abort(
      "`rows` must hold exactly one overall row.",
      class = "neoipcr_ssi_min_overall",
      .internal = TRUE)
  }
  overall <- overall_rows[[1]]

  # The exclusions only ever remove procedures, so a row cannot hold more after
  # them than before, and every non-overall cell must name a parent that is a
  # cell of this table: a dangling or missing parent makes the cascade's ancestor
  # walk and family totals read a cell that does not exist. Each abort names the
  # offending cell rather than let it vanish into the suppression logic.
  if (any(rows$procedures > rows$procedures_before_exclusions)) {
    bad_before <- unique(rows$row[rows$procedures > rows$procedures_before_exclusions])
    rlang::abort(
      paste0(
        "The cell `", bad_before[[1L]],
        "` has more procedures after the exclusions than before them."),
      class = "neoipcr_ssi_min_rows",
      .internal = TRUE)
  }
  cell_ids <- unique(rows$row)
  orphan <- rows$row[rows$kind != "overall" &
                       (is.na(rows$parent) | !nzchar(rows$parent))]
  if (length(orphan) > 0L) {
    rlang::abort(
      paste0(
        "The cell `", unique(orphan)[[1L]],
        "` has no parent; only the overall row may."),
      class = "neoipcr_ssi_min_rows",
      .internal = TRUE)
  }
  dangling <- rows$row[rows$kind != "overall" & !is.na(rows$parent) &
                         nzchar(rows$parent) & !rows$parent %in% cell_ids]
  if (length(dangling) > 0L) {
    rlang::abort(
      paste0(
        "The cell `", unique(dangling)[[1L]],
        "` names a parent that is not in the table."),
      class = "neoipcr_ssi_min_rows",
      .internal = TRUE)
  }

  cell_rows <- unique(rows$row)
  cell_at <- match(cell_rows, rows$row)
  cell_kind <- rows$kind[cell_at]
  cell_parent <- rows$parent[cell_at]
  cell_order <- rows$order[cell_at]
  names(cell_kind) <- names(cell_parent) <- names(cell_order) <- cell_rows
  cell_counts <- lapply(
    cell_rows,
    function(r) {
      i <- rows$row == r
      stats::setNames(as.integer(rows$procedures[i]), rows$department[i])
    })
  names(cell_counts) <- cell_rows
  cell_before <- vapply(
    cell_rows,
    function(r) sum(as.numeric(rows$procedures_before_exclusions[rows$row == r])),
    numeric(1L))
  cell_before_counts <- lapply(
    cell_rows,
    function(r) {
      i <- rows$row == r
      stats::setNames(
        as.integer(rows$procedures_before_exclusions[i]), rows$department[i])
    })
  names(cell_before_counts) <- cell_rows
  cell_class <- vapply(
    cell_rows,
    function(r) ssi_cell_class(cell_counts[[r]], before = cell_before[[r]]),
    character(1L))
  # The minimum cell governs overall rows, groups, strata, and the remainder.
  # Depths ride their overall row.
  governed_by_min <- cell_kind %in% c("overall", "group", "stratum", "remainder")
  status <- stats::setNames(
    ifelse(cell_class == "empty", "empty",
           ifelse(cell_class == "open" | !governed_by_min, "printed",
                  "withheld")),
    cell_rows)
  is_pool <- stats::setNames(rep(FALSE, length(cell_rows)), cell_rows)

  # On a partitioning table each group's procedures are exactly its strata and
  # remainder, and the groups' procedures are exactly the overall row's,
  # department by department — the strata exclude one another, every procedure
  # falls in one group, and a group's procedures in no stratum are its remainder.
  # The same holds of the counts before the exclusions. The depth cells are
  # exempt: each is a share of the overall row's procedures, not a part of them.
  # The cascade sums these children to decide what to withhold, so a table whose
  # rows do not add up is refused here by name, as a bad department or a dangling
  # parent is. A cell with no partition children — a group not broken into strata,
  # which is all its procedures standing as a single remainder, or an overall row
  # with no groups — is not checked against children it does not have: the cascade
  # never descends into a childless cell, so such a cell cannot give a withheld one
  # back.
  # The parent-to-children map over the partitioning cells (the depth cells aside,
  # which ride the overall block), derived once here and reused by the cascade's
  # descent and family totals below.
  children <- split(
    rows$row[rows$kind != "depth"], rows$parent[rows$kind != "depth"])
  children <- lapply(children, unique)
  partition_of <- function(cell, kinds) {
    kids <- children[[cell]]
    if (is.null(kids)) {
      character(0)
    } else {
      kids[cell_kind[kids] %in% kinds]
    }
  }
  partition_checks <- list()
  for (grp in cell_rows[cell_kind == "group"]) {
    kids <- partition_of(grp, c("stratum", "remainder"))
    if (length(kids) == 0L) {
      next
    }
    partition_checks[[length(partition_checks) + 1L]] <-
      list(cell = grp, children = kids, counts = cell_counts,
           column = "procedures")
    partition_checks[[length(partition_checks) + 1L]] <-
      list(cell = grp, children = kids, counts = cell_before_counts,
           column = "procedures before the exclusions")
  }
  overall_groups <- partition_of(overall, "group")
  if (length(overall_groups) > 0L) {
    partition_checks[[length(partition_checks) + 1L]] <-
      list(cell = overall, children = overall_groups, counts = cell_counts,
           column = "procedures")
    partition_checks[[length(partition_checks) + 1L]] <-
      list(cell = overall, children = overall_groups, counts = cell_before_counts,
           column = "procedures before the exclusions")
  }
  for (check in partition_checks) {
    mismatch <- .ssi_partition_mismatch(
      check$counts[[check$cell]], check$children, check$counts)
    if (!is.null(mismatch)) {
      rlang::abort(
        paste0(
          "The cell `", check$cell, "` has ", mismatch$parent, " ",
          check$column, " for department `", mismatch$department,
          "`, but its children sum to ", mismatch$children, "."),
        class = "neoipcr_ssi_min_partition",
        .internal = TRUE)
    }
  }

  # The overall row and its depths are one block: the depths hold the overall
  # row's procedures as their own denominator, so the minimum cannot split them
  # from it. An open overall row prints every depth; a withheld one takes the
  # printed depths with it, which keeps the printed depths adding up to it; an
  # empty overall row pools and cascades nothing and returns every cell empty,
  # since the partition check above guarantees no cell carries a procedure the
  # overall row does not. Where the overall cell is withheld, the edition's other
  # SSI figures are withheld with it — that withholding belongs to the dataset,
  # not to this table.
  if (!identical(status[[overall]], "printed")) {
    if (identical(status[[overall]], "withheld")) {
      depth_rows <- cell_rows[cell_kind == "depth"]
      status[depth_rows[status[depth_rows] == "printed"]] <- "withheld"
    }
    return(ssi_result(cell_rows, cell_kind, cell_parent, cell_order, status,
                      is_pool, cell_class))
  }

  # Pooling of the groups below the minimum: the pool grows by the partner that
  # takes it to the minimum, or by the smallest where none would, until it meets
  # the minimum or holds every group with procedures. A pool holding every group
  # — which is also the fate of a lone below-minimum group — prints no row of its
  # own and forms none; the cascade then withholds its members rather than print
  # counts no pool protects.
  groups <- cell_rows[cell_kind == "group"]
  groups <- groups[order(cell_order[groups])]
  seeds <- groups[status[groups] == "withheld"]
  if (length(seeds) > 0L) {
    pool <- seeds
    repeat {
      pool_union <- ssi_union_of_counts(
        lapply(pool, function(r) cell_counts[[r]]))
      pool_before <- sum(cell_before[pool])
      if (identical(ssi_cell_class(pool_union, before = pool_before), "open")) {
        break
      }
      outside <- setdiff(groups, pool)
      outside <- outside[cell_class[outside] != "empty"]
      if (length(outside) == 0L) {
        break
      }
      take <- ssi_pick_to_meet(
        pool_union, outside, cell_order[outside],
        lapply(outside, function(r) cell_counts[[r]]))
      pool <- c(pool, take)
    }
    pool_union <- ssi_union_of_counts(
      lapply(pool, function(r) cell_counts[[r]]))
    pool_before <- sum(cell_before[pool])
    groups_with_procedures <- groups[cell_class[groups] != "empty"]
    if (!all(groups_with_procedures %in% pool) &&
        identical(ssi_cell_class(pool_union, before = pool_before), "open")) {
      status[pool] <- "pooled"
      is_pool[pool] <- TRUE
      # A pooled group shows no strata and no remainder footnote: the pool
      # replaces the group rows, the strata beneath them included.
      pooled_kids <- unique(rows$row[rows$parent %in% pool &
                                       rows$kind %in% c("stratum", "remainder")])
      status[pooled_kids] <- "pooled"
    }
  }

  # Strata and remainder of every printed group row: every stratum below the
  # minimum is withheld; the remainder counts among the withheld cells as soon
  # as any stratum of its group is withheld, and a remainder below the minimum
  # starts that withholding on its own; further strata join, the smallest first
  # (ties by stratum number), until the withheld cells meet the minimum together
  # or every stratum with procedures is withheld.
  for (group in groups[status[groups] == "printed"]) {
    kid_rows <- unique(rows$row[rows$parent == group &
                                  rows$kind %in% c("stratum", "remainder")])
    kid_rows <- kid_rows[order(cell_order[kid_rows])]
    strata_only <- kid_rows[cell_kind[kid_rows] == "stratum"]
    below_strata <- strata_only[cell_class[strata_only] == "below"]
    withheld <- below_strata
    remainder <- kid_rows[cell_kind[kid_rows] == "remainder"]
    if (length(remainder) == 1L && !identical(status[[remainder]], "empty") &&
        (identical(cell_class[[remainder]], "below") || length(below_strata) > 0L)) {
      withheld <- c(withheld, remainder)
    }
    if (length(withheld) == 0L) {
      next
    }
    repeat {
      union_counts <- ssi_union_of_counts(
        lapply(withheld, function(r) cell_counts[[r]]))
      union_before <- sum(cell_before[withheld])
      if (identical(ssi_cell_class(union_counts, before = union_before), "open")) {
        break
      }
      printed <- setdiff(strata_only, withheld)
      printed <- printed[cell_class[printed] != "empty"]
      if (length(printed) == 0L) {
        break
      }
      take <- ssi_pick_to_meet(
        union_counts, printed, cell_order[printed],
        lapply(printed, function(r) cell_counts[[r]]))
      withheld <- c(withheld, take)
    }
    status[withheld] <- "withheld"
  }

  # The cascade: further cells are withheld wherever a printed total would give a
  # suppressed cell back. A printed cell states a suppressed one in two ways — as
  # a printed sibling of the family whose total closes on that cell, and as a
  # printed cell beneath it whose counts are the withheld one's. A child states
  # its parent only while the printed children of that parent still add up to the
  # parent's own counts, so the descent withholds the fewest while they still do
  # and leaves the rest printed once they no longer do. Cells are taken
  # smallest-first among those with which the withheld cells meet the minimum
  # together, else the fewest, and the withheld procedures are summed over the
  # deepest held cells only, so a cell and its withheld children are not counted
  # twice. The withheld cells must then meet the minimum together; when the last
  # cell that could state them is gone, the cascade stops. No withheld set under
  # an open overall row can itself reach the minimum: the partition of the cells
  # into the overall row is verified on entry, so the withheld procedures are a
  # part of an open row's own and its open cell bounds their union. The depths
  # never join: they ride the overall block. An overall row that meets the minimum
  # always prints.
  family_of <- function(cell) {
    kind <- cell_kind[[cell]]
    if (identical(kind, "stratum") || identical(kind, "remainder")) {
      return(cell_parent[[cell]])
    }
    if (identical(kind, "group")) {
      return(overall)
    }
    NA_character_
  }
  repeat {
    withheld_rows <- cell_rows[status == "withheld"]
    if (length(withheld_rows) == 0L) {
      break
    }
    roots <- ssi_withheld_roots(withheld_rows, cell_parent)
    root_union <- ssi_union_of_counts(
      lapply(roots, function(r) cell_counts[[r]]))
    root_before <- sum(cell_before[roots])
    meets_together <- identical(
      ssi_cell_class(root_union, before = root_before), "open")

    # A printed child states its withheld parent only while the printed children
    # of that parent still add up to the parent's own counts. Withhold the fewest
    # of a stated parent's printed children, one per pass; once the children no
    # longer sum to it, the rest state nothing and print on.
    taken <- character(0)
    for (cell in withheld_rows) {
      if (!(cell %in% names(children)) || sum(cell_counts[[cell]]) <= 0L) {
        next
      }
      printed_kids <- children[[cell]]
      printed_kids <- printed_kids[status[printed_kids] == "printed" &
                                     cell_class[printed_kids] != "empty"]
      if (length(printed_kids) == 0L) {
        next
      }
      kids_union <- ssi_union_of_counts(
        lapply(printed_kids, function(r) cell_counts[[r]]))
      # A child states its parent only while the printed children add up to the
      # parent's own counts, department by department. The comparison reads the
      # counts over their union of departments, not the name sets, so a department
      # one side lists at zero and the other omits does not wrongly call them
      # unlike and leave the children printed, giving the parent's total back.
      own <- cell_counts[[cell]]
      if (!is.null(.ssi_counts_union_mismatch(own, kids_union))) {
        next
      }
      totals <- vapply(printed_kids,
                       function(r) sum(cell_counts[[r]]), numeric(1L))
      ord <- order(totals, cell_order[printed_kids])
      taken <- c(taken, printed_kids[[ord[[1L]]]])
    }
    taken <- unique(taken)
    if (length(taken) > 0L) {
      status[taken] <- "withheld"
      next
    }
    if (meets_together) {
      break
    }
    # No printed child states a withheld cell: withhold the sibling whose family
    # total closes on it, smallest-first among those that let the withheld cells
    # meet the minimum together, else the fewest.
    families <- unique(stats::na.omit(vapply(withheld_rows, family_of,
                                             character(1L))))
    candidates <- character(0)
    for (family in families) {
      kids <- children[[family]]
      if (is.null(kids)) {
        next
      }
      printed_kids <- kids[status[kids] == "printed" &
                             cell_class[kids] != "empty"]
      candidates <- c(candidates, printed_kids)
    }
    candidates <- unique(candidates)
    if (length(candidates) == 0L) {
      break
    }
    take <- ssi_pick_to_meet(
      root_union, candidates, cell_order[candidates],
      lapply(candidates, function(r) cell_counts[[r]]))
    status[[take]] <- "withheld"
  }

  ssi_result(cell_rows, cell_kind, cell_parent, cell_order, status, is_pool,
             cell_class)
}

#' The decision's result frame over the cells and their final statuses: the
#' remainder's footnote shows only where the remainder prints, meets the
#' minimum, and no stratum of its group is withheld.
#' @noRd
ssi_result <- function(cell_rows, cell_kind, cell_parent, cell_order, status,
                       is_pool, cell_class) {
  children <- split(cell_rows, cell_parent)
  children <- lapply(children, unique)
  shows_footnote <- vapply(
    cell_rows,
    function(r) {
      if (!identical(cell_kind[[r]], "remainder")) {
        return(FALSE)
      }
      if (!identical(status[[r]], "printed")) {
        return(FALSE)
      }
      if (!identical(cell_class[[r]], "open")) {
        return(FALSE)
      }
      group <- cell_parent[[r]]
      strata <- children[[group]]
      strata <- strata[!is.null(strata) & cell_kind[strata] == "stratum"]
      !any(status[strata] == "withheld")
    },
    logical(1L))
  tibble::tibble(
    row = cell_rows,
    kind = cell_kind[cell_rows],
    parent = cell_parent[cell_rows],
    order = cell_order[cell_rows],
    status = unname(status[cell_rows]),
    is_pool = unname(is_pool[cell_rows]),
    shows_footnote = unname(shows_footnote))
}
