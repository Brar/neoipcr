test_that("a cache entry is served only to the threshold its figure was flagged against", {
  # The cache helpers take the dataset as the container; these stand in as the
  # pipeline hands them one, each carrying the threshold its calculation set.
  env <- new.env(parent = emptyenv())
  at_five <- function() list(metadata = list(sparse_threshold = 5L), .cache = env)
  at_nine <- function() list(metadata = list(sparse_threshold = 9L), .cache = env)
  plain <- function() list(metadata = list(), .cache = env)

  neoipcr:::cache("figure at five", at_five(), "some_key")

  # 1: a calculation under another threshold reads nothing: the stored figure's
  # flags answer to a different sparse-data cut than its rows would test.
  expect_null(neoipcr:::get_cached(at_nine(), "some_key"))
  # 2: an import no `calculate_*_data()` has run flags at the default cut
  # (`.dataset_threshold()`), so it too reads nothing a threshold named.
  expect_null(neoipcr:::get_cached(plain(), "some_key"))
  # 3: the same threshold is served the figure.
  expect_identical(neoipcr:::get_cached(at_five(), "some_key"), "figure at five")

  # 4: a builder's figure cached on an import without a threshold serves that
  # import, and nothing a threshold names.
  neoipcr:::cache("figure at default", plain(), "other_key")
  expect_identical(neoipcr:::get_cached(plain(), "other_key"), "figure at default")
  expect_null(neoipcr:::get_cached(at_five(), "other_key"))
})

test_that("two thresholds past fifteen significant digits share no entry", {
  # `as.character` names whole doubles at this size by the same fifteen
  # significant digits, so these two thresholds must not name the same entry.
  env <- new.env(parent = emptyenv())
  at_huge <- function() list(metadata = list(sparse_threshold = 1e15), .cache = env)
  at_huge_plus_one <- function() {
    list(metadata = list(sparse_threshold = 1e15 + 1), .cache = env)
  }

  neoipcr:::cache("figure at the huge cut", at_huge(), "some_key")
  expect_null(neoipcr:::get_cached(at_huge_plus_one(), "some_key"))
})

test_that("a calculation under another threshold recomputes beside the entries the first left", {
  ds <- make_calc_test_ds()
  calculate_department_data(ds, sparse_threshold = 5L)
  at_five <- sort(ls(ds$.cache))
  expect_gt(length(at_five), 0L)
  calculate_department_data(ds, sparse_threshold = 9L)
  held <- sort(ls(ds$.cache))
  # The second calculation read none of the first's entries — its figures test
  # another cut — and recomputed its own: every entry of the first stands, and
  # every entry the first does not carry is the second's, named under the
  # threshold the second set.
  expect_true(all(at_five %in% held))
  expect_gt(length(held), length(at_five))
  expect_true(all(grepl("\\.t9$", setdiff(held, at_five))))
})

test_that("a second calculation at the same threshold leaves the cache as the first left it", {
  ds <- make_calc_test_ds()
  first <- calculate_department_data(ds, sparse_threshold = 9L)
  keys <- sort(ls(ds$.cache))
  again <- calculate_department_data(ds, sparse_threshold = 9L)
  # The serving itself is proven by the test "a second default call reads its
  # table off the dataset's cache", through the public calls: what stands
  # observable here is that the first call left its entries on the dataset,
  # the second needed nothing beyond them, and it wrote no fresh entry.
  expect_gt(length(keys), 0L)
  expect_equal(sort(ls(ds$.cache)), keys)
  expect_equal(again$n_patient_days, first$n_patient_days)
})

test_that("no value an earlier build cached answers a builder", {
  # A dataset saved with its cache carries the entries of the build that filled
  # it. Every key names the layout of the cached values, so entries under the
  # keys without one, and under another layout's, answer nothing: neither a
  # table nor a count a table is built from.
  ds <- make_calc_test_ds()
  builders <- list(
    get_incidence_density_rate_table, get_usage_density_rate_table,
    get_surgery_rate_table, get_ref_surgery_rate_table, get_ssi_rate_table,
    get_ref_ssi_rate_table, get_dev_ass_incidence_density_rate_table,
    get_abr_infection_rate_table, neoipcr:::.table_contributors)
  fresh <- lapply(builders, \(build) build(ds))
  keys <- ls(ds$.cache)
  layout <- neoipcr:::.cache_key(ds, "")
  expect_gt(length(keys), length(builders))
  expect_true(all(endsWith(keys, layout)))
  stale <- new.env(parent = emptyenv())
  for (key in keys)
    for (earlier in c("", ".l0"))
      assign(sub(paste0(layout, "$"), earlier, key),
             tibble::tibble(stale = TRUE), envir = stale)
  ds$.cache <- stale
  expect_equal(lapply(builders, \(build) build(ds)), fresh)
})

test_that("a second default call reads its table off the dataset's cache", {
  # The helpers' pins show a stored figure answers its own threshold alone;
  # what a builder does with one is the same through its own door. A served
  # call returns the very object `cache()` stored, as `get_cached()` hands
  # out the stored object itself, while a recomputed call builds a fresh one.
  # The values cannot tell the two apart, both answering the same table, so
  # the assertion reads the object's address, which `rlang::obj_address()`
  # takes without writing anything.
  ds <- make_calc_test_ds()
  first <- get_usage_density_rate_table(ds)
  second <- get_usage_density_rate_table(ds)
  expect_identical(second, first)
  expect_identical(rlang::obj_address(second), rlang::obj_address(first))
})
