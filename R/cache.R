add_class <- function(x, class_name) {
  check_character(class_name, allow_null = FALSE, allow_na = FALSE)
  class(x) <- c(class_name, class(x))
  return(x)
}

# A cached figure answers to the sparse-data threshold its rows flagged
# against (§13.1.2), and the cache rides on the dataset across calculations:
# the threshold a container's metadata carries therefore composes into the
# key, so an entry one calculation warmed never answers another testing a
# different cut. An import no `calculate_*_data()` has run carries no
# threshold and flags at the default, as `.dataset_threshold()` reads it; its
# builders' entries stay under the plain key, which a thresholded calculation
# neither reads nor writes.
.cache_key <- function(container, key) {
  threshold <- container$metadata$sparse_threshold
  if (is.null(threshold)) return(key)
  # `sprintf` with `%.0f` names whole-number doubles apart where `as.character`
  # would fold them into one string by rounding to fifteen significant digits.
  paste0(key, ".t", sprintf("%.0f", threshold))
}

cache <- function(x, container, key) {
  container$.cache[[.cache_key(container, key)]] = x
  return(x)
}

clean_cache <- function(x) {
  rm(list = ls(envir = x$.cache), envir = x$.cache)
}

new_cache <- function(x) {
  x$.cache <- new.env(parent = emptyenv())
  x
}

# The dataset a calculation works on. Under `use_cache = FALSE` it is the
# caller's dataset with a cache private to the calculation in place of the
# environment every copy of the dataset shares: the calculation reads nothing
# cached before it, and the caller's cache keeps its entries, none read and
# none written, while each figure the calculation's tables share is still
# computed once. `clean_cache()` is not used, since it empties the shared
# environment, the caller's own.
with_call_cache <- function(x, use_cache) {
  if (use_cache) x else new_cache(x)
}

get_cached <- function(container, key) {
  if (!is.null(container$.cache) &&
      !is.null(r <- get0(.cache_key(container, key), envir = container$.cache)))
    return(r)

  return(NULL)
}
