
as_vec <- function(x) {
  # tidySummarizedExperiment can expose assays as data.frame columns;
  # coerce to matrix first so as.vector() returns cell-wise values.
  if (is.data.frame(x)) {
    x <- as.matrix(x)
  }
  x <- as.vector(x)
  # unintuitively, a matrix of lists does NOT
  # become a vector after `as.vector()`,
  # must remove dim
  dim(x) <- NULL
  x
}

maybe_phantom <- function(x) {
  if (isS4(x)) return(vec_phantom(x))
  x
}

# A vctrs vector of the same length as `x`.
#
# Atomic columns, lists, and factors already are vectors and pass through.
# `Rle` is expanded so its values keep their type. Other S4 columns, such as a
# `SplitDataFrameList`, are not vectors: `vec_size()` refuses them and, on the
# way there, calls the deprecated `dim()` / `nrow()` / `ncol()` methods. Those
# are shown with the one-line cell summary `DataFrame` itself prints.
as_repeatable <- function(x) {
  if (vctrs::vec_is(x)) {
    return(x)
  }

  if (methods::is(x, "Rle")) {
    expanded <- as.vector(x)
    if (vctrs::vec_is(expanded)) {
      return(expanded)
    }
  }

  summary <- tryCatch(
    as.character(S4Vectors::showAsCell(x)),
    error = function(e) NULL
  )
  if (is.character(summary) && length(summary) == length(x)) {
    names(summary) <- NULL
    return(summary)
  }

  rep_len(paste0("<", class(x)[[1L]], ">"), length(x))
}

# Repeat one metadata column onto the feature-by-sample grid.
# `each = TRUE` repeats every element (a colData column, once per feature).
# `each = FALSE` repeats the whole vector (a rowData column, once per sample).
repeat_metadata <- function(x, times, each = FALSE) {
  x <- as_repeatable(x)
  x <- if (isTRUE(each)) {
    vec_rep_each(x, times = times)
  } else {
    vec_rep(x, times = times)
  }
  maybe_phantom(x)
}

vec_phantom <- function(x) {
  vctrs::new_vctr(
    seq_len(length.out = length(x)),
    phantomData = x,
    class = "vec_phantom"
  )
}

sep_ <- function(n) {
  x <- vctrs::vec_rep("|", times = n)
  class(x) <- "|"
  x
}
