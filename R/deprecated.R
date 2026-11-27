## Programming helpers whose exports are deprecated in poputils 0.8.0,
## and removed in the release after (dac spec/messages.md, Q4).
## Each wrapper warns, then calls the internal implementation,
## '<name>_impl()', which poputils keeps using.

#' Check Whole Number
#'
#' `r lifecycle::badge("deprecated")`
#'
#' `check_n()` is deprecated, and will be removed in the release
#' after poputils 0.8.0. Packages that need it can keep their own copy.
#'
#' Check that `n` is  finite, non-NA scalar that
#' is an integer or integerish (ie is equal to `round(n)`),
#' and optionally within a specified range
#' and divisible by a specified number.
#'
#' @param n A whole number
#' @param nm_n Name for 'n' to be used in error messages
#' @param min Minimum value 'n' can take. Can be NULL.
#' @param max Maximum values 'n' can take. Can be NULL.
#' @param divisible_by 'n' must be divisible by this. Can be NULL.
#'
#' @returns
#' If all tests pass, `check_n()` returns `TRUE` invisibly.
#' Otherwise it throws an error.
#'
#' @examples
#' check_n(10, nm_n = "count", min = 0, max = NULL, divisible_by = 1)
#' check_n(10, nm_n = "count", min = NULL, max = NULL, divisible_by = NULL)
#' check_n(10, nm_n = "n", min = 5, max = 10, divisible_by = 2)
#' @export
check_n <- function(n, nm_n, min, max, divisible_by) {
  lifecycle::deprecate_warn(when = "0.8.0", what = "check_n()",
                            details = "Packages that need it can keep their own copy.")
  check_n_impl(n = n, nm_n = nm_n, min = min, max = max, divisible_by = divisible_by)
}


#' Check that Arguments have Same Length
#'
#' `r lifecycle::badge("deprecated")`
#'
#' `check_equal_length()` is deprecated, and will be removed in the release
#' after poputils 0.8.0. Packages that need it can keep their own copy.
#'
#' Check that `x` and `y` have the same length.
#'
#' @param x,y Arguments to compare
#' @param nm_x,nm_y Names to use in error message
#'
#' @returns 'TRUE', invisibly.
#'
#' @examples
#' x <- 1:3
#' y <- 3:1
#' check_equal_length(x = x,
#'                    y = y,
#'                    nm_x = "x",
#'                    nm_y = "y")
#' @export
check_equal_length <- function(x, y, nm_x, nm_y) {
  lifecycle::deprecate_warn(when = "0.8.0", what = "check_equal_length()",
                            details = "Packages that need it can keep their own copy.")
  check_equal_length_impl(x = x, y = y, nm_x = nm_x, nm_y = nm_y)
}


#' Check that Colnum Vectors do not Overlap
#'
#' `r lifecycle::badge("deprecated")`
#'
#' `check_no_overlap_colnums()` is deprecated, and will be removed in the release
#' after poputils 0.8.0. Packages that need it can keep their own copy.
#'
#' Given a named list of colnum vectors, like those
#' produced by [tidyselect::eval_select()],
#' throw an error if there is an overlap.
#'
#' @param x A named list of integer vectors.
#'
#' @return `TRUE`, invisibly
#'
#' @seealso [tidyselect::eval_select()]
#'
#' @examples
#' x <- list(arg1 = c(age = 1L),
#'           arg2 = c(gender = 4L, region = 5L))
#' check_no_overlap_colnums(x)
#' @export
check_no_overlap_colnums <- function(x) {
  lifecycle::deprecate_warn(when = "0.8.0", what = "check_no_overlap_colnums()",
                            details = "Packages that need it can keep their own copy.")
  check_no_overlap_colnums_impl(x = x)
}


#' Get a named vector of column indices
#' for the grouping variables in a
#' grouped data frame
#'
#' `r lifecycle::badge("deprecated")`
#'
#' `groups_colnums()` is deprecated, and will be removed in the release
#' after poputils 0.8.0. Packages that need it can keep their own copy.
#'
#' Construct a named vector of indices
#' equivalent to the vectors produced by
#' tidyselect::eval_select, but for the grouping
#' variables in an object of class
#' "grouped_df".
#'
#' If `data` is not grouped, then `groups_colnums`
#' returns a zero-length vector.
#' 
#' @param data A data frame.
#'
#' @returns A named integer vector.
#'
#' @examples
#' library(dplyr)
#' df <- data.frame(x = 1:4,
#'                  g = c(1, 1, 2, 2))
#' groups_colnums(df)
#' df <- group_by(df, g)
#' groups_colnums(df)
#' @export
groups_colnums <- function(data) {
  lifecycle::deprecate_warn(when = "0.8.0", what = "groups_colnums()",
                            details = "Packages that need it can keep their own copy.")
  groups_colnums_impl(data = data)
}


#' Turn a Matrix Into a List of Columns or Rows
#'
#' `r lifecycle::badge("deprecated")`
#'
#' `matrix_to_list_of_cols()` is deprecated, and will be removed in the release
#' after poputils 0.8.0. Packages that need it can keep their own copy.
#'
#' Given a matrix, create a list, each element of which contains
#' a column or row from the matrix.
#'
#' `matrix_to_list_of_cols()` and `matrix_to_list_of_rows()` are
#' internal functions, for use by developers, and would not
#' normally be called directly by end users.
#' 
#' @param m A matrix
#'
#' @return
#' - `matrix_to_list_of_cols()` A list of vectors,
#'   each of which is a column from `m`.
#' - `matrix_to_list_of_rows()`, A list of vectors,
#'   each of which is a row from `m`.
#'
#' @examples
#' m <- matrix(1:12, nrow = 3)
#' matrix_to_list_of_cols(m)
#' matrix_to_list_of_rows(m)
#' @export
matrix_to_list_of_cols <- function(m) {
  lifecycle::deprecate_warn(when = "0.8.0", what = "matrix_to_list_of_cols()",
                            details = "Packages that need it can keep their own copy.")
  matrix_to_list_of_cols_impl(m = m)
}


#' @export
#' @rdname matrix_to_list_of_cols
matrix_to_list_of_rows <- function(m) {
  lifecycle::deprecate_warn(when = "0.8.0", what = "matrix_to_list_of_rows()",
                            details = "Packages that need it can keep their own copy.")
  matrix_to_list_of_rows_impl(m = m)
}
