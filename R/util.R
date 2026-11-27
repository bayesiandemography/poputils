
#' Wrap External Selection Vectors in 'all_of()'
#'
#' If quosure `q` evaluates (in its own environment) to a character or integer
#' vector, treat it as an external-vector selection and wrap it in
#' `tidyselect::all_of()`. Otherwise return the quosure unchanged.
#'
#' This avoids tidyselect's "external vector in selections" deprecation warning
#' when users pass e.g. `cols = cols`, where `cols` is a character vector.
#'
#' @param q A quosure (typically from `enquo()`)
#' 
#' @return A quosure, possibly rewritten as `all_of(<evaluated vector>)`.
#' 
#' @noRd
as_all_of_if_vector <- function(q) {
  val <- tryCatch(rlang::eval_tidy(q), error = function(e) NULL)
  if (is.character(val) || is.integer(val)) {
    rlang::new_quosure(expr = rlang::expr(all_of(!!val)),
                       env = rlang::get_env(q))
  }
  else {
    q
  }
}


## HAS_TESTS
#' Shift column positions after earlier columns have been removed
#'
#' @param colnums Named integer vector of column positions, as produced
#' by `tidyselect::eval_select()`.
#' @param removed Integer vector of positions that were removed,
#' in the original data frame.
#'
#' @returns `colnums` with each entry reduced by the number of
#' removed positions strictly to its left. Names are preserved.
#'
#' @noRd
shift_colnums <- function(colnums, removed) {
  if (length(colnums) == 0L || length(removed) == 0L)
    return(colnums)
  n_before <- integer(length(colnums))
  for (i in seq_along(colnums))
    n_before[[i]] <- sum(removed < colnums[[i]])
  colnums - n_before
}


## HAS_TESTS
## Implementation of groups_colnums_impl(), whose export is deprecated (R/deprecated.R).
groups_colnums_impl <- function(data) {
    if (!is.data.frame(data))
        cli::cli_abort(c("{.arg data} is not a data frame.",
                         i = "{.arg data} has class {.cls {class(data)}}."))
    attr <- attributes(data)
    has_groups <- "groups" %in% names(attr)
    if (has_groups) {
        nms_data <- attr$names
        groups <- attr$groups
        nms_groups <- setdiff(colnames(groups), ".rows")
        ans <- match(nms_groups, nms_data)
        names(ans) <- nms_groups
    }
    else {
        ans <- integer()
        names(ans) <- character()
    }
    ans
}


## HAS_TESTS
#' Turn a row from a data frame into a key=val string,
#' with mark-up expected by cli::cli_abort
#'
#' @param row A single row from a data frame
#'
#' @returns A string
#'
#' @noRd
make_str_key <- function(row) {
    key <- names(row)
    key <- sprintf("{.arg %s}", key)
    val <- vapply(row, format, "")
    val <- sprintf("{.val %s}", val)
    ans <- paste(key, val, sep = "=")
    ans <- paste(ans, collapse = ", ")
    ans
}
    

## HAS_TESTS
## Implementation of matrix_to_list_of_cols_impl(), whose export is deprecated (R/deprecated.R).
matrix_to_list_of_cols_impl <- function(m) {
    if (!is.matrix(m))
        cli::cli_abort(c("{.arg m} is not a matrix.",
                         i = "{.arg m} has class {.cls {class(m)}}."))
    if (ncol(m) > 0L) {
        ans <-  apply(m,
                      MARGIN = 2L,
                      FUN = identity,
                      simplify = FALSE)
        names(ans) <- colnames(m)
    }
    else
        ans <- list()
    ans
}

## Implementation of matrix_to_list_of_rows_impl(), whose export is deprecated (R/deprecated.R).
matrix_to_list_of_rows_impl <- function(m) {
    if (!is.matrix(m))
        cli::cli_abort(c("{.arg m} is not a matrix.",
                         i = "{.arg m} has class {.cls {class(m)}}."))
    if (nrow(m) > 0L) {
        ans <- apply(m,
                     MARGIN = 1L,
                     FUN = identity,
                     simplify = FALSE)
        names(ans) <- rownames(m)
    }
    else
        ans <- list()
    ans
}

