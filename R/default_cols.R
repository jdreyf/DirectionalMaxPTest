#' Columns to use when none are given
#'
#' A table with exactly four columns is used as `c(stat1, p1, stat2, p2)`. Otherwise, `cols` must be given, so that extra columns
#' aren't silently tested or ignored.
#'
#' @inheritParams dmt
#' @return `cols`, or `1:4` if `cols` is `NULL`.
#' @noRd

default_cols <- function(tab, cols){
  if (!is.null(cols)) return(cols)
  if (NCOL(tab) != 4) stop("'tab' has ", NCOL(tab), " columns, so please specify 'cols'.", call. = FALSE)
  1:4
}
