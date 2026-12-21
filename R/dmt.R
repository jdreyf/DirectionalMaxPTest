#' Directional MaxP Test
#'
#' Directional MaxP Test with signed statistics and p-values supplied via `tab`. This can be used to find rows where
#' there is replication in a common direction across two or more studies or where there is mediation.
#'
#' @param tab Matrix-like object with statistical and p-value columns. Only the signs of the statistics columns are used.
#' `tab` should have non-duplicated row names and should not have missing values.
#' @param cols Vector of column indices or names for statistics and p-values in pairs. For example, for replication across three studies:
#' `c(stat1, p1, stat2, p2, stat3, p3)`. If `NULL`, `tab` must have exactly four columns, which are used as `c(stat1, p1, stat2, p2)`.
#' @param sgn.equal Boolean; should the signs for the different statistics per analyte agree? For replication, this should be `TRUE`,
#' whereas for directional mediation when the exposure decreases the outcome, this should be `FALSE`. `FALSE` is allowed only for
#' two studies, since with more studies, signs that aren't all equal don't show the direction of every study. (This property was previously
#' encoded by the argument `prod.sgn` for mediation or replication with two studies, where `prod.sgn = 1` if and only if `sgn.equal = TRUE`.)
#' @param prod.sgn Either `1` or `-1`. The sign of the product of the statistics under the alternative hypothesis. For replication, this should be `1`.
#' @param prefix Character string to add to beginning of column names. \code{NULL} does not add a prefix.
#' @param fdr.method Character string; either "BH" for Benjamini-Hochberg or "BY" for Benjamini-Yekutieli.
#' See stats::p.adjust.
#' @param reorder.rows Logical, should rows be reordered by p-value?
#' @param keep.input Logical, should returned data frame include `tab[, cols]`? If so, `tab` must have column names and these
#' cannot include "chisq", "p", or "FDR".
#' @return Data frame whose rows correspond to the rows of `tab` with the same row names and whose columns include
#' \describe{
#' \item{chisq}{Chi-square on 1 degreee of freedom.}
#' \item{p}{P-value}
#' \item{FDR}{Adjusted p-value}
#' }
#' @details Larger chi-square values are more significant.
#' @export

dmt <- function(tab, cols=NULL, sgn.equal=TRUE, prod.sgn=NULL, reorder.rows=FALSE, fdr.method=c("BH", "BY"), prefix=NULL, keep.input=FALSE){
  fdr.method <- match.arg(fdr.method, c("BH", "BY"))
  cols <- default_cols(tab, cols)

  # Ensure the columns are in pairs and there are at least two studies
  stopifnot(length(cols) %% 2 == 0, length(cols) >= 4, is.logical(sgn.equal))
  check_tab(tab, num.cols = cols)
  
  # Backward compatibility layer for prod.sgn
  if (!is.null(prod.sgn)) {
    warning("Argument 'prod.sgn' is deprecated; please use 'sgn.equal' instead.", call. = FALSE)
    
    if (length(cols) > 4) {
      warning("'prod.sgn' is ignored when testing more than 2 studies. Using 'sgn.equal'.", call. = FALSE)
    } else {
      stopifnot(prod.sgn %in% c(1, -1))
      sgn.equal <- (prod.sgn == 1)
    }
  }
  stopifnot(is.logical(sgn.equal))
  # with > 2 studies, unequal signs can come from two studies of opposite sign, so the remaining study's sign would be ignored
  if (!sgn.equal && length(cols) > 4) stop("'sgn.equal = FALSE' is only valid for two studies.", call. = FALSE)

  # Split columns into stats and p-values
  stat.cols <- cols[seq(1, length(cols), by = 2)]
  p.cols <- cols[seq(2, length(cols), by = 2)]
  
  # Ensure proper format and no missing values
  stopifnot(0 <= tab[, p.cols], tab[, p.cols] <= 1, !is.na(tab[, cols]), is.logical(reorder.rows), is.logical(keep.input), !is.null(rownames(tab)))
  if (keep.input) stopifnot(!is.null(colnames(tab)), !(colnames(tab[, cols, drop=FALSE]) %in% c("chisq", "p", "FDR")))
  
  # Warning if all stats have the same sign
  if (nrow(tab) > 10 && (all(tab[, stat.cols] >= 0) || all(tab[, stat.cols] <= 0))) {
    warning("All stats are the same sign, which is possible but unlikely for more than ten two-sided stats.")
  }
  
  # Prepare results matrix
  res <- matrix(NA, nrow=nrow(tab), ncol=3, dimnames=list(rownames(tab), c("chisq", "p", "FDR")))
  
  # order columns per row
  p.tab.o <- t(apply(data.matrix(tab[, p.cols, drop=FALSE]), MARGIN = 1, FUN=sort, na.last=TRUE))
  colnames(p.tab.o)[ncol(p.tab.o)] <- "maxp"
  
  # Compute the sign consistency across statistics
  sgn.eq.v <- apply(tab[, stat.cols, drop=FALSE], MARGIN=1, FUN=function(vv) all(sign(vv) == sign(vv[1])))
  # Assign p=1 to analytes with non-matching signs or with a statistic of zero, which has no direction
  nonzero.v <- apply(tab[, stat.cols, drop=FALSE], MARGIN=1, FUN=function(vv) all(vv != 0))
  sgn.bool <- nonzero.v & sgn.eq.v == sgn.equal
  if (any(!sgn.bool)) res[which(!sgn.bool), "p"] <- 1
  if (any(sgn.bool)) res[which(sgn.bool), "p"] <- p.tab.o[which(sgn.bool), "maxp"] / 2
  
  res[, "chisq"] <- stats::qchisq(p=res[, "p"], df=1, lower.tail = FALSE)
  res[, "FDR"] <- stats::p.adjust(res[, "p"], method = fdr.method)
  
  p.v <- res[, "p"] # get p-values before columns are renamed
  if (!is.null(prefix)) colnames(res) <- paste(prefix, colnames(res), sep=".") # don't want prefix added to keep.input columns
  if (keep.input) res <- data.frame(res, tab[, cols, drop=FALSE])
  if (reorder.rows) res <- res[order(p.v),, drop=FALSE]
  data.frame(res)
}
