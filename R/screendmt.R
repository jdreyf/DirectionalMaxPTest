#' Directional MaxP Test that uses screening to improve adjusted p-values
#'
#' Directional MaxP Test that uses screening to improve adjusted p-values with signed statistics and p-values supplied via `tab`. 
#' This can be used to find rows where there is replication in a common direction across two or more studies or where there is mediation.
#' 
#' @param p.adj.rate Either "FDR" for false discovery rate or "FWER" for family-wise error rate, the rate controlled by the Bonferroni procedure.
#' @param keep.input Logical, should returned data frame include `tab[, cols]`? If so, `tab` must have column names and these
#' cannot include "chisq", "p", and "FDR" or "FWER" (depending on `p.adj.rate`).
#' @inheritParams dmt
#' @return Data frame whose rows correspond to the rows of `tab` with the same row names and whose columns include
#' \describe{
#' \item{chisq}{Chi-square on 1 degree of freedom}
#' \item{p}{P-value}
#' \item{FDR or FWER}{Adjusted p-value}
#' }
#' @details Larger chi-square values are more significant. `tab` must have more than one row.
#' @md
#' @export

screendmt <- function(tab, cols=1:ncol(tab), sgn.equal=TRUE, prod.sgn=NULL, reorder.rows=FALSE, p.adj.rate=c("FDR", "FWER"), prefix=NULL, keep.input=FALSE){
  p.adj.rate <- match.arg(p.adj.rate, c("FDR", "FWER"))
  stopifnot(length(cols) %% 2 == 0, length(cols) >= 4)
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
  
  stat.cols <- cols[seq(1, length(cols), by = 2)]
  p.cols <- cols[seq(2, length(cols), by = 2)]
  # don't reorder rows if don't have row names to identify the rows
  stopifnot(0 <= tab[, p.cols], tab[, p.cols] <= 1, !is.na(tab[, cols]), is.logical(reorder.rows), is.logical(keep.input), !is.na(prefix), 
            !is.null(rownames(tab)), nrow(tab) > 1)
  if (keep.input) stopifnot(!is.null(colnames(tab)), !(colnames(tab)[cols] %in% c("chisq", "p")))
  if (keep.input & p.adj.rate=="FDR") stopifnot(!colnames(tab)[cols] %in% "FDR")
  if (keep.input & p.adj.rate=="FWER") stopifnot(!colnames(tab)[cols] %in% "FWER")
  
  # don't keep input here, since input could contain column names that clash with temporary columns
  hm <- dmt(tab=tab, cols=cols, sgn.equal = sgn.equal, reorder.rows=FALSE, fdr.method="BH", prefix=NULL) |>
    dplyr::select(!FDR)
  M <- nrow(tab)
  
  # all studies must replicate, so screen on the second-largest p-value, i.e. the smaller one for two studies
  # sort & restore rows by position, since dplyr::arrange() renumbers integer row names
  # row.ind is first, so that the select() calls that drop temporary columns keep it
  tab2 <- data.frame(row.ind = 1:M, tab[, p.cols, drop=FALSE], hm) |>
    dplyr::mutate(filt.p = apply(as.matrix(tab[, p.cols, drop=FALSE]), MARGIN=1, FUN=function(pv) sort(pv)[length(pv) - 1]),
                  sel.p = pmax(p, filt.p)) |>
    dplyr::arrange(sel.p) |>
    dplyr::mutate(rnk = 1:M,
                  adj.num = findInterval(sel.p, sort(filt.p)))
  # adj.num is equivalent to apply(as.matrix(tab2$sel.p), 1, FUN=function(xx) sum(tab2$filt.p <= xx)), but faster
  
  if (p.adj.rate == "FDR"){
    tab2 <- tab2 |> dplyr::mutate(bh.point = adj.num*sel.p/rnk, FDR = cummin(bh.point[M:1])[M:1]) |>
      dplyr::select(!(filt.p:bh.point))
  } else {
    tab2 <- tab2 |> dplyr::mutate(holm.point = adj.num*sel.p, FWER = pmin(cummin(holm.point[M:1])[M:1], 1)) |>
      dplyr::select(!(filt.p:holm.point))
  }
  
  tab2 <- tab2[order(tab2$row.ind),, drop=FALSE] |> dplyr::select(-(1:(length(p.cols) + 1)))
  rownames(tab2) <- rownames(tab)
  adj.p <- tab2[, p.adj.rate]
  p.v <- tab2[, "p"]
  if (!is.null(prefix)) colnames(tab2) <- paste(prefix, colnames(tab2), sep=".")
  if (keep.input) tab2 <- data.frame(tab2, tab[, cols, drop=FALSE])
  if (reorder.rows) tab2 <- tab2[order(adj.p, p.v),, drop=FALSE]
  tab2
}
