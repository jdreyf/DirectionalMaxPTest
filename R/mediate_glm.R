#' Mediation analysis using ScreenDMT with glm
#'
#' Mediation analysis for many analytes with ScreenDMT. It tests if rows of \code{M} mediate the effect of exposure \code{E} on outcome
#' \code{Y}. E-->M is tested with `lm`. E-->Y and M-->Y are tested with `lm` if `fam = "gaussian"` and otherwise with `glm` and family `fam`.
#' Before applying, you should know a priori the direction that \code{E} changes \code{Y} and verify
#' that \code{E} changes \code{Y} significantly and in the same direction here.
#'
#' @param E A numeric vector of exposures.
#' @param M A numeric matrix with one row per feature and one column per sample of mediators.
#' Must have more than one feature and have row names and column names.
#' @param Y A numeric vector of \code{length(E)} of outcomes.
#' @param covariates Numeric vector with one element per sample or matrix-like object with rows corresponding
#' to samples and columns to covariates to be adjusted for. Factors must be supplied as columns of a data frame. Columns cannot be
#' named "E", "Y", or "m.v".
#' @param fam Character string of family to use in generalized linear model of \code{Y}. The default
#' \code{"gaussian"} reduces to the usual linear regression model. See stats::family.
#' @param verbose Logical; should messages be given for lack of association between \code{E} & \code{Y} and filtering?
#' @param check.names Logical; should \code{names(E)==colnames(M) & colnames(M)==names(Y)} be checked? If so, sample names of
#' \code{covariates} are also checked, and there is a warning if \code{E} or \code{Y} has no names.
#' @inheritParams dmt
#' @inheritParams screendmt
#' @return Data frame with columns
#' \describe{
#' \item{EMY.chisq}{Overall chi-square for mediation on 1 degreee of freedom.}
#' \item{EMY.p}{Overall p-value for mediation}
#' \item{EMY.FDR}{Overall FDR for mediation}
#' \item{EM.z}{z-score for E-->M, not accounting for direction}
#' \item{EM.p}{p-value for E-->M, not accounting for direction}
#' \item{MY.z}{z-score for M-->Y, not accounting for direction}
#' \item{MY.p}{p-value for M-->Y, not accounting for direction}
#' }
#' @details \code{E}\ cannot have \code{NA}s, but \code{M} and \code{Y} may have some \code{NA}s.
#'
#' Larger chi-square values are more significant.
#' @export

mediate_glm <- function(E, M, Y, covariates=NULL, fam="gaussian", reorder.rows=TRUE, p.adj.rate=c("FDR", "FWER"),
                   verbose=TRUE, check.names=TRUE){
  p.adj.rate <- match.arg(p.adj.rate, c("FDR", "FWER"))
  check_tab(M, num.cols = 1:ncol(M))
  stopifnot(is.numeric(E), is.numeric(Y), !is.na(E), is.null(dim(E)), is.null(dim(Y)), stats::var(E) > 0,
            nrow(M) > 1, length(E)==ncol(M), length(Y)==ncol(M), !is.null(rownames(M)), !is.null(colnames(M)),
            length(unique(Y)) >= 3 || fam == "binomial")
  if (check.names){
    stopifnot(names(E)==colnames(M), colnames(M)==names(Y))
    if (is.null(names(E)) || is.null(names(Y))){
      warning("E or Y has no names, so its sample order could not be checked.", call. = FALSE)
    }
  }

  if (!is.null(covariates)){
    # cbind() would recycle a short vector and turn a factor into its integer codes
    stopifnot(NROW(covariates) == length(E), !is.null(dim(covariates)) || is.numeric(covariates) || is.logical(covariates))
    # these names would mask variables in the model formulas
    if (any(colnames(covariates) %in% c("E", "Y", "m.v"))) stop("Covariates cannot be named 'E', 'Y', or 'm.v'.", call. = FALSE)
    cvrt.nms <- if (is.null(dim(covariates))) names(covariates) else rownames(covariates)
    # names of 1:n are automatic, so don't identify samples
    if (check.names && !is.null(cvrt.nms) && !all(cvrt.nms == seq_along(E)) && !all(cvrt.nms == colnames(M))){
      stop("Sample names of covariates do not match colnames(M).", call. = FALSE)
    }
  }
  
  # ok if covariates is NULL
  my.covar <- cbind(E=E, covariates=covariates)
  
  # test EY; return ey.sign & weak assoc warning
  if (fam == "gaussian"){
    fm.ey <- stats::lm(Y ~ ., data=data.frame(Y, my.covar))
  } else {
    fm.ey <- stats::glm(Y ~ ., data=data.frame(Y, my.covar), family=fam)
  }
  # columns 3 & 4 are the statistic and its p-value, whose names depend on the family (t or z)
  coef.ey <- summary(fm.ey)$coefficients
  tt.ey <- c(EY.t=coef.ey["E", 3], EY.p=coef.ey["E", 4])
  
  if (tt.ey["EY.p"] > 0.05 && verbose){
    message("E and Y are not associated at p<0.05 (p=", signif(tt.ey["EY.p"], digits = 2),
            "), so mediation may not be meaningful.")
  }
  ey.sign <- sign(tt.ey["EY.t"])
  
  tt <- matrix(NA, nrow=nrow(M), ncol=4, dimnames=list(rownames(M), c("EM.t", "EM.p", "MY.t", "MY.p")))
  for (rr in 1:nrow(M)){
    m.v <- M[rr,]
    fm.em <- stats::lm(m.v ~ ., data = data.frame(my.covar))
    tt[rr, c("EM.t", "EM.p")] <- summary(fm.em)$coefficients["E", c("t value", "Pr(>|t|)")]
    # model Y with the same family as for E-->Y
    if (fam == "gaussian"){
      fm.my <- stats::lm(Y ~ m.v + ., data = data.frame(my.covar))
    } else {
      fm.my <- stats::glm(Y ~ m.v + ., data = data.frame(my.covar), family = fam)
    }
    coef.my <- summary(fm.my)$coefficients
    # m.v is dropped if it's constant or collinear with E & covariates; columns 3 & 4 are the statistic (t or z) and its p-value
    if ("m.v" %in% rownames(coef.my)) tt[rr, c("MY.t", "MY.p")] <- coef.my["m.v", 3:4]
  }
  not.est <- rownames(M)[is.na(tt[, "MY.p"])]
  if (length(not.est) > 0){
    stop("M-->Y can't be estimated for ", length(not.est), " feature(s), e.g. because they are constant: ",
         paste(not.est[1:min(5, length(not.est))], collapse = ", "), call. = FALSE)
  }
  
  ret <- screendmt(tab=tt, sgn.equal = ey.sign == 1, reorder.rows = FALSE, p.adj.rate = p.adj.rate, keep.input = TRUE, prefix = "EMY")

  if (reorder.rows) ret <- ret[order(ret[[paste0("EMY.", p.adj.rate)]], ret$EMY.p),]
  return(ret)
}