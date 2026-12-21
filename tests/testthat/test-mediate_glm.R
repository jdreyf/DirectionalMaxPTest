test_that("mediate_glm runs without errors on basic data", {
  result <- mediate_glm(E = E, M = M, Y = Y, reorder.rows = FALSE)
  expect_s3_class(result, "data.frame")
})

test_that("mediate_glm without covariates", {
  result <- mediate_glm(E = E, M = M, Y = Y)
  expected_cols <- c("EMY.chisq", "EMY.p", "EMY.FDR", "EM.t", "EM.p", "MY.t", "MY.p")
  expect_true(all(expected_cols %in% colnames(result)))
  expect_lte(result["G1", "EMY.p"], 0.1)
  
  em.fm1 <- stats::lm(M[1,] ~ E)
  expect_equal(result[1, "EM.t"], summary(em.fm1)$coefficients["E", "t value"])
  my.fm2 <- stats::lm(Y ~ M[2,] + E)
  expect_equal(result[2, "MY.t"], summary(my.fm2)$coefficients[2, "t value"])
})

test_that("mediate_glm handles covariates", {
  covariate <- rnorm(length(E))
  result <- mediate_glm(E = E, M = M, Y = Y, covariates = covariate, reorder.rows = FALSE)
  em.fm1 <- stats::lm(M[1,] ~ E + covariate)
  expect_equal(result[1, "EM.t"], summary(em.fm1)$coefficients["E", "t value"])
  my.fm2 <- stats::lm(Y ~ M[2,] + E + covariate)
  expect_equal(result[2, "MY.t"], summary(my.fm2)$coefficients[2, "t value"])
  
  covariates_matrix <- matrix(rnorm(2 * length(E)), ncol = 2)
  result2 <- mediate_glm(E = E, M = M, Y = Y, covariates = covariates_matrix, reorder.rows = FALSE)
  em.fm1 <- stats::lm(M[1,] ~ E + covariates_matrix)
  expect_equal(result2[1, "EM.t"], summary(em.fm1)$coefficients["E", "t value"])
  my.fm2 <- stats::lm(Y ~ M[2,] + E + covariates_matrix)
  expect_equal(result2[2, "MY.t"], summary(my.fm2)$coefficients[2, "t value"])
  
  res3 <- mediate_glm(E = E, M = M, Y = Y, covariates = cvrts.mod, reorder.rows = FALSE)
  em.fm1 <- stats::lm(M[1,] ~ 1 + E + x1 + lvllow + lvlmed, data=as.data.frame(cvrts.mod))
  expect_equal(res3[1, "EM.t"], summary(em.fm1)$coefficients["E", "t value"])
  my.fm2 <- stats::lm(Y ~ M[2,] + E + x1 + lvllow + lvlmed, data=as.data.frame(cvrts.mod))
  expect_equal(res3[2, "MY.t"], summary(my.fm2)$coefficients[2, "t value"])
})

test_that("mediate_glm handles weak EY association warning", {
  set.seed(0)
  E <- rnorm(100)
  M1 <- 0.5 * E + rnorm(100)
  M2 <- 0.5 * E + rnorm(100)
  M <- rbind(M1,M2)
  colnames(M) <- paste0("M", 1:ncol(M))
  rownames(M) <- paste0("Sample", 1:nrow(M))
  Y <- rnorm(100) # No association with E
  expect_message(mediate_glm(E = E, M = M, Y = Y))
})

test_that("mediate_glm handles NAs in Y", {
  Y2 <- Y
  Y2[1] <- NA
  expect_no_error(mediate_glm(E = E, M = M, Y = Y2))
})

test_that("mediate_glm handles invalid input", {
  E2 <- E
  E2[1] <- NA
  expect_error(mediate_glm(E = E2, M = M, Y = Y))
  
  expect_error(mediate_glm(E = E, M = matrix(NA, nrow=0, ncol=100), Y = Y))
  
  expect_error(mediate_glm(E = E[1:99], M = M, Y = Y))
  expect_error(mediate_glm(E = E, M = M, Y = Y[1:99]))
  
  expect_error(mediate_glm(E = as.character(E), M = M, Y = Y))
  expect_error(mediate_glm(E = E, M = M, Y = as.character(Y)))
  
  E2 <- rep(1,100)
  expect_error(mediate_glm(E = E2, M = M, Y = Y))
})

test_that("mediate_glm rejects covariates that would be used wrongly", {
  x <- cvrts.df$x1
  # names that mask variables in the model formulas
  for (nm in c("E", "Y", "m.v")) {
    cvrt <- matrix(x, ncol = 1, dimnames = list(NULL, nm))
    expect_error(mediate_glm(E = E, M = M, Y = Y, covariates = cvrt), "named")
  }
  # factor vector would become integer codes
  expect_error(mediate_glm(E = E, M = M, Y = Y, covariates = factor(cvrts.df$lvl)), "is.numeric")
  # short vector would be recycled
  expect_error(mediate_glm(E = E, M = M, Y = Y, covariates = x[1:50]), "NROW")
  # misordered samples
  cvrt <- data.frame(x = x, row.names = names(E))
  cvrt.rev <- cvrt[length(E):1, , drop = FALSE]
  expect_error(mediate_glm(E = E, M = M, Y = Y, covariates = cvrt.rev), "Sample names")
  expect_error(mediate_glm(E = E, M = M, Y = Y, covariates = setNames(x, rev(names(E)))), "Sample names")
  expect_no_error(mediate_glm(E = E, M = M, Y = Y, covariates = cvrt.rev, check.names = FALSE))
  # named & unnamed covariates agree
  res <- mediate_glm(E = E, M = M, Y = Y, covariates = x)
  expect_equal(mediate_glm(E = E, M = M, Y = Y, covariates = cvrt), res)
  expect_equal(mediate_glm(E = E, M = M, Y = Y, covariates = data.frame(x = x)), res)
})

test_that("mediate_glm warns if sample order can't be checked", {
  expect_warning(mediate_glm(E = E, M = M, Y = unname(Y)), "no names")
  expect_warning(mediate_glm(E = unname(E), M = M, Y = Y), "no names")
  expect_no_warning(mediate_glm(E = unname(E), M = M, Y = unname(Y), check.names = FALSE))
})

test_that("mediate_glm reorders rows by FWER", {
  res <- mediate_glm(E = E, M = M, Y = Y, p.adj.rate = "FWER")
  expect_false(is.unsorted(res$EMY.FWER))
  expect_equal(res[rownames(M), ], mediate_glm(E = E, M = M, Y = Y, p.adj.rate = "FWER", reorder.rows = FALSE))
})

test_that("mediate_glm names features that can't be estimated", {
  M2 <- rbind(M, G3 = 1)
  expect_error(mediate_glm(E = E, M = M2, Y = Y), "G3")
})

test_that("mediate_glm allows families whose dispersion is estimated", {
  Y2 <- round(exp(Y))
  expect_no_error(res <- mediate_glm(E = E, M = M, Y = Y2, fam = "quasipoisson", verbose = FALSE, reorder.rows = FALSE))
  fm <- stats::glm(Y2 ~ M[2, ] + E, family = "quasipoisson")
  expect_equal(res["G2", "MY.p"], summary(fm)$coefficients[2, "Pr(>|t|)"])
})

test_that("mediate_glm models M-->Y with the requested family", {
  set.seed(1)
  Yb <- stats::rbinom(length(E), size = 1, prob = stats::plogis(M[1, ] + 0.5*E))
  names(Yb) <- names(E)
  res <- mediate_glm(E = E, M = M, Y = Yb, fam = "binomial", reorder.rows = FALSE, verbose = FALSE)
  for (ff in rownames(M)) {
    coef.b <- summary(stats::glm(Yb ~ M[ff, ] + E, family = "binomial"))$coefficients
    expect_equal(res[ff, "MY.t"], coef.b[2, "z value"])
    expect_equal(res[ff, "MY.p"], coef.b[2, "Pr(>|z|)"])
  }
  # gaussian is still lm
  res.g <- mediate_glm(E = E, M = M, Y = Y, reorder.rows = FALSE)
  expect_equal(res.g["G1", "MY.p"], summary(stats::lm(Y ~ M[1, ] + E))$coefficients[2, "Pr(>|t|)"])
})
