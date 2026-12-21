test_that("correct significances", {
  # significances
  hmr <- dmt(tab=tab.tmp)
  expect_equal(hmr["r10", grep("p$", colnames(hmr))], 0.5*max(tab.tmp["r10", c(2, 4)]))
  # r3 is inconsistent
  expect_equal(hmr["r3", grep("p$", colnames(hmr))], 1)
  
  hmr2 <- dmt(tab=tab.tmp, prefix = "hmr", keep.input = TRUE)
  expect_equal(hmr2["r10", grep("p$", colnames(hmr2))], 0.5*max(tab.tmp["r10", c(2, 4)]))
  # r3 is inconsistent
  expect_equal(hmr2["r3", grep("p$", colnames(hmr2))], 1)
  expect_equal(grep("hmr", colnames(hmr2)), 1:3)
  
  hmby <- dmt(tab=tab.tmp, fdr.method = "BY")
  expect_true(all(hmby$FDR >= hmr$FDR))
  
  expect_warning(hmr2 <- dmt(tab=tab.tmp, prod.sgn = -1))
  expect_true(all(hmr2[hmr$p == 1, "p"] < 1))
  
  # one row only
  expect_silent(dmt1 <- dmt(tab=tab.tmp[1,], keep.input = TRUE))
  expect_equal(nrow(dmt1), 1)
  expect_silent(dmt2 <- dmt(tab=as.matrix(tab.tmp[1,]), keep.input = TRUE))
  expect_equal(nrow(dmt2), 1)
  expect_equal(ncol(dmt2), 7)
  
  # keep.input with clashing column names
  tab2.tmp <- tab.tmp |> dplyr::rename(p = p1)
  expect_error(dmt(tab2.tmp, fdr.method = "BY", keep.input=TRUE))
  
  # invalid input
  expect_error(tab.tmp |> dplyr::mutate(stat1 = as.character(stat1)) |>
                 dmt())
  expect_error(tab.tmp |> dmt(cols=2:5))
  expect_error(tab.tmp |> dmt(cols=colnames(tab.tmp)[-1]))
  expect_error(dmt(mtrx.tmp, keep.input = TRUE))
  
  tab.na <- tab.tmp
  tab.na[1,1] <- NA
  expect_error(tab.na |> dmt())
  
  # only matrices can have NULL row names
  tab2 <- tab.tmp |> as.matrix()
  rownames(tab2) <- NULL
  expect_error(tab2 |> dmt(reorder.rows = TRUE))
})

test_that("correct significances with > two statistics", {
  columns <- c("stat1", "p1", "stat2", "p2", "stat3", "p3", "stat4", "p4")
  # test input
  expect_lte(mean(mock_data[, 2] < 0.05), 0.1)
  
  mock.res <- dmt(tab=mock_data, cols = columns, prefix = "test", keep.input = TRUE)
  expect_equal(colnames(mock.res)[4], "stat1")
  expect_gte(mean(mock.res$test.p == 1), 0.4)
  expect_lte(mean(mock.res$test.p < 0.05), 0.1)
})
test_that("statistics of zero have no direction", {
  tab <- data.frame(stat1 = c(0, 0, 1, 1), p1 = 0.01, stat2 = c(0, 2, 2, -2), p2 = 0.02, row.names = paste0("g", 1:4))
  expect_equal(dmt(tab, sgn.equal = TRUE)$p, c(1, 1, 0.01, 1))
  expect_equal(dmt(tab, sgn.equal = FALSE)$p, c(1, 1, 1, 0.01))
})

test_that("reorder.rows works with prefix, keep.input, and one row", {
  p.exp <- dmt(tab.tmp)$p
  for (keep in c(FALSE, TRUE)) {
    for (pre in list(NULL, "x")) {
      res <- dmt(tab.tmp, reorder.rows = TRUE, keep.input = keep, prefix = pre)
      p.nm <- paste(c(pre, "p"), collapse = ".")
      expect_equal(res[[p.nm]], sort(p.exp))
      expect_equal(res[rownames(tab.tmp), p.nm], p.exp)
    }
  }
  res1 <- dmt(tab.tmp[1, ], reorder.rows = TRUE)
  expect_equal(res1, dmt(tab.tmp[1, ]))
})

test_that("only cols need to be complete", {
  tab.ann <- data.frame(tab.tmp, ann = NA)
  expect_equal(dmt(tab.ann, cols = 1:4), dmt(tab.tmp))
  expect_equal(screendmt(tab.ann, cols = 1:4), screendmt(tab.tmp))
})

test_that("keep.input checks clashing names when cols are names", {
  tab2.tmp <- tab.tmp |> dplyr::rename(p = p1)
  expect_error(dmt(tab2.tmp, cols = colnames(tab2.tmp), keep.input = TRUE), "chisq")
  expect_error(screendmt(tab2.tmp, cols = colnames(tab2.tmp), keep.input = TRUE), "chisq")
})

test_that("cols must be given unless tab has four columns", {
  tab5 <- data.frame(tab.tmp, AveExpr = 5)
  expect_error(dmt(tab5), "specify 'cols'")
  expect_error(screendmt(tab5), "specify 'cols'")
  expect_equal(dmt(tab5, cols = 1:4), dmt(tab.tmp))
  expect_equal(screendmt(tab5, cols = 1:4), screendmt(tab.tmp))
  # tables of three studies too
  expect_error(screendmt(mock_data[, 1:6]), "specify 'cols'")
  expect_equal(dmt(tab.tmp), dmt(tab.tmp, cols = 1:4))
})

test_that("sgn.equal = FALSE is rejected for more than two studies", {
  expect_error(dmt(mock_data, cols = 1:6, sgn.equal = FALSE), "two studies")
  expect_error(screendmt(mock_data, cols = 1:6, sgn.equal = FALSE), "two studies")
  expect_no_error(dmt(tab.tmp, sgn.equal = FALSE))
})
