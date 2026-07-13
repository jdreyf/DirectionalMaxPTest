test_that("correct significances", {
  hmr <- dmt(tab=tab.tmp, reorder.rows = FALSE, fdr.method = "BH")
  hm2r <- screendmt(tab=tab.tmp, reorder.rows = FALSE, p.adj.rate = "FDR", keep.input = TRUE)
  hm2r.fwer <- screendmt(tab=tab.tmp, reorder.rows = FALSE, p.adj.rate = "FWER")
  expect_true(all(rownames(hm2r) == rownames(tab.tmp)))
  expect_equal(ncol(hm2r), 7)
  expect_true(all.equal(hm2r[, 1:2], hmr[, 1:2]))
  expect_true(all.equal(hm2r.fwer[, 1:2], hmr[, 1:2]))
  # r10 has lowest p & FDR
  expect_lt(hm2r[10, "FDR"], hmr[10, "FDR"])
  expect_true(all(hm2r$FDR <= hm2r.fwer$FWER))
  
  expect_error(screendmt(tab=tab.tmp[1,, drop=FALSE], reorder.rows = FALSE, fdr.method = "BH"))
  # keep.input with clashing column names
  tab2.tmp <- tab.tmp |> dplyr::rename(p = p1)
  expect_error(screendmt(tab2.tmp, fdr.method = "BY", keep.input=TRUE))
})

test_that("correct significances with > two statistics", {
  # significances
  columns <- c("stat1", "p1", "stat2", "p2", "stat3", "p3", "stat4", "p4")
  mock.res <- screendmt(tab=mock_data, cols = columns, prefix = "test", keep.input = TRUE)
  expect_lte(mean(mock.res$test.FDR < 0.1), 0.2)
  expect_equal(ncol(mock.res), 11)
})

