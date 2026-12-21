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

test_that("screens on second-largest p-value", {
  # reference implementation: count rows whose screening p-value is at most each row's selection p-value
  ref_fdr <- function(tab) {
    pv <- as.matrix(tab[, seq(2, ncol(tab), by = 2)])
    filt <- apply(pv, 1, FUN = function(v) sort(v, decreasing = TRUE)[2])
    sel <- pmax(dmt(tab, cols = 1:ncol(tab))$p, filt)
    point <- vapply(sel, FUN = function(s) sum(filt <= s) * s / sum(sel <= s), FUN.VALUE = numeric(1))
    vapply(sel, FUN = function(s) min(point[sel >= s]), FUN.VALUE = numeric(1))
  }
  sim_tab <- function(mu) {
    z <- matrix(rnorm(length(mu), mean = mu), nrow = nrow(mu))
    tab <- do.call(cbind, lapply(1:ncol(mu), FUN = function(j) cbind(z[, j], 2*pnorm(-abs(z[, j])))))
    dimnames(tab) <- list(paste0("r", 1:nrow(tab)), paste0(c("stat", "p"), rep(1:ncol(mu), each = 2)))
    tab
  }
  set.seed(0)
  for (k in 2:4) {
    tab <- sim_tab(matrix(rep(c(3, 0), times = c(50, 150)), nrow = 200, ncol = k))
    expect_equal(screendmt(tab, cols = 1:ncol(tab))$FDR, ref_fdr(tab))
  }

  # each study has signal but no row has signal in both, so FDR < 0.05 should be rare
  mu <- matrix(0, nrow = 1000, ncol = 2)
  mu[1:200, 1] <- 4
  mu[201:400, 2] <- 4
  any.sig <- replicate(40, any(screendmt(sim_tab(mu))$FDR < 0.05))
  expect_lte(mean(any.sig), 0.2)
})

test_that("results stay with their rows when row names are integers", {
  # dplyr::arrange() renumbers integer row names, which data frames get from row.names = 1:n or from filtering
  set.seed(0)
  z <- matrix(rnorm(400, mean = 1), ncol = 2)
  tab <- data.frame(a.stat = z[, 1], a.p = 2*pnorm(-abs(z[, 1])), b.stat = z[, 2], b.p = 2*pnorm(-abs(z[, 2])))
  tabs <- list(automatic = tab, integer = data.frame(tab, row.names = 1:nrow(tab)), filtered = tab[tab$a.p < 0.5, ],
               reordered = tab[order(tab$a.p), ])
  for (tab.i in tabs) {
    tab.chr <- tab.i
    rownames(tab.chr) <- paste0("r", rownames(tab.i))
    p.exp <- ifelse(tab.i$a.stat * tab.i$b.stat > 0, pmax(tab.i$a.p, tab.i$b.p)/2, 1)
    for (adj in c("FDR", "FWER")) {
      res <- screendmt(tab.i, p.adj.rate = adj)
      expect_equal(res$p, p.exp)
      expect_equal(rownames(res), rownames(tab.i))
      expect_equal(res[[adj]], screendmt(tab.chr, p.adj.rate = adj)[[adj]])
      # reordered results keep their row names
      res.ro <- screendmt(tab.i, p.adj.rate = adj, reorder.rows = TRUE, keep.input = TRUE, prefix = "x")
      expect_equal(res.ro$a.p, tab.i[rownames(res.ro), "a.p"])
      expect_false(is.unsorted(res.ro[[paste0("x.", adj)]]))
    }
  }
})

test_that("names of input columns don't affect results", {
  for (adj in c("FDR", "FWER")) {
    res <- screendmt(tab.tmp, p.adj.rate = adj)
    for (nm in c("p", "chisq", "FDR", "FWER", "M", "tab", "p.cols", "row.ind", "filt.p", "sel.p", "rnk", "bh.point", "holm.point")) {
      for (col in c(2, 4)) {
        tab2 <- tab.tmp
        colnames(tab2)[col] <- nm
        expect_equal(screendmt(tab2, p.adj.rate = adj), res)
      }
    }
  }
})
