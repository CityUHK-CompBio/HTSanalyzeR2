test_that("calcGSEA uses Phipson-Smyth (+1) pseudocount and >= tie handling", {
  genes <- paste0("g", 1:6)
  geneList <- setNames(rep(0, 6), genes)
  gscs <- list(example = list(gs1 = genes[1:2], gs2 = genes[3:4]))

  set.seed(1)
  res <- suppressMessages(
    HTSanalyzeR2:::calcGSEA(
      gscs, geneList,
      exponent = 1, nPermutations = 10, minGeneSetSize = 2,
      pAdjustMethod = "BH", verbose = FALSE
    )
  )$example

  ## All-zero signal gives all ties; +1 pseudocount with >= yields p == 1.0 (never 0.0).
  expect_true(all(res$Pvalue >= 1 / (10 + 1)))
  expect_equal(res$Pvalue, c(1, 1))
  expect_equal(res$Adjusted.Pvalue, c(1, 1))
})

test_that("calcGScoreCPP guards nh == 0, nh >= N, and nr == 0", {
  expect_equal(HTSanalyzeR2:::calcGScoreCPP(c(0L, 0L, 0L), c(1, 0, -1), 1), 0)
  expect_equal(HTSanalyzeR2:::calcGScoreCPP(c(1L, 1L, 1L), c(1, 0, -1), 1), 0)
  ## Hit only at value 0 => nr == 0 previously returned stale prefix -0.5 via 0/0 = NaN.
  expect_equal(HTSanalyzeR2:::calcGScoreCPP(c(0L, 1L, 0L), c(1, 0, -1), 1), 0)
  expect_equal(HTSanalyzeR2:::calcGScoreCPP(c(0L, 1L, 0L), c(1, NA_real_, -1), 1), 0)
})

test_that("analyzeGeneSetCollections uses strict < pValueCutoff for Sig.adj.pvals.in.both", {
  genes <- paste0("g", 1:20)
  geneList <- setNames(seq(20, 1), genes)
  hits <- genes[1:5]
  gscs <- list(example = list(gs1 = genes[1:6], gs2 = genes[10:15]))

  testthat::local_mocked_bindings(
    calcHyperGeo = function(...) {
      list(example = data.frame(
        Pvalue = c(0.01, 0.2),
        Adjusted.Pvalue = c(0.01, 0.2),
        row.names = c("gs1", "gs2")
      ))
    },
    calcGSEA = function(...) {
      list(example = data.frame(
        Observed.score = c(0.5, -0.2),
        Pvalue = c(0.05, 0.2),
        Adjusted.Pvalue = c(0.05, 0.2),
        Leading.Edge = c("g1", "g10"),
        row.names = c("gs1", "gs2")
      ))
    },
    .package = "HTSanalyzeR2"
  )

  out <- analyzeGeneSetCollections(
    gscs, geneList, hits,
    pValueCutoff = 0.05, nPermutations = 10, minGeneSetSize = 5,
    doGSOA = TRUE, doGSEA = TRUE, verbose = FALSE
  )
  ## Adjusted.Pvalue == 0.05 must be excluded to match summary["GSEA"] (< cutoff).
  expect_equal(nrow(out$Sig.adj.pvals.in.both$example), 0L)
})

test_that("duplicateRemover fc.avg rejects zero fold changes and preserves signed convention", {
  expect_error(
    duplicateRemover(setNames(c(0, 2), c("a", "a")), "fc.avg"),
    "zero fold changes"
  )
  expect_equal(
    unname(duplicateRemover(setNames(c(-2, -4), c("b", "b")), "fc.avg")["b"]),
    -1 / mean(c(0.5, 0.25))
  )
})
