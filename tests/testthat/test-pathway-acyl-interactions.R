test_that("chain interactions compare within-sample contrasts in both directions", {
  common <- c(-2, 1, 0, 10, 13, 12)
  with_chain <- common + c(0, 1, -1, 5, 6, 4)
  without_chain <- common + c(0, 0, 0, -15, -15, -15)
  se <- SummarizedExperiment::SummarizedExperiment(
    assays = list(log2 = rbind(with_chain, without_chain, c(NA, common[-1]))),
    rowData = S4Vectors::DataFrame(
      subclass = rep("Cer_NS", 3), acyl_chains = I(as.list(c("18:0", "20:0", "18:0")))))
  result <- .scan_acyl_interactions(se, list(iA = 1:3, iB = 4:6), "log2")
  expect_setequal(result$Acyl, c("18:0", "20:0"))
  expect_true(all(result$Opposite))
  expect_equal(result$Interaction[match(c("18:0", "20:0"), result$Acyl)], c(20, -20))
  expect_equal(result$With_n, c(1L, 1L))
  expect_equal(result$Without_n, c(1L, 1L))
  expect_true(all(result$FDR < 0.05))
})
