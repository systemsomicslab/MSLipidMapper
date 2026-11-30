test_that("acyl ranking compares coverage and shares class tests across pathways", {
  se <- SummarizedExperiment::SummarizedExperiment(
    assays = list(abundance = rbind(c(1, 1, 5, 5), c(1, 1, 1, 1), rep(NA_real_, 4))),
    rowData = S4Vectors::DataFrame(
      subclass = c("PC", "PE", "PS"),
      acyl_chains = I(list(c("18:0", "18:0"), "22:6", character()))))
  pathways <- list(
    large = list(name = "Large", classes = c("PC", "PC", "PE", "PS")),
    small = list(name = "Small", classes = "PC"))
  calls <- 0L
  test_p <- function(a, b) {
    calls <<- calls + 1L
    change <- mean(b) - mean(a)
    list(p = if (is.na(change)) NA_real_ else if (change > 0) 0.001 else 1, lfc = change)
  }
  result <- .rank_acyl_pathways(se, pathways, 0.5, 0.05, "sum", test_p, 1:2, 3:4)
  expect_equal(result$coverage$Mapped, c(3L, 1L))
  expect_equal(calls, 6L)
  large <- result$ranked[result$pathway_ids == "large", ]
  expect_equal(large$Subset, c("All chains", "18:0 or 22:6"))
  expect_equal(large$Significant, c(1L, 1L))
  expect_equal(large$Testable, c(2L, 2L))
  expect_equal(large$`Retention (%)`, c(100, 200 / 3))
  expect_equal(large$`Significant (%)`, rep(100 / 3, 2))
  expect_equal(result$pathway_ids[[1]], "small")
  expect_equal(result$ranked$`Significant (%)`[[1]], 100)
  large_baseline <- which(result$pathway_ids == "large" & result$ranked$Subset == "All chains")
  expect_true(is.na(result$overlays[[large_baseline]]$CLASS__PS$p))
  expect_gt(result$overlays[[large_baseline]]$CLASS__PC$p, 0.001)
  recommended <- .recommended_acyl_rows(result)
  expect_setequal(result$pathway_ids[recommended], c("large", "small"))
  expect_true(all(lengths(result$chains[recommended]) > 0))
  expect_true(all(vapply(result$significant_classes[recommended], identical, logical(1), "PC")))

  SummarizedExperiment::rowData(se)$acyl_chains <- NULL
  baseline <- .rank_acyl_pathways(se, pathways, 1, 0.05, "sum", test_p, 1:2, 3:4)
  expect_false(baseline$has_codes)
  expect_true(all(baseline$ranked$Subset == "All chains"))
  expect_length(.recommended_acyl_rows(baseline), 0L)
})

test_that("a subset can swap significant classes without changing their count", {
  se <- SummarizedExperiment::SummarizedExperiment(
    assays = list(abundance = rbind(c(1, 1, 5, 5), c(8, 8, 4, 4),
                                  c(1, 1, 1, 1), c(1, 1, 5, 5))),
    rowData = S4Vectors::DataFrame(
      subclass = c("PC", "PC", "PE", "PE"),
      acyl_chains = I(as.list(c("16:0", "18:0", "16:0", "18:0")))))
  result <- .rank_acyl_pathways(
    se, list(test = list(name = "Test", classes = c("PC", "PE"))),
    1, 0.05, "sum", function(a, b) {
      change <- mean(b) - mean(a)
      list(p = if (change > 0) 0.001 else 1, lfc = change)
    }, 1:2, 3:4)
  row <- which(result$ranked$Subset == "16:0")
  expect_equal(result$ranked$`Change (pp)`[row], 0)
  expect_equal(result$ranked$Gained[row] + result$ranked$Lost[row], 2L)
  expect_equal(result$gained_classes[[row]], "PC")
  expect_equal(result$lost_classes[[row]], "PE")
})
