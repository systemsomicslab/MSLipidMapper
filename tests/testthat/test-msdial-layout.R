test_that("MS-DIAL metadata identifies variable annotation widths and summary columns", {
  path <- tempfile(fileext = ".csv")
  for (n in c(7L, 35L, 40L, 100L)) {
    x <- matrix("", 7, n + 4)
    x[1:5, n] <- c("Batch ID", "File type", "Extra", "Class", "Injection order")
    x[6, 1:n] <- c("Alignment ID", "Average Rt(min)", "Average Mz", "Metabolite name",
                    "Adduct type", paste0("Extra", seq_len(n - 5)))
    x[7, 1:n] <- c(1, 2, 3, "PC", "M", rep("text", n - 5))
    x[, n + 1:4] <- rbind(c(1, 1, "Average", "Stdev"), c("Sample", "QC", NA, NA),
                          rep("x", 4), c("A", "QC", NA, NA), c(1, 2, NA, NA),
                          c("001", "002", "A", "A"), c(42, 12, 27, 15))
    if (n == 35L) x <- x[, seq_len(n + 2)]
    write.table(x, path, sep = ",", row.names = FALSE, col.names = FALSE)
    chk <- .check_msdial_csv(path)
    expect_true(chk$ok)
    expect_equal(chk$layout$annotation_cols, seq_len(n))
    se <- load_lipidomics_se(path)
    expect_equal(colnames(se), c("001", "002"))
    expect_equal(se$class, c("A", "QC"))
    expect_equal(as.numeric(SummarizedExperiment::assay(se)), c(42, 12))
  }
  expect_error(load_lipidomics_se(path, 1:35), "conflicts")
  x[2, n - 1] <- "File type"
  write.table(x, path, sep = ",", row.names = FALSE, col.names = FALSE)
  expect_false(.check_msdial_csv(path)$ok)
  expect_error(load_lipidomics_se(path), "boundary")
})
