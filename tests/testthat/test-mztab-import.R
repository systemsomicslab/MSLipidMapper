test_that("MS-DIAL 5 ontology names are normalised to pathway class names", {
  expect_identical(
    .normalize_msdial_ontology(c("Cer-NS", "HexCer-NDS", "EtherPE_P", "EtherPE_O", "SM+O", " PC ")),
    c("Cer_NS", "HexCer_NDS", "EtherPE", "EtherPE", "SM", "PC")
  )
})

test_that("rgoslin names are mapped to MS-DIAL classes", {
  skip_if_not_installed("rgoslin")
  nm <- c("PC O-32:1", "PE P-18:0/20:4", "TG O-50:1", "SE 27:1/18:2", "Cer 18:1;O2/16:0",
          "Cer 18:0;O2/22:0", "Cer 18:1;O2/16:0;2OH", "Cer 18:0;O3/24:0", "PC 34:1", NA)
  expect_identical(
    .goslin_msdial_class(nm),
    c("EtherPC", "EtherPE", "EtherTG", "CE", "Cer_NS", "Cer_NDS", "Cer_AS", "Cer_NP", "PC", NA)
  )
})

mztab_lines <- function(ontology_col = "opt_global_ontology") {
  c(
    "MTD\tmzTab-version\t2.1.0-M",
    paste0("MTD\tassay[", 1:3, "]\tS", 1:3),
    paste0("MTD\tassay[", 1:3, "]-sample_ref\tsample[", 1:3, "]"),
    paste0("MTD\tsample[", 1:3, "]-custom[1]\t[,,diet, ", c("Blank", "HFD", "Chow"), "]"),
    "MTD\tstudy_variable_group[1]\t[,,category,]",
    "MTD\tstudy_variable_group[1]-study_variable_refs\tstudy_variable[1]|study_variable[2]",
    "MTD\tstudy_variable_group[2]\t[,,genotype,]",
    "MTD\tstudy_variable_group[2]-study_variable_refs\tstudy_variable[3]|study_variable[4]|study_variable[5]",
    "MTD\tstudy_variable[1]\tBlank", "MTD\tstudy_variable[1]-assay_refs\tassay[1]",
    "MTD\tstudy_variable[2]\tMouse", "MTD\tstudy_variable[2]-assay_refs\tassay[2]|assay[3]",
    "MTD\tstudy_variable[3]\tBlank", "MTD\tstudy_variable[3]-assay_refs\tassay[1]",
    "MTD\tstudy_variable[4]\tKO", "MTD\tstudy_variable[4]-assay_refs\tassay[2]",
    "MTD\tstudy_variable[5]\tWT", "MTD\tstudy_variable[5]-assay_refs\tassay[3]",
    paste("SMH", "SML_ID", "chemical_name", "adduct_ions", "abundance_assay[1]",
          "abundance_assay[2]", "abundance_assay[3]", ontology_col, sep = "\t"),
    "SML\t1\tPC 34:1\t[M+H]1+\t1\t2\t3\tPC",
    "SML\t2\tPE O-36:2\t[M+H]1+\t4\t5\t6\tEtherPE_O",
    "SML\t3\tCer 18:1;O2/16:0\t[M+H]1+\t7\t8\t9\tCer-NS"
  )
}

test_that("overlapping study variables give one column per factor and samples once", {
  path <- tempfile(fileext = ".mztab")
  writeLines(mztab_lines(), path)
  se <- mztab_se_to_lipidomics_se(mztab_to_se(path, verbose = FALSE))
  cd <- as.data.frame(SummarizedExperiment::colData(se))

  expect_identical(ncol(se), 3L)
  expect_identical(cd$sample_id, c("S1", "S2", "S3"))
  expect_identical(cd$category, c("Blank", "Mouse", "Mouse"))
  expect_identical(cd$genotype, c("Blank", "KO", "WT"))
  expect_identical(cd$diet, c("Blank", "HFD", "Chow"))
  expect_identical(cd$class, cd$genotype)
  expect_true(all(cd$class_source == "genotype"))
  # lower-case opt_global_ontology is used and normalised
  expect_identical(SummarizedExperiment::rowData(se)$subclass, c("PC", "EtherPE", "Cer_NS"))
})

test_that("repeated lipid names are lettered A, B, ... instead of .1, .2", {
  expect_identical(.mslm_unique_feature_names(c("PC 34:1", "PE 36:2", "PC 34:1", "PC 34:1")),
                   c("PC 34:1 A", "PE 36:2", "PC 34:1 B", "PC 34:1 C"))
  expect_identical(.mslm_letter_suffix(c(1L, 26L, 27L, 28L)), c("A", "Z", "AA", "AB"))
  # a lettered name never collides with an existing one
  x <- .mslm_unique_feature_names(c("PC 34:1", "PC 34:1", "PC 34:1 A"))
  expect_false(anyDuplicated(x) > 0)
})
