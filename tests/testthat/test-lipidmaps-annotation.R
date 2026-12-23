test_that("LIPID MAPS sub classes are converted to pathway classes", {
  skip_if_not_installed("rgoslin")
  q <- c("PC 34:1", "PC O-32:1", "PC P-34:1", "PE P-18:0/20:4", "LPC O-16:0",
         "Cer 18:1;O2/16:0", "Cer 18:0;O2/24:0", "Cer 18:1;O2/16:0;2OH",
         "Cer 18:0;O3/24:1", "SE 27:1/18:2", "Not a lipid")
  a <- lipidmaps_annotate_lipids(q)
  expect_identical(a$pathway_class, c("PC", "EtherPC", "EtherPC", "EtherPE", "EtherLPC",
                                      "Cer_NS", "Cer_NDS", "Cer_AS", "Cer_NP", "CE", NA))
  expect_identical(a$lipidmaps_class[2], "GP0102|GP0103")
  expect_identical(a$lipidmaps_match[11], "none")
})

test_that("InChIKeys take priority over names", {
  ix <- .mslm_lipidmaps_index()
  skip_if(is.null(ix))
  pc <- ix[ix$sub_class_code %in% "GP0101" & !is.na(ix$inchikey), ][1, ]
  a <- lipidmaps_annotate_lipids("PE 34:1", inchikeys = paste0("InChIKey=", pc$inchikey))
  expect_identical(a$lipidmaps_match, "inchikey")
  expect_identical(a$pathway_class, "PC")
  expect_match(a$lipidmaps_id, pc$lm_id, fixed = TRUE)
})

test_that("MS-DIAL name spellings are normalised for Goslin", {
  expect_identical(.mslm_goslin_clean_name(c("SPLASH Cer 18:1;2O/16:0(d9)", "Cer 18:1;2O/24:0;(2OH)")),
                   c("Cer 18:1;O2/16:0", "Cer 18:1;O2/24:0;2OH"))
})

test_that("pathway classes have LIPID MAPS codes for the map nodes", {
  expect_identical(lipidmaps_codes_for_pathway_class(c("PC", "EtherPC", "Cer_NS", "Cer_AP", "Cer_EOS")),
                   c("GP0101", "GP0102|GP0103|GP0104|GP0108", "SP0201", "SP0203", ""))
})

test_that("bundled pathway maps carry LIPID MAPS IDs on lipid nodes", {
  dir <- .mslm_example_dir()
  skip_if(!nzchar(dir))
  j <- jsonlite::fromJSON(file.path(dir, "global.cyjs"), simplifyVector = FALSE)
  ids <- vapply(j$elements$nodes, function(n) {
    d <- n$data
    if (identical(d$label %||% d$name, "EtherPC")) d$LipidMAPS_ID %||% "" else NA_character_
  }, character(1))
  expect_true("GP0102|GP0103|GP0104|GP0108" %in% ids)
})
