test_that("shared groups survive dataset changes and include both datasets", {
  make_se <- function(groups) {
    SummarizedExperiment::SummarizedExperiment(
      assays = list(abundance = matrix(1, nrow = 1, ncol = length(groups))),
      colData = S4Vectors::DataFrame(class = groups)
    )
  }
  lipid <- shiny::reactiveVal(make_se(c("Control", "Treatment")))
  gene <- shiny::reactiveVal(NULL)
  shiny::testServer(mod_feature_generic_server,
    args = list(se_lipid = lipid, se_tx = gene), {
      session$flushReact()
      expect_equal(rv$pal_tbl$group, c("Control", "Treatment"))
      apply_live(list(dataset = "gene"))
      session$flushReact()
      expect_equal(rv$pal_tbl$group, c("Control", "Treatment"))
      open_adv(scope = "common")
      expect_equal(rv$pal_tbl$group, c("Control", "Treatment"))
      gene(make_se(c("Control", "Gene only")))
      session$flushReact()
      expect_equal(rv$pal_tbl$group, c("Control", "Treatment", "Gene only"))
      lipid(NULL)
      session$flushReact()
      expect_equal(rv$pal_tbl$group, c("Control", "Gene only"))
    })
})
