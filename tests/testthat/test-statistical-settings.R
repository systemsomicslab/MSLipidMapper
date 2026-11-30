test_that("manual pair selectors add rows and preserve edited values", {
  se <- SummarizedExperiment::SummarizedExperiment(
    assays = list(abundance = matrix(1, 1, 3)),
    colData = S4Vectors::DataFrame(class = c("A", "B", "C")))
  shiny::testServer(mod_feature_generic_server,
    args = list(se_lipid = shiny::reactive(se)), {
      session$flushReact()
      open_adv(scope = "figure", panel = "net")
      session$setInputs(adv_comp_mode = "manual", adv_pair_add = 1)
      expect_equal(nrow(manual_pairs_draft()), 1L)
      expect_true(grepl("adv_pair_a_1", output$adv_pair_list$html, fixed = TRUE))
      session$setInputs(adv_pair_a_1 = "A", adv_pair_b_1 = "C")
      session$setInputs(adv_pair_add = 2)
      expect_equal(nrow(manual_pairs_draft()), 2L)
      expect_equal(manual_pairs_draft()$group2[1], "C")
      session$setInputs(adv_pair_a_2 = "B", adv_pair_b_2 = "C")
      session$setInputs(adv_pair_remove = "1")
      expect_equal(rownames(manual_pairs_draft()), "2")
      expect_equal(manual_pairs_draft()$group1, "B")
      session$setInputs(adv_pathway_plot_type = "bar",
        adv_plot_font_size = 12, adv_strip_font_size = 12, adv_apply = 1)
      expect_equal(panel_settings("net")$manual_pairs$group1, "B")
      expect_equal(panel_settings("net")$manual_pairs$group2, "C")
      expect_equal(panel_settings("net")$plot_type, "bar")
      open_adv(scope = "figure", panel = "net")
      expect_equal(manual_pairs_draft()$group1, "B")
      expect_equal(manual_pairs_draft()$group2, "C")
      expect_false(grepl('type="checkbox"', output$adv_pair_list$html, fixed = TRUE))
      id <- rownames(manual_pairs_draft())[1]
      session$setInputs(adv_pair_remove = id)
      expect_equal(nrow(manual_pairs_draft()), 0L)
      expect_true(grepl("Click Add pair", output$adv_pair_list$html, fixed = TRUE))
      session$setInputs(adv_apply = 2)
      open_adv(scope = "figure", panel = "net")
      expect_equal(nrow(manual_pairs_draft()), 0L)
    })
})
