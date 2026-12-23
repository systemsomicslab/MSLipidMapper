# R/mod_feature_generic.R
# ======================================================================
# Feature generic module (Global Advanced Settings hub)
#   - Owns shared "Advanced settings" state (adv) + palette table
#   - Provides adv_reactive() to other modules (PCA/Heatmap/Network/Correlation)
#   - Provides open_adv(dataset) to open the common modal from anywhere
#   - FIX: avoid freeze by guarding palette sync loop (picker <-> table)
#   - FIX: initialize palette_map early (before modal is opened) to keep colors consistent
# ======================================================================

suppressPackageStartupMessages({
  library(shiny)
  library(SummarizedExperiment)
})

# Utilities ----------------------------------------------------------------
`%||%` <- function(a, b) if (is.null(a)) b else a
.NO_SPLIT_CHOICE <- "__MSLM_NO_SPLIT__"

.idify <- function(x) gsub("[^A-Za-z0-9_]+", "_", as.character(x))

# scalar-safe hex normalizer (NEVER returns length>1)
.norm_hex1 <- function(x) {
  if (is.null(x)) return(NA_character_)
  x <- as.character(x)
  if (length(x) != 1L) x <- x[1]
  x <- trimws(x)
  if (!nzchar(x)) return(NA_character_)
  if (!startsWith(x, "#")) x <- paste0("#", x)
  if (!grepl("^#([A-Fa-f0-9]{6})$", x)) return(NA_character_)
  toupper(x)
}

# vectorized normalizer (preserves length)
.norm_hex_vec <- function(x) vapply(x, .norm_hex1, FUN.VALUE = character(1))

.default_palette <- function(n) {
  n <- as.integer(n %||% 0)
  if (!is.finite(n) || n <= 0) return(character(0))
  hues <- seq(15, 375, length.out = n + 1)
  grDevices::hcl(h = hues, l = 65, c = 100)[1:n]
}

# Merge palette_map with current groups:
# - keep existing colors for common groups
# - fill missing with defaults
.merge_palette <- function(groups, palette_map) {
  groups <- as.character(groups %||% character(0))
  groups <- groups[nzchar(groups) & !is.na(groups)]
  groups <- unique(groups)

  if (!length(groups)) return(character(0))

  pal_old <- palette_map %||% character(0)
  if (length(pal_old) && is.null(names(pal_old))) names(pal_old) <- rep("", length(pal_old))
  pal_old <- pal_old[nzchar(names(pal_old))]

  def <- .default_palette(length(groups))
  names(def) <- groups

  out <- def
  if (length(pal_old)) {
    keep <- intersect(names(pal_old), groups)
    out[keep] <- pal_old[keep]
  }
  out <- .norm_hex_vec(out)
  names(out) <- groups
  out
}

# Default advanced settings -------------------------------------------------
.default_feature_adv <- function() {
  list(
    facet_var    = "",
    # --- X-axis ordering -----------------------------------------------------
    order_by     = "none",              # "none" / "alphabetical"
    decreasing   = FALSE,
    manual_order = character(0),        # manual x-axis order (group names)
    palette_map  = character(0),        # group -> "#RRGGBB"

    # --- Statistical annotation ---------------------------------------------
    plot_type    = "violin",  # "dot" / "box" / "violin"
    add_p        = FALSE,
    test         = "wilcox",  # "wilcox" / "t.test"
    p_label      = "both",    # "p" / "stars" / "both"
    p_label_font_size = 3.5,
    comp_mode    = "ref",     # "all" / "ref" / "manual"
    ref_group    = "",
    manual_pairs = data.frame(
      group1 = NA_character_,
      group2 = NA_character_,
      stringsAsFactors = FALSE
    ),

    # --- Dot plot options ---------------------------------------------------
    dot_point_size   = 4.0,
    dot_jitter_width = 0.15,
    dot_alpha        = 0.9,
    dot_show_median  = TRUE,
    dot_median_size  = 0.7,
    dot_median_width = 0.6,
    dot_median_color = "#222222",

    # --- Box plot options ---------------------------------------------------
    box_width        = 0.6,
    box_linewidth    = 1,
    box_alpha        = 0.6,
    box_show_points  = TRUE,
    box_point_size   = 1.6,
    box_jitter_width = 0.12,
    box_point_alpha  = 0.8,

    # --- Violin plot options ------------------------------------------------
    violin_width        = 0.8,
    violin_alpha        = 0.55,
    violin_trim         = TRUE,
    violin_show_points  = TRUE,
    violin_point_size   = 1.6,
    violin_jitter_width = 0.12,
    violin_point_alpha  = 0.8,
    violin_show_median  = TRUE,
    violin_median_size  = 0.7,
    violin_median_color = "#222222",

    # --- Common plot font ---------------------------------------------------
    plot_font_size = 12,
    strip_font_size = 12,
    lipid_y_axis_label = "Abundance",
    gene_y_axis_label  = "Abundance",

    # --- Heatmap options -----------------------------------------------------
    hm_row_z = TRUE,
    hm_topN  = 10L
  )
}

# ======================================================================
# Feature generic SERVER (Global settings hub)
# ======================================================================

#' Feature generic server
#'
#' @param id Module ID
#' @param se_lipid reactive or SummarizedExperiment
#' @param se_tx    reactive or SummarizedExperiment (can be NULL)
#' @param on_live_change function(list) | NULL
#' @param on_adv_commit  function(adv_list) | NULL
#'
#' @return list(adv_reactive, open_adv, apply_live)
#' @export
mod_feature_generic_server <- function(
    id,
    se_lipid,
    se_tx = NULL,
    on_live_change = NULL,
    on_adv_commit  = NULL
) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    se_lipid_r <- if (shiny::is.reactive(se_lipid)) se_lipid else shiny::reactive(se_lipid)
    se_tx_r    <- if (!is.null(se_tx)) {
      if (shiny::is.reactive(se_tx)) se_tx else shiny::reactive(se_tx)
    } else {
      shiny::reactive(NULL)
    }

    output$dataset_ui <- shiny::renderUI({
      tx <- se_tx_r()
      has_gene <- !is.null(tx) && methods::is(tx, "SummarizedExperiment")

      choices <- c("Lipid" = "lipid")
      if (has_gene) choices <- c(choices, "multiomics data" = "gene")

      current <- shiny::isolate(input$feature_dataset %||% "lipid")
      selected <- if (current %in% unname(choices)) current else "lipid"

      shiny::radioButtons(
        ns("feature_dataset"),
        label = "Dataset",
        choices = choices,
        selected = selected,
        inline = TRUE
      )
    })

    # Get groups (class column in colData) -----------------------------------
    .get_groups <- function(dataset = c("lipid", "gene")) {
      dataset <- match.arg(dataset)
      se <- if (dataset == "lipid") se_lipid_r() else se_tx_r()
      if (is.null(se)) return(character(0))
      cd <- as.data.frame(SummarizedExperiment::colData(se))
      if (!nrow(cd) || !"class" %in% colnames(cd)) return(character(0))
      g <- as.character(cd[["class"]])
      g <- g[!is.na(g) & nzchar(g)]
      unique(g)
    }

    .get_shared_groups <- function() {
      unique(c(.get_groups("lipid"), .get_groups("gene")))
    }

    .get_split_choices_one <- function(se) {
      if (is.null(se)) return(character(0))
      cd <- as.data.frame(SummarizedExperiment::colData(se))
      if (!ncol(cd)) return(character(0))
      keep <- vapply(cd, function(x) is.atomic(x) || is.factor(x), logical(1))
      cols <- names(cd)[keep]
      setdiff(cols, c("sample_id", "use", "class"))
    }

    .get_split_choices <- function() {
      unique(c(
        .get_split_choices_one(se_lipid_r()),
        .get_split_choices_one(se_tx_r())
      ))
    }

    # Shared state ------------------------------------------------------------
    rv <- shiny::reactiveValues(
      dataset = "lipid",
      modal_scope = "figure",
      modal_panel = "feat",
      panel_styles = list(),
      adv     = .default_feature_adv(),
      pal_tbl = NULL
    )

    .build_palette_table <- function(groups, adv, current_tbl = NULL) {
      groups <- as.character(groups %||% character(0))
      groups <- groups[nzchar(groups) & !is.na(groups)]
      groups <- unique(groups)
      if (!length(groups)) return(NULL)

      pal_map <- .merge_palette(groups, adv$palette_map)

      lvl <- if (length(adv$manual_order)) {
        ord <- intersect(adv$manual_order, groups)
        if (length(ord)) {
          rest <- setdiff(groups, ord)
          match(groups, c(ord, rest))
        } else {
          seq_along(groups)
        }
      } else {
        seq_along(groups)
      }

      out <- data.frame(
        group = groups,
        color = unname(pal_map[groups]),
        level = lvl,
        stringsAsFactors = FALSE
      )

      if (!is.null(current_tbl) && nrow(current_tbl)) {
        current_tbl$group <- as.character(current_tbl$group)
        current_tbl$color <- .norm_hex_vec(current_tbl$color)
        current_tbl$level <- suppressWarnings(as.numeric(current_tbl$level))
        idx <- match(out$group, current_tbl$group)
        keep <- !is.na(idx)
        out$color[keep] <- current_tbl$color[idx[keep]]
        keep_level <- keep & !is.na(current_tbl$level[idx])
        out$level[keep_level] <- current_tbl$level[idx[keep_level]]
      }

      out
    }

    # ---- IMPORTANT: initialize palette_map early (before modal is opened) ---
    shiny::observe({
      adv     <- rv$adv
      groups  <- .get_shared_groups()

      if (length(groups)) {
        adv$palette_map <- .merge_palette(groups, adv$palette_map)
        if (!nzchar(adv$ref_group %||% "") || !(adv$ref_group %||% "") %in% groups) {
          adv$ref_group <- groups[1]
        }
      } else {
        # keep palette_map empty if no groups
        adv$palette_map <- adv$palette_map %||% character(0)
      }
      rv$adv <- adv
    })

    shiny::observe({
      groups <- .get_shared_groups()
      next_tbl <- .build_palette_table(groups, rv$adv, rv$pal_tbl)
      cur_tbl <- rv$pal_tbl

      same_tbl <- is.null(cur_tbl) && is.null(next_tbl)
      if (!same_tbl && !is.null(cur_tbl) && !is.null(next_tbl)) {
        same_tbl <- identical(cur_tbl, next_tbl)
      }
      if (!same_tbl) {
        rv$pal_tbl <- next_tbl
      }
    })

    # Dataset selection -> update state --------------------------------------
    shiny::observeEvent(input$feature_dataset, {
      rv$dataset <- input$feature_dataset %||% "lipid"
      if (is.function(on_live_change)) on_live_change(list(dataset = rv$dataset))
    }, ignoreInit = FALSE)

    # Shared advanced settings reactive --------------------------------------
    adv_reactive <- shiny::reactive(rv$adv)

    panel_settings <- function(panel) {
      if (identical(panel, "feat")) return(rv$adv)
      defaults <- .default_feature_adv()
      if (identical(panel, "net")) {
        defaults$plot_type <- "dot"
        defaults$plot_font_size <- 25
        defaults$x_axis_font_size <- 16
      }
      common_keys <- c("palette_map", "manual_order", "order_by", "decreasing")
      defaults[common_keys] <- rv$adv[common_keys]
      style <- rv$panel_styles[[panel]] %||% list()
      pairs <- style$manual_pairs
      style$manual_pairs <- NULL
      result <- utils::modifyList(defaults, style)
      if (!is.null(pairs)) result$manual_pairs <- pairs
      result
    }

    # Local live-update handler (from child modules or outer modules) ----------
    apply_live <- function(live) {
      if (is.null(live) || !is.list(live)) return(invisible(NULL))
      adv <- rv$adv

      if (!is.null(live$plot_type)) adv$plot_type <- as.character(live$plot_type)
      if (!is.null(live$dataset))   rv$dataset <- as.character(live$dataset)
      if (!is.null(live$facet_var)) adv$facet_var <- as.character(live$facet_var %||% "")
      if (!is.null(live$facet_var_plot)) adv$facet_var <- as.character(live$facet_var_plot %||% "")
      if (!is.null(live$hm_topN))   adv$hm_topN <- as.integer(live$hm_topN)
      if (!is.null(live$hm_row_z))  adv$hm_row_z <- isTRUE(live$hm_row_z)

      rv$adv <- adv
      if (is.function(on_live_change)) on_live_change(live)
      invisible(NULL)
    }

    # =================================================================
    # Advanced settings modal (Feature-shared)
    # =================================================================

    # --- anti-freeze guard for picker <-> table sync
    syncing <- shiny::reactiveVal(FALSE)

    manual_pairs_draft <- shiny::reactiveVal(
      data.frame(group1 = character(), group2 = character(), stringsAsFactors = FALSE))

    pair_sequence <- 0L

    read_manual_pairs <- function() {
      pairs <- manual_pairs_draft()
      for (id in rownames(pairs)) {
        pairs[id, "group1"] <- input[[paste0("adv_pair_a_", id)]] %||% pairs[id, "group1"]
        pairs[id, "group2"] <- input[[paste0("adv_pair_b_", id)]] %||% pairs[id, "group2"]
      }
      pairs
    }

    output$adv_pair_list <- shiny::renderUI({
      pairs <- manual_pairs_draft()
      groups <- .get_groups(rv$dataset)
      if (!length(groups)) groups <- .get_shared_groups()
      if (!nrow(pairs)) {
        return(shiny::helpText("Click Add pair to add comparison group selectors."))
      }
      shiny::tagList(lapply(rownames(pairs), function(id) {
        shiny::div(
          style = "display:flex;align-items:flex-end;gap:16px;margin-bottom:12px;",
          shiny::div(style = "flex:1;min-width:0;",
            shiny::selectInput(ns(paste0("adv_pair_a_", id)), "Group 1",
              choices = groups, selected = pairs[id, "group1"])),
          shiny::div(style = "flex:1;min-width:0;",
            shiny::selectInput(ns(paste0("adv_pair_b_", id)), "Group 2",
              choices = groups, selected = pairs[id, "group2"])),
          shiny::tags$button(
            type = "button", class = "btn btn-default btn-sm",
            style = "margin-bottom:15px;",
            onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority:'event'});",
              ns("adv_pair_remove"), id),
            "Remove"
          )
        )
      }))
    })

    shiny::observeEvent(input$adv_pair_add, {
      groups <- .get_groups(rv$dataset)
      if (!length(groups)) groups <- .get_shared_groups()
      if (length(groups) < 2L) {
        shiny::showNotification("At least two groups are needed.", type = "warning")
        return()
      }
      pairs <- read_manual_pairs()
      pair_sequence <<- pair_sequence + 1L
      row <- data.frame(group1 = groups[1], group2 = groups[2],
        row.names = as.character(pair_sequence), stringsAsFactors = FALSE)
      manual_pairs_draft(rbind(pairs, row))
    }, ignoreInit = TRUE)

    shiny::observeEvent(input$adv_pair_remove, {
      pairs <- read_manual_pairs()
      id <- as.character(input$adv_pair_remove)
      manual_pairs_draft(pairs[!rownames(pairs) %in% id, , drop = FALSE])
    }, ignoreInit = TRUE)

    output$adv_color_pickers <- shiny::renderUI({
      df <- rv$pal_tbl
      if (is.null(df) || !nrow(df)) {
        return(shiny::helpText("No groups found for colData$class."))
      }
      shiny::tagList(
        shiny::tags$style(shiny::HTML("\
          .adv-palette-list{display:grid;gap:6px;max-width:640px;}\
          .adv-palette-row{display:grid;grid-template-columns:minmax(140px,1fr) 64px 90px;gap:10px;align-items:center;padding:7px 9px;border:1px solid #e1e7ec;border-radius:6px;background:#f8fafc;}\
          .adv-palette-row strong{overflow:hidden;text-overflow:ellipsis;white-space:nowrap;font-size:12px;}\
          .adv-palette-row input[type=color]{width:54px;height:32px;padding:2px;border:1px solid #cbd6df;border-radius:5px;background:#fff;cursor:pointer;}\
          .adv-palette-row .form-group{margin:0;}\
          .adv-palette-row .form-control{height:32px;padding:5px 7px;font-size:11px;}\
        ")),
        shiny::div(
          class = "adv-palette-list",
          lapply(seq_len(nrow(df)), function(i) {
            gid <- as.character(df$group[i])
            shiny::div(
              class = "adv-palette-row",
              shiny::strong(gid),
              shiny::tags$input(
                id = ns(paste0("adv_col_", .idify(gid))),
                type = "color",
                value = .norm_hex1(df$color[i]),
                onchange = "Shiny.setInputValue(this.id,this.value,{priority:'event'});"
              ),
              shiny::numericInput(
                ns(paste0("adv_level_", .idify(gid))),
                label = NULL,
                value = df$level[i],
                min = 1,
                step = 1
              )
            )
          })
        )
      )
    })

    # Native browser inputs -> palette state. Deliberately one-way to avoid
    # picker/table feedback loops while the user is dragging a color.
    shiny::observe({
      df <- rv$pal_tbl
      if (is.null(df) || !nrow(df)) return()

      next_color <- vapply(df$group, function(g) {
        value <- input[[paste0("adv_col_", .idify(g))]]
        if (is.null(value)) NA_character_ else .norm_hex1(value)
      }, character(1))
      next_level <- vapply(df$group, function(g) {
        value <- input[[paste0("adv_level_", .idify(g))]]
        if (is.null(value)) NA_real_ else suppressWarnings(as.numeric(value))
      }, numeric(1))

      changed <- FALSE
      valid_color <- !is.na(next_color) & next_color != df$color
      if (any(valid_color)) {
        df$color[valid_color] <- next_color[valid_color]
        changed <- TRUE
      }
      valid_level <- is.finite(next_level) & (is.na(df$level) | next_level != df$level)
      if (any(valid_level)) {
        df$level[valid_level] <- next_level[valid_level]
        changed <- TRUE
      }
      if (changed) {
        rv$pal_tbl <- df
      }
    })

    # Build modal dialog -------------------------------------------------------
    feature_adv_modal <- function() {
      common <- identical(rv$modal_scope, "common")
      panel <- rv$modal_panel
      adv <- panel_settings(panel)
      groups <- .get_groups(rv$dataset)
      if (!length(groups)) groups <- .get_shared_groups()
      split_choices <- .get_split_choices()
      sel_split <- adv$facet_var %||% ""
      if (nzchar(sel_split) && !sel_split %in% split_choices) sel_split <- ""
      sel_split_ui <- if (nzchar(sel_split)) sel_split else .NO_SPLIT_CHOICE

      rv$pal_tbl <- .build_palette_table(.get_shared_groups(), adv, rv$pal_tbl)

      if (!common && !panel %in% c("feat", "net")) {
        panel_label <- c(pca = "PCA", oplsda = "OPLS-DA", hm = "Heatmap", cor = "Correlation", volcano = "Volcano", enrich = "Enrichment", decoupled = "Acyl chain analysis")[[panel]]
        has_font <- panel %in% c("cor", "volcano", "decoupled")
        return(shiny::modalDialog(
          title = paste0(panel_label, ": Figure settings"), size = "l", easyClose = TRUE,
          if (has_font) shiny::numericInput(ns("adv_plot_font_size"), if (panel == "decoupled") "Scatter plot font size" else "Font size (axes, legend and labels)",
                              value = adv$plot_font_size, min = 6, max = 30, step = 1),
          if (panel == "decoupled") shiny::numericInput(ns("adv_chain_heatmap_font_size"), "Heatmap font size", adv$chain_heatmap_font_size %||% 12, min = 6, max = 30, step = 1),
          if (panel == "decoupled") shiny::numericInput(ns("adv_chain_heatmap_value_size"), "Heatmap value label size", adv$chain_heatmap_value_size %||% 3, min = 1, max = 12, step = 0.2),
          shiny::div(`data-mslm-figure-target` = panel),
          footer = if (has_font) shiny::tagList(shiny::actionButton(ns("adv_apply"), "Apply to this tab", class = "btn-primary"), shiny::modalButton("Close")) else shiny::modalButton("Done")
        ))
      }

      shiny::modalDialog(
        title     = if (common) "Shared settings: Group colors & order" else if (panel == "net") "Pathway: Figure settings" else "Feature: Figure settings",
        size      = "l",
        easyClose = TRUE,
        footer    = shiny::tagList(
          shiny::actionButton(ns("adv_apply"), "Apply", class = "btn-primary"),
          shiny::modalButton(if (common) "Cancel" else "Close")
        ),
        shiny::helpText(if (common) "Shared by analyses using sample groups. Volcano and Enrichment use result-category colors instead. Figure styling and statistical annotations are configured separately for each analysis." else "Applies only to this analysis tab. Data selection and analysis controls remain in the main panel; colors and group order are in Shared settings."),
        shiny::tabsetPanel(
          id = ns("adv_tabs"),
          selected = if (common) "Colors / order" else "Plot styling",

          if (!common) shiny::tabPanel("Layout / display",
            if (panel == "net") shiny::radioButtons(
              ns("adv_pathway_plot_type"), "Projected plot type",
              choices = c("Dot" = "dot", "Violin" = "violin", "Box" = "box", "Bar chart" = "bar"),
              selected = adv$plot_type, inline = TRUE
            ) else shiny::div(`data-mslm-figure-target` = panel)),

          if (common) shiny::tabPanel(
            "Colors / order",
            shiny::h4("Group colors and order"),
            shiny::helpText("Choose a color and enter the display order for each group."),
            shiny::uiOutput(ns("adv_color_pickers"))
          ),

          if (!common) shiny::tabPanel(
            "Split / annotations",
            shiny::h4("Panel split"),
            shiny::selectInput(
              ns("adv_facet_var"),
              "Split by sample metadata",
              choices = c("Do not split" = .NO_SPLIT_CHOICE, setNames(split_choices, split_choices)),
              selected = sel_split_ui
            ),
            shiny::helpText("Choose an additional sample metadata column to facet the plots. The primary class remains colData$class."),
            if (!length(split_choices)) {
              shiny::helpText("No additional sample metadata columns are currently available for split.")
            }
          ),

          if (!common) shiny::tabPanel(
            "Statistical annotations",
            shiny::h4("p-value annotation (Wilcoxon / t-test)"),
            shiny::fluidRow(
              shiny::column(3, shiny::checkboxInput(ns("adv_add_p"), "Show p-values", value = isTRUE(adv$add_p))),
              shiny::column(3, shiny::selectInput(ns("adv_test"), "Test", choices = c("wilcox", "t.test"), selected = adv$test)),
              shiny::column(3, shiny::selectInput(ns("adv_p_label"), "Label", choices = c("p", "stars", "both"), selected = adv$p_label)),
              shiny::column(3, shiny::numericInput(ns("adv_p_label_font_size"), "Label font size", value = adv$p_label_font_size, min = 1, max = 12, step = 0.1))
            ),
            shiny::hr(),
            shiny::radioButtons(
              ns("adv_comp_mode"),
              "Comparison mode",
              choices  = c("All pairwise comparisons" = "all",
                           "Reference vs others"      = "ref",
                           "Manual pairs"             = "manual"),
              selected = adv$comp_mode,
              inline   = TRUE
            ),
            shiny::conditionalPanel(
              condition = "input.adv_comp_mode === 'ref'", ns = ns,
              shiny::selectInput(ns("adv_ref_group"), "Reference group",
                choices = groups,
                selected = if (adv$ref_group %in% groups) adv$ref_group else head(groups, 1))
            ),
            shiny::conditionalPanel(
              condition = "input.adv_comp_mode === 'manual'", ns = ns,
              shiny::actionButton(ns("adv_pair_add"), "Add pair"),
              shiny::uiOutput(ns("adv_pair_list"))
            )
          ),

          if (!common) shiny::tabPanel(
            "Plot styling",
            shiny::h4("Plot styling parameters (Dot / Box / Violin)"),
            shiny::fluidRow(
              shiny::column(
                4,
                shiny::numericInput(
                  ns("adv_plot_font_size"),
                  "Base font size",
                  value = adv$plot_font_size,
                  min = 6,
                  max = 30,
                  step = 1
                )
              ),
              shiny::column(
                4,
                shiny::numericInput(
                  ns("adv_strip_font_size"),
                  "Split label font size",
                  value = adv$strip_font_size %||% adv$plot_font_size,
                  min = 6,
                  max = 30,
                  step = 1
                )
              )
            ),
            if (panel == "net") shiny::fluidRow(
              shiny::column(4, shiny::numericInput(ns("adv_x_axis_font_size"),
                "X-axis labels (classes)", value = adv$x_axis_font_size %||% adv$plot_font_size,
                min = 6, max = 30, step = 1)),
              shiny::column(4, shiny::numericInput(ns("adv_y_axis_font_size"),
                "Y-axis tick labels", value = adv$y_axis_font_size %||% adv$plot_font_size,
                min = 6, max = 30, step = 1))
            ),
            shiny::br(),
            shiny::fluidRow(
              shiny::column(
                6,
                shiny::textInput(
                  ns("adv_lipid_y_axis_label"),
                  "Lipid plot y-axis label",
                  value = adv$lipid_y_axis_label %||% "Abundance"
                )
              ),
              shiny::column(
                6,
                shiny::textInput(
                  ns("adv_gene_y_axis_label"),
                  "Multiomics plot y-axis label",
                  value = adv$gene_y_axis_label %||% "Abundance"
                )
              )
            ),
            shiny::br(),
            shiny::fluidRow(
              shiny::column(
                4, shiny::h5("Dot"),
                shiny::numericInput(ns("adv_dot_point_size"),   "point size",        adv$dot_point_size,   min = 0.1, step = 0.1),
                shiny::numericInput(ns("adv_dot_jitter_width"), "jitter width",      adv$dot_jitter_width, min = 0,   step = 0.01),
                shiny::numericInput(ns("adv_dot_alpha"),        "alpha (0-1)",        adv$dot_alpha,        min = 0, max = 1, step = 0.05),
                shiny::checkboxInput(ns("adv_dot_show_median"), "Show median line",  adv$dot_show_median),
                shiny::numericInput(ns("adv_dot_median_size"),  "median line size",  adv$dot_median_size,  min = 0.1, step = 0.1),
                shiny::numericInput(ns("adv_dot_median_width"), "median line width", adv$dot_median_width, min = 0,   step = 0.05),
                shiny::textInput(ns("adv_dot_median_color"),    "median line color", adv$dot_median_color)
              ),
              shiny::column(
                4, shiny::h5("Box"),
                shiny::numericInput(ns("adv_box_width"),        "box width",          adv$box_width,        min = 0.1, step = 0.05),
                shiny::numericInput(ns("adv_box_linewidth"), "border line width", adv$box_linewidth %||% 1, min = 0.1, step = 0.1),
                shiny::numericInput(ns("adv_box_alpha"),        "box alpha (0-1)",    adv$box_alpha,        min = 0, max = 1, step = 0.05),
                shiny::checkboxInput(ns("adv_box_show_points"), "Show points",        adv$box_show_points),
                shiny::numericInput(ns("adv_box_point_size"),   "point size",         adv$box_point_size,   min = 0.1, step = 0.1),
                shiny::numericInput(ns("adv_box_jitter_width"), "jitter width",       adv$box_jitter_width, min = 0,   step = 0.01),
                shiny::numericInput(ns("adv_box_point_alpha"),  "point alpha (0-1)",  adv$box_point_alpha,  min = 0, max = 1, step = 0.05)
              ),
              shiny::column(
                4, shiny::h5("Violin"),
                shiny::numericInput(ns("adv_violin_width"),        "violin width",        adv$violin_width,        min = 0.1, step = 0.05),
                shiny::numericInput(ns("adv_violin_alpha"),        "violin alpha (0-1)",  adv$violin_alpha,        min = 0, max = 1, step = 0.05),
                shiny::checkboxInput(ns("adv_violin_trim"),        "trim",                adv$violin_trim),
                shiny::checkboxInput(ns("adv_violin_show_points"), "Show points",         adv$violin_show_points),
                shiny::numericInput(ns("adv_violin_point_size"),   "point size",          adv$violin_point_size,   min = 0.1, step = 0.1),
                shiny::numericInput(ns("adv_violin_jitter_width"), "jitter width",        adv$violin_jitter_width, min = 0,   step = 0.01),
                shiny::numericInput(ns("adv_violin_point_alpha"),  "point alpha (0-1)",   adv$violin_point_alpha,  min = 0, max = 1, step = 0.05),
                shiny::checkboxInput(ns("adv_violin_show_median"), "Show median line",    adv$violin_show_median),
                shiny::numericInput(ns("adv_violin_median_size"),  "median line size",    adv$violin_median_size,  min = 0.1, step = 0.1),
                shiny::textInput(ns("adv_violin_median_color"),    "median line color",   adv$violin_median_color)
              )
            )
          )
        )
      )
    }

    # Apply advanced settings --------------------------------------------------
    shiny::observeEvent(input$adv_apply, {
      # guard: avoid sync loops while committing
      syncing(TRUE); on.exit(syncing(FALSE), add = TRUE)

      adv <- rv$adv

      # Palette table -> adv$palette_map / adv$manual_order
      df <- rv$pal_tbl
      if (identical(rv$modal_scope, "common") && !is.null(df) && nrow(df)) {
        df$color <- .norm_hex_vec(df$color)

        ok <- !is.na(df$color) & nzchar(df$color)
        pal_map <- df$color[ok]
        names(pal_map) <- as.character(df$group[ok])
        adv$palette_map <- pal_map

        if ("level" %in% names(df) && any(!is.na(df$level))) {
          df2 <- df[!is.na(df$level), , drop = FALSE]
          df2 <- df2[order(df2$level, decreasing = FALSE), , drop = FALSE]
          adv$manual_order <- as.character(df2$group)
          if (length(adv$manual_order)) {
            adv$order_by   <- "none"
            adv$decreasing <- FALSE
          }
        }
      }

      if (identical(rv$modal_scope, "common")) {
        rv$adv <- adv
        if (is.function(on_adv_commit)) on_adv_commit(adv)
        shiny::removeModal()
        return(invisible(NULL))
      }
      adv <- panel_settings(rv$modal_panel)
      if (identical(rv$modal_panel, "net")) {
        adv$plot_type <- input$adv_pathway_plot_type %||% adv$plot_type
      }
      if (rv$modal_panel %in% c("cor", "volcano", "decoupled")) {
        size <- suppressWarnings(as.numeric(input$adv_plot_font_size %||% 12))
        if (length(size) != 1L || !is.finite(size) || size < 6) size <- 12
        styles <- rv$panel_styles
        style <- list(plot_font_size = size)
        if (rv$modal_panel == "decoupled") {
          hm <- suppressWarnings(as.numeric(input$adv_chain_heatmap_font_size %||% 12))
          value <- suppressWarnings(as.numeric(input$adv_chain_heatmap_value_size %||% 3))
          style$chain_heatmap_font_size <- if (length(hm) == 1L && is.finite(hm) && hm >= 6) hm else 12
          style$chain_heatmap_value_size <- if (length(value) == 1L && is.finite(value) && value > 0) value else 3
        }
        styles[[rv$modal_panel]] <- style
        rv$panel_styles <- styles
        if (is.function(on_adv_commit)) on_adv_commit(rv$adv)
        shiny::removeModal()
        return(invisible(NULL))
      }

      facet_in <- as.character(input$adv_facet_var %||% .NO_SPLIT_CHOICE)
      adv$facet_var <- if (identical(facet_in, .NO_SPLIT_CHOICE)) "" else facet_in

      # Statistics
      adv$add_p     <- isTRUE(input$adv_add_p)
      adv$test      <- input$adv_test    %||% "wilcox"
      adv$p_label   <- input$adv_p_label %||% "both"
      adv$p_label_font_size <- suppressWarnings(as.numeric(input$adv_p_label_font_size %||% 3.5))
      if (!is.finite(adv$p_label_font_size) || adv$p_label_font_size <= 0) adv$p_label_font_size <- 3.5
      adv$comp_mode <- input$adv_comp_mode %||% "ref"
      adv$ref_group <- input$adv_ref_group %||% adv$ref_group

      pairs <- read_manual_pairs()
      if (identical(adv$comp_mode, "manual") && any(pairs$group1 == pairs$group2)) {
        shiny::showNotification("Choose two different groups in each comparison.", type = "warning")
        return()
      }
      adv$manual_pairs <- pairs

      # Dot
      plot_font_in <- suppressWarnings(as.numeric(input$adv_plot_font_size))
      if (!is.finite(plot_font_in) || plot_font_in < 6) plot_font_in <- 12
      adv$plot_font_size <- plot_font_in
      if (identical(rv$modal_panel, "net")) {
        adv$x_axis_font_size <- .safe_plot_font_size(input$adv_x_axis_font_size, plot_font_in)
        adv$y_axis_font_size <- .safe_plot_font_size(input$adv_y_axis_font_size, plot_font_in)
      }
      strip_font_in <- suppressWarnings(as.numeric(input$adv_strip_font_size))
      if (!is.finite(strip_font_in) || strip_font_in < 6) strip_font_in <- plot_font_in
      adv$strip_font_size <- strip_font_in
      adv$lipid_y_axis_label <- trimws(as.character(input$adv_lipid_y_axis_label %||% "Abundance"))
      if (!nzchar(adv$lipid_y_axis_label)) adv$lipid_y_axis_label <- "Abundance"
      adv$gene_y_axis_label <- trimws(as.character(input$adv_gene_y_axis_label %||% "Abundance"))
      if (!nzchar(adv$gene_y_axis_label)) adv$gene_y_axis_label <- "Abundance"

      adv$dot_point_size   <- input$adv_dot_point_size
      adv$dot_jitter_width <- input$adv_dot_jitter_width
      adv$dot_alpha        <- input$adv_dot_alpha
      adv$dot_show_median  <- isTRUE(input$adv_dot_show_median)
      adv$dot_median_size  <- input$adv_dot_median_size
      adv$dot_median_width <- input$adv_dot_median_width
      adv$dot_median_color <- input$adv_dot_median_color %||% "#222222"

      # Box
      adv$box_linewidth <- suppressWarnings(as.numeric(input$adv_box_linewidth %||% 1))
      if (length(adv$box_linewidth) != 1L || !is.finite(adv$box_linewidth) || adv$box_linewidth <= 0) adv$box_linewidth <- 1
      adv$box_width        <- input$adv_box_width
      adv$box_alpha        <- input$adv_box_alpha
      adv$box_show_points  <- isTRUE(input$adv_box_show_points)
      adv$box_point_size   <- input$adv_box_point_size
      adv$box_jitter_width <- input$adv_box_jitter_width
      adv$box_point_alpha  <- input$adv_box_point_alpha

      # Violin
      adv$violin_width        <- input$adv_violin_width
      adv$violin_alpha        <- input$adv_violin_alpha
      adv$violin_trim         <- isTRUE(input$adv_violin_trim)
      adv$violin_show_points  <- isTRUE(input$adv_violin_show_points)
      adv$violin_point_size   <- input$adv_violin_point_size
      adv$violin_jitter_width <- input$adv_violin_jitter_width
      adv$violin_point_alpha  <- input$adv_violin_point_alpha
      adv$violin_show_median  <- isTRUE(input$adv_violin_show_median)
      adv$violin_median_size  <- input$adv_violin_median_size
      adv$violin_median_color <- input$adv_violin_median_color %||% "#222222"

      # Commit state
      if (identical(rv$modal_panel, "feat")) {
        rv$adv <- adv
      } else {
        styles <- rv$panel_styles
        common_keys <- c("palette_map", "manual_order", "order_by", "decreasing")
        styles[[rv$modal_panel]] <- adv[setdiff(names(adv), common_keys)]
        rv$panel_styles <- styles
      }

      if (is.function(on_adv_commit)) on_adv_commit(rv$adv)
      shiny::removeModal()
    }, ignoreInit = TRUE)

    # Public "hub" API: open_adv() --------------------------------------------
    open_adv <- function(dataset = NULL, scope = "figure", panel = "feat") {
      if (!is.null(dataset)) rv$dataset <- as.character(dataset)
      rv$modal_scope <- scope
      rv$modal_panel <- panel
      pairs <- panel_settings(panel)$manual_pairs
      pairs <- pairs[stats::complete.cases(pairs), , drop = FALSE]
      pairs <- pairs[nzchar(pairs$group1) & nzchar(pairs$group2), , drop = FALSE]
      if (nrow(pairs)) {
        rownames(pairs) <- as.character(pair_sequence + seq_len(nrow(pairs)))
        pair_sequence <<- pair_sequence + nrow(pairs)
      }
      manual_pairs_draft(pairs)
      shiny::showModal(feature_adv_modal())
      invisible(NULL)
    }

    # Optional: local button in this module UI
    shiny::observeEvent(input$open_adv_btn, {
      open_adv(rv$dataset %||% "lipid")
    }, ignoreInit = TRUE)

    # Optional: child plot modules (only if they exist) -----------------------
    if (exists("mod_plot_lipid_server", inherits = TRUE) && is.function(get("mod_plot_lipid_server", inherits = TRUE))) {
      mod_plot_lipid_server(
        id             = "lipid",
        se_in          = se_lipid_r,
        adv_reactive   = adv_reactive,
        on_live_change = apply_live,
        on_open_adv    = function() open_adv("lipid")
      )
    }
    if (exists("mod_plot_gene_server", inherits = TRUE) && is.function(get("mod_plot_gene_server", inherits = TRUE))) {
      mod_plot_gene_server(
        id             = "gene",
        se_in          = se_tx_r,
        adv_reactive   = adv_reactive,
        on_live_change = apply_live,
        on_open_adv    = function() open_adv("gene")
      )
    }

    # Return hub handles ------------------------------------------------------
    list(
      project_export = function() list(dataset = rv$dataset, adv = rv$adv, panel_styles = rv$panel_styles),
      project_restore = function(state) {
        rv$dataset <- state$dataset
        rv$adv <- utils::modifyList(.default_feature_adv(), state$adv, keep.null = TRUE)
        rv$panel_styles <- state$panel_styles %||% list()
        if (is.null(state$panel_styles)) {
          # Older projects used one styling list for every analysis.
          keys <- setdiff(names(rv$adv), c("palette_map", "manual_order", "order_by", "decreasing"))
          rv$panel_styles <- list(cor = rv$adv[keys], net = rv$adv[keys], enrich = rv$adv[keys])
        }
        rv$pal_tbl <- NULL
        shiny::updateRadioButtons(session, "feature_dataset", selected = state$dataset)
        if (is.function(on_adv_commit)) on_adv_commit(rv$adv)
      },
      adv_reactive = adv_reactive,
      panel_adv_reactive = function(panel) shiny::reactive(panel_settings(panel)),
      open_adv     = open_adv,
      apply_live   = apply_live
    )
  })
}

# ======================================================================
# Feature generic UI
# ======================================================================

#' Feature generic UI
#'
#' @param id Module ID
#' @param title Panel title
#' @param show_adv_button logical (show a local Advanced button)
#'
#' @export
mod_feature_generic_ui <- function(id, title = "Feature") {
  ns <- shiny::NS(id)

  shiny::tagList(
    shiny::fluidRow(
      shiny::column(
        width = 12,
        shiny::div(
          style = "display:flex; align-items:center; justify-content:space-between; gap:10px;",
          shiny::h3(title, style = "margin: 6px 0;")
        )
      )
    ),

    shiny::fluidRow(
      shiny::column(
        width = 12,
        shiny::wellPanel(
          shiny::uiOutput(ns("dataset_ui"))
        )
      )
    ),

    shiny::fluidRow(
      shiny::column(
        width = 12,
        shiny::conditionalPanel(
          condition = sprintf("input['%s'] == 'lipid'", ns("feature_dataset")),
          if (exists("mod_plot_lipid_ui", inherits = TRUE)) mod_plot_lipid_ui(ns("lipid")) else shiny::helpText("mod_plot_lipid_ui() is not available.")
        ),
        shiny::conditionalPanel(
          condition = sprintf("input['%s'] == 'gene'", ns("feature_dataset")),
          if (exists("mod_plot_gene_ui", inherits = TRUE)) mod_plot_gene_ui(ns("gene")) else shiny::helpText("mod_plot_gene_ui() is not available.")
        )
      )
    )
  )
}
