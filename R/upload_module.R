# R/mod_upload.R
# Upload & Edit module (navlistPanel + rhandsontable + class mapping + robust checks)
# - Step 1: Upload lipidome data (MS-DIAL or Generic: wide + feature annotations)
# - Step 2: Edit colData (sample_id, class, use) & subset by use -> analysis SE
# - Step 3: multiomics CSV -> SummarizedExperiment
# - Transcriptome is automatically re-synchronized when lipidomics sample/class selection changes
# - Optional: Import class mapping (CSV/TSV) and overwrite colData$class by sample_id
# - Summary shows only {samples, features} (prioritize the analysis SE if present)
#
# Depends: shiny, shinydashboard, rhandsontable, SummarizedExperiment, S4Vectors, utils, methods, htmltools

suppressPackageStartupMessages({
  library(shiny)
  library(shinydashboard)
  library(rhandsontable)
  library(SummarizedExperiment)
  library(S4Vectors)
  library(htmltools)
})

`%||%` <- function(a, b) if (!is.null(a)) a else b

# ============================================================
# Summarize only key SE stats (samples / features / groups) and warnings
# ============================================================
.summarize_se <- function(se, assay_name = "abundance", group_col = "class") {
  stopifnot(methods::is(se, "SummarizedExperiment"))
  a  <- SummarizedExperiment::assay(se, assay_name)
  cd <- as.data.frame(SummarizedExperiment::colData(se))

  n_samp  <- ncol(a)
  n_feat  <- nrow(a)
  has_grp <- group_col %in% names(cd)
  n_group <- if (has_grp) length(unique(cd[[group_col]])) else NA_integer_

  samp_ids <- colnames(a)
  feat_ids <- rownames(a)
  dup_samp <- unique(samp_ids[duplicated(samp_ids)])
  dup_feat <- unique(feat_ids[duplicated(feat_ids)])

  warns <- character()
  if (length(dup_samp)) warns <- c(
    warns,
    sprintf("Duplicated sample_id: %s", paste(head(dup_samp, 5), collapse = ", "))
  )
  if (length(dup_feat)) warns <- c(
    warns,
    sprintf("Duplicated feature_id: %s", paste(head(dup_feat, 5), collapse = ", "))
  )
  if (has_grp) {
    n_empty_class <- sum(is.na(cd[[group_col]]) | cd[[group_col]] == "")
    if (n_empty_class > 0) warns <- c(
      warns,
      sprintf("Samples with empty '%s': %d", group_col, n_empty_class)
    )
  }

  list(
    n_samples  = n_samp,
    n_features = n_feat,
    n_groups   = n_group,
    warnings   = warns
  )
}

.render_kpi_cards <- function(x) {
  htmltools::HTML(sprintf('
    <div style="display:flex; gap:12px; flex-wrap:wrap;">
      <div style="flex:1; min-width:160px; background:#ffffff;border:1px solid #e5e7eb;border-radius:10px;padding:12px;">
        <div style="font-size:12px;color:#64748b;">Samples</div>
        <div style="font-size:22px;font-weight:700;">%s</div>
      </div>
      <div style="flex:1; min-width:160px; background:#ffffff;border:1px solid #e5e7eb;border-radius:10px;padding:12px;">
        <div style="font-size:12px;color:#64748b;">Features</div>
        <div style="font-size:22px;font-weight:700;">%s</div>
      </div>
      <div style="flex:1; min-width:160px; background:#ffffff;border:1px solid #e5e7eb;border-radius:10px;padding:12px;">
        <div style="font-size:12px;color:#64748b;">Groups (class)</div>
        <div style="font-size:22px;font-weight:700;">%s</div>
      </div>
    </div>',
    x$n_samples,
    x$n_features,
    ifelse(is.na(x$n_groups), "-", x$n_groups)
  ))
}

.render_kpi_cards_tx <- function(x) {
  htmltools::HTML(sprintf('
    <div style="display:flex; gap:12px; flex-wrap:wrap;">
      <div style="flex:1; min-width:160px; background:#ffffff;border:1px solid #e5e7eb;border-radius:10px;padding:12px;">
        <div style="font-size:12px;color:#64748b;">Samples</div>
        <div style="font-size:22px;font-weight:700;">%s</div>
      </div>
      <div style="flex:1; min-width:160px; background:#ffffff;border:1px solid #e5e7eb;border-radius:10px;padding:12px;">
        <div style="font-size:12px;color:#64748b;">Genes</div>
        <div style="font-size:22px;font-weight:700;">%s</div>
      </div>
    </div>',
    x$n_samples,
    x$n_features
  ))
}

# ============================================================
# Helper: add acyl-chain metadata (if available)
# ============================================================
.add_acyl_chains_if_available <- function(se) {
  if (!exists("add_chain_list_to_se", mode = "function") ||
      !exists("load_lipid_rules", mode = "function")) {
    warning("Acyl-chain annotation skipped: required functions are not available.")
    return(se)
  }

  rules_path <- .mslm_rules_yaml_path(getOption("mslipidmapper.lipid_rules", NULL))
  if (is.null(rules_path) || !nzchar(rules_path) || !file.exists(rules_path)) {
    warning("Acyl-chain annotation skipped: lipid rules YAML was not found.")
    return(se)
  }

  lipid_col <- .resolve_lipid_name_col(se)
  if (is.null(lipid_col) || !nzchar(lipid_col)) {
    warning("Acyl-chain annotation skipped: no lipid name column was detected in rowData.")
    return(se)
  }

  rules <- try(load_lipid_rules(rules_path), silent = TRUE)
  if (inherits(rules, "try-error") || is.null(rules)) {
    warning("Failed to load lipid rules from: ", rules_path)
    return(se)
  }

  out <- try(
    add_chain_list_to_se(
      se,
      rules,
      lipid_col = lipid_col,
      out_col   = "acyl_chains"
    ),
    silent = TRUE
  )
  if (inherits(out, "try-error")) {
    warning("Failed to add acyl_chains: ", as.character(out))
    return(se)
  }

  rd_out <- SummarizedExperiment::rowData(out)
  if (!"acyl_chains" %in% colnames(rd_out)) {
    warning("Acyl-chain annotation finished without creating rowData$acyl_chains.")
    return(out)
  }

  n_nonempty <- sum(vapply(as.list(rd_out[["acyl_chains"]]), function(v) length(v) > 0, logical(1)))
  n_spb <- if ("sphingoid_bases" %in% colnames(rd_out)) {
    sum(vapply(as.list(rd_out[["sphingoid_bases"]]), function(v) length(v) > 0, logical(1)))
  } else {
    0L
  }
  message(
    "[INFO] Acyl-chain annotation: ",
    n_nonempty, "/", nrow(rd_out),
    " features annotated using ", basename(rules_path),
    " (lipid column: ", lipid_col, ").",
    if (n_spb > 0) paste0(" Sphingoid bases captured for ", n_spb, " features.") else ""
  )
  out
}

# ============================================================
# Generic (column-name based): wide + LIPID MAPS ID / Ontology -> SummarizedExperiment
# - measurement columns are ALWAYS: setdiff(names(assay_df), c(sample_id_col, class_col))
# ============================================================
.build_lipidomics_se_generic_cols <- function(
    assay_df,
    feature_df,
    sample_id_col,
    sample_class_col = NULL,
    feature_name_col,
    ontology_col = NULL,
    assay_name = "abundance",
    lipidmaps_col = NULL,
    label_col = feature_name_col
) {
  stopifnot(is.data.frame(assay_df), is.data.frame(feature_df))

  if (!requireNamespace("SummarizedExperiment", quietly = TRUE)) stop("Please install 'SummarizedExperiment'.")
  if (!requireNamespace("S4Vectors", quietly = TRUE)) stop("Please install 'S4Vectors'.")

  if (is.null(sample_id_col) || !nzchar(sample_id_col) || !(sample_id_col %in% names(assay_df))) {
    stop("sample_id_col is invalid (not found in assay_df).")
  }
  if (!is.null(sample_class_col) && nzchar(sample_class_col) && !(sample_class_col %in% names(assay_df))) {
    stop("sample_class_col is invalid (not found in assay_df).")
  }

  if (is.null(feature_name_col) || !nzchar(feature_name_col) || !(feature_name_col %in% names(feature_df))) {
    stop("feature_name_col is invalid (not found in feature_df).")
  }
  if (is.null(label_col) || !nzchar(label_col) || !label_col %in% names(feature_df)) {
    stop("Select a display label column in the feature CSV.")
  }
  has_ontology <- !is.null(ontology_col) && nzchar(ontology_col)
  has_lipidmaps <- !is.null(lipidmaps_col) && nzchar(lipidmaps_col)
  if (!has_ontology && !has_lipidmaps) {
    stop("Select a LIPID MAPS ID column or an Ontology column in the feature CSV.")
  }
  for (column in c(ontology_col, lipidmaps_col)) {
    if (nzchar(column) && !column %in% names(feature_df)) stop("Annotation column not found in feature_df: ", column)
  }
  if (has_ontology && has_lipidmaps && identical(ontology_col, lipidmaps_col)) {
    stop("Select different columns for LIPID MAPS ID and Ontology.")
  }

  exclude_cols <- c(sample_id_col, sample_class_col)
  exclude_cols <- exclude_cols[!is.null(exclude_cols) & nzchar(exclude_cols)]
  value_cols <- setdiff(names(assay_df), exclude_cols)

  if (!length(value_cols)) {
    stop("No measurement columns left after excluding sample_id/class. Check your assay CSV.")
  }

  sample_ids <- as.character(assay_df[[sample_id_col]])
  if (any(!nzchar(sample_ids))) stop("Some sample_id values are empty.")
  if (anyDuplicated(sample_ids)) stop("Duplicated sample_id values were found in assay CSV. Make them unique.")

  sample_classes <- if (!is.null(sample_class_col) && nzchar(sample_class_col)) {
    as.character(assay_df[[sample_class_col]])
  } else {
    rep(NA_character_, length(sample_ids))
  }

  assay_data <- assay_df[, value_cols, drop = FALSE]
  assay_mat_wide <- as.matrix(
    data.frame(
      lapply(assay_data, function(x) suppressWarnings(as.numeric(x))),
      check.names = FALSE
    )
  )
  rownames(assay_mat_wide) <- sample_ids
  colnames(assay_mat_wide) <- value_cols

  if (all(is.na(assay_mat_wide))) {
    stop("All measurement values are NA after numeric conversion. Check your CSV.")
  }

  assay_mat <- t(assay_mat_wide)

  col_data <- S4Vectors::DataFrame(
    sample_id = sample_ids,
    class     = sample_classes
  )
  rownames(col_data) <- sample_ids

  feature_names <- value_cols

  rd <- S4Vectors::DataFrame(
    `Metabolite name` = feature_names,
    Ontology          = rep(NA_character_, length(feature_names)),
    check.names       = FALSE
  )

  fn_vec  <- as.character(feature_df[[feature_name_col]])
  if (anyNA(fn_vec) || any(!nzchar(trimws(fn_vec))) || anyDuplicated(fn_vec)) {
    stop("Feature keys must be non-empty and unique in the feature CSV.")
  }

  idx <- match(feature_names, fn_vec)
  hit <- !is.na(idx)
  labels <- trimws(as.character(feature_df[[label_col]])[idx])
  if (anyNA(labels) || any(!nzchar(labels))) {
    stop("Every assay feature must have a matching non-empty display label in the feature CSV.")
  }
  rd$feature_id <- feature_names
  rd$label <- labels
  rd[["Metabolite name"]] <- labels
  if (has_ontology) rd$Ontology[hit] <- as.character(feature_df[[ontology_col]])[idx[hit]]
  if (has_lipidmaps) {
    rd$LIPIDMAPS_ID <- rep(NA_character_, length(feature_names))
    rd$LIPIDMAPS_ID[hit] <- as.character(feature_df[[lipidmaps_col]])[idx[hit]]
  }

  rd$subclass <- .mslm_pathway_feature_classes(as.data.frame(rd))

  # Keep stable assay keys even when different features share a display label.
  rownames(rd) <- feature_names

  SummarizedExperiment::SummarizedExperiment(
    assays  = setNames(list(assay_mat), assay_name),
    rowData = rd,
    colData = col_data
  )
}

# ============================================================
# Minimal preflight check for an MS-DIAL alignment CSV
# ============================================================
.check_msdial_csv <- function(path, annotation_cols = NULL, header_rows = NULL, data_start_row = NULL) {
  tryCatch({
    layout <- .detect_msdial_layout(path, annotation_cols, header_rows, data_start_row)
    required <- c("Metabolite name", "Average Rt(min)", "Average Mz", "Adduct type", "Alignment ID")
    missing <- setdiff(required, layout$column_names[layout$annotation_cols])
    if (length(missing)) stop("Missing required columns: ", paste(missing, collapse = ", "))
    list(ok = TRUE, reasons = character(), layout = layout)
  }, error = function(e) list(ok = FALSE, reasons = conditionMessage(e)))
}

# ---------------- UI ----------------
#' @export
mod_upload_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    shiny::h3("Step 1: Upload data"),

    shiny::navlistPanel(
      widths = c(2, 10),

      # ---- Page 1: Upload lipidome data ----
      shiny::tabPanel(
        "1) Upload lipidome data",

        shiny::div(
          style = "background:#f8f9fa;border:1px solid #e5e7eb;border-radius:10px;padding:18px;margin-bottom:16px;",
          shiny::h2("Welcome to MSLipidMapper"),
          shiny::p("MSLipidMapper supports pathway-based exploration of lipidomics and multi-omics data."),
          shiny::h3("What you can do"),
          shiny::tags$ul(
            shiny::tags$li("Import lipidomics data as the primary input."),
            shiny::tags$li("Optionally add other omics layers (e.g., gene expression) for integrated analysis."),
            shiny::tags$li("Explore results with interactive plots and pathway-based views.")
          ),
          shiny::tags$div(
            style = "margin-top:12px;text-align:right;color:#6b7280;font-size:12px;",
            "Ver. 1.20261223"
          )
        ),

        shiny::fluidRow(
          shiny::column(
            width = 3,
            shiny::radioButtons(
              ns("lipid_format"),
              "Lipidomics data format",
              choices = c(
                "MS-DIAL alignment CSV"     = "msdial",
                "mzTab-M"                   = "mztab_m",
                "Generic (wide + LIPID MAPS ID / Ontology)" = "generic"
              ),
              selected = "msdial"
            )
          ),
          shiny::column(
            width = 9,

            shiny::conditionalPanel(
              condition = sprintf("input['%s'] == 'msdial'", ns("lipid_format")),
              shiny::fluidRow(
                shiny::column(
                  width = 3,
                  shiny::helpText("Upload an MS-DIAL Alignment CSV."),
                  shiny::fileInput(
                    ns("file"), NULL, accept = ".csv",
                    buttonLabel = "Browse...", placeholder = "No file selected"
                  )
                ),
                shiny::column(
                  width = 2,
                  style = "margin-top: 35px;",
                  shiny::actionButton(ns("build"), "Submit (MS-DIAL)", class = "btn btn-primary")
                )
              )
            ),

            shiny::conditionalPanel(
              condition = sprintf("input['%s'] == 'mztab_m'", ns("lipid_format")),
              shiny::fluidRow(
                shiny::column(
                  width = 5,
                  shiny::helpText("Upload an mzTab-M file."),
                  shiny::fileInput(
                    ns("mztab_file"), NULL, accept = c(".mztab", ".mzTab"),
                    buttonLabel = "Browse...", placeholder = "No file selected"
                  )
                ),
                shiny::column(
                  width = 2,
                  style = "margin-top: 35px;",
                  shiny::actionButton(ns("build_mztab"), "Submit (mzTab-M)", class = "btn btn-primary")
                )
              )
            ),

            shiny::conditionalPanel(
              condition = sprintf("input['%s'] == 'generic'", ns("lipid_format")),

              shiny::div(
                style = "margin-bottom:10px; padding:10px; border:1px solid #fde68a; background:#fffbeb; border-radius:10px;",
                shiny::tags$b("Generic input requires feature keys, display labels, and LIPID MAPS IDs or Ontology labels. "),
                shiny::span("LIPID MAPS IDs are recommended for Generic input. Ontology is optional and takes priority when supplied. You can create Ontology labels in Utility -> Ontology builder."),
                shiny::div(
                  style = "margin-top:8px;",
                  shiny::actionButton(
                    ns("go_ontology_builder"),
                    "Go to Ontology builder",
                    icon = shiny::icon("table"),
                    class = "btn btn-warning btn-sm"
                  )
                )
              ),

              shiny::fluidRow(
                shiny::column(
                  width = 6,
                  shinydashboard::box(
                    width = 12, status = "primary", solidHeader = TRUE,
                    title = "Assay CSV (wide: samples x lipids)",
                    shiny::fileInput(ns("generic_assay_file"), "Assay CSV", accept = ".csv"),
                    shiny::uiOutput(ns("generic_assay_col_ui")),
                    shiny::tags$hr(),
                    shiny::helpText("Measurement columns are automatically: all columns except sample_id/class.")
                  )
                ),
                shiny::column(
                  width = 6,
                  shinydashboard::box(
                    width = 12, status = "primary", solidHeader = TRUE,
                    title = "Feature annotations (LIPID MAPS ID / Ontology)",
                    shiny::fileInput(ns("generic_feature_file"), "Feature annotation CSV", accept = ".csv"),
                    shiny::uiOutput(ns("generic_feature_col_ui")),
                    shiny::tags$hr(),
                    shiny::helpText("Provide a feature key matching each assay column, a display label (e.g. PC 16:0_18:1), and a LIPID MAPS ID or Ontology. The key and label may use the same column. Labels are used in feature plots; IDs are retained for pathway mapping.")
                  )
                )
              ),

              shiny::div(
                style = "margin-top: 10px;",
                shiny::actionButton(ns("build_generic"), "Submit (Generic)", class = "btn btn-primary")
              )
            )
          )
        ),

        shiny::hr(),
        shiny::fluidRow(
          shiny::column(
            width = 12,
            shiny::h4("Summary (analysis samples)"),
            shiny::htmlOutput(ns("summary_html")),
            shiny::br()
          )
        ),
        shiny::hr()
      ),

      # ---- Page 2: Edit & Select Samples ----
      shiny::tabPanel(
        "2) Edit & Select Samples",
        shiny::div(
          class = "mslm-sample-workspace",
          shiny::tags$style(shiny::HTML("
            .mslm-sample-workspace .tab-content { padding-top: 12px; }
            .mslm-sample-workspace .nav-tabs > li > a { padding: 12px 20px; }
            .mslm-sample-workspace pre { white-space: pre-wrap; overflow-wrap: anywhere; }
            .mslm-sample-workspace .handsontable td.mslm-pending-cell {
              background: #fff0b3 !important; color: #172432 !important;
              box-shadow: inset 0 -2px 0 #a86400;
            }
            .mslm-sample-workspace .btn { white-space: normal; max-width: 100%; }
          ")),
          shiny::h3("Samples & metadata"),
          shiny::p("Review samples, import metadata, and choose which samples to include in analysis."),
              shiny::p("Edit class or metadata directly. Select 'use' for samples to include, then apply your changes."),
              shiny::fluidRow(
                shinydashboard::box(
                  width = 12, title = "All samples", solidHeader = TRUE,
                  status = "primary", collapsible = TRUE,
                  shiny::uiOutput(ns("class_source_ui")),
                  rhandsontable::rHandsontableOutput(ns("cd_hot"), height = 440)
                )
              ),
              shiny::div(
                style = "margin: 12px 0 18px;",
                shiny::actionButton(ns("apply_edits"), "Apply changes to analysis", class = "btn btn-primary", disabled = "disabled",
                                    title = "Edit the table to enable this button"),
                shiny::div(id = ns("sample_pending_notice"), role = "status",
                           `aria-live` = "polite", style = "margin-top:10px;")
              ),
          shiny::tabsetPanel(
            id = ns("sample_workspace_tab"),
            shiny::tabPanel(
              "Import metadata", value = "metadata", shiny::br(),
              shiny::fluidRow(
shinydashboard::box(
              width = 12,
              title = "Import sample metadata file (CSV/TSV)",
              solidHeader = TRUE,
              status = "primary",
              collapsible = TRUE,
              shiny::fluidRow(
                shiny::column(
                  width = 4,
                  shiny::radioButtons(
                    ns("class_sep"), "Separator",
                    c(CSV = ",", TSV = "\t"), inline = TRUE
                  ),
                  shiny::fileInput(
                    ns("class_file"),
                    "Sample metadata file",
                    accept = c(".csv", ".tsv", ".txt")
                  ),
                  shiny::uiOutput(ns("class_colpick_ui")),
                  shiny::actionButton(
                    ns("apply_class_map"),
                    "Apply sample metadata",
                    class = "btn-info"
                  ),
                  shiny::br(),
                  shiny::helpText("Required: one sample ID column and one primary grouping column. Other columns are also merged into colData."),
                  shiny::helpText("Applying sample metadata preserves the current 'use' checkbox/filter state."),
                  shiny::br(),
                  shiny::verbatimTextOutput(ns("class_import_msg"))
                ),
                shiny::column(
                  width = 8,
                  shiny::div(
                    style = "width:100%; max-height:420px; overflow:auto;",
                    shiny::tableOutput(ns("class_preview"))
                  )
                )
              )
            )
              )
            ),
            shiny::tabPanel(
              "Filter by class", value = "filter", shiny::br(),
              shiny::fluidRow(
shinydashboard::box(
              width = 12,
              title = "Class filter",
              solidHeader = TRUE,
              status = "primary",
              collapsible = TRUE,
              shiny::fluidRow(
                shiny::column(
                  width = 7,
                  rhandsontable::rHandsontableOutput(ns("class_use_hot"), height = 300)
                ),
                shiny::column(
                  width = 5,
                  shiny::helpText(
                    "Each row corresponds to one class.\n",
                    "Edit 'use_class' (TRUE/FALSE) and click the button\n",
                    "to update colData$use for all samples in each class."
                  ),
                  shiny::br(),
                  shiny::actionButton(
                    ns("apply_class_use"),
                    "Apply class filter",
                    class = "btn btn-primary",
                    style = "white-space:normal;"
                  )
                )
              )
            )
              )
            )
          ),
              shiny::fluidRow(
                shinydashboard::box(
                  width = 12, title = "Analysis samples (selected)", solidHeader = TRUE,
                  status = "primary", collapsible = TRUE, collapsed = TRUE,
                  rhandsontable::rHandsontableOutput(ns("cd_hot_selected"), height = 360)
                )
              ),
          shiny::fluidRow(
            shinydashboard::box(
              width = 12, title = "Feature annotations (preview)",
              solidHeader = TRUE, collapsible = TRUE, collapsed = TRUE,
              rhandsontable::rHandsontableOutput(ns("rd_hot"), height = 300)
            )
          )
        )
      ),
      # ---- Page 3: Transcriptome ----
      shiny::tabPanel(
        "3) Upload multiomics data",
        shiny::helpText("Upload a multiomics data table. Must contain a 'GeneID' column."),
        shiny::fluidRow(
          shiny::column(
            width = 6,
            shiny::fileInput(ns("tx_file"), "multiomics CSV", accept = ".csv")
          ),
          shiny::column(
            width = 3,
            shiny::div(
              style = "margin-top: 25px;",
              shiny::actionButton(ns("tx_build"), "Submit multiomics data", class = "btn btn-primary")
            )
          ),
          shiny::column(
            width = 3,
            shiny::h4("Summary"),
            shiny::htmlOutput(ns("tx_summary_html"))
          )
        ),
        shiny::br(),
        shiny::hr(),
        shiny::h4("Sample table (multiomics data)"),
        rhandsontable::rHandsontableOutput(ns("tx_col_preview"), height = 220),
        shiny::br(),
        shiny::h4("Preview"),
        rhandsontable::rHandsontableOutput(ns("tx_row_preview"), height = 240)
      )
    )
  )
}

# ---------------- Server ----------------
#' @export
mod_upload_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    se_full_r   <- shiny::reactiveVal(NULL)
    se_sel_r    <- shiny::reactiveVal(NULL)
    se_tx_r     <- shiny::reactiveVal(NULL)
    se_tx_raw_r <- shiny::reactiveVal(NULL)

    .update_selected_from_use <- function(se_full) {
      cd0 <- as.data.frame(SummarizedExperiment::colData(se_full))
      if (!"use" %in% colnames(cd0)) {
        return(se_full)
      }

      keep <- rownames(cd0)[which(cd0$use %in% TRUE)]
      if (length(keep) == 0L) {
        shiny::showNotification(
          "No samples selected (use == TRUE is 0). Analysis SE falls back to all samples.",
          type = "warning"
        )
        return(se_full)
      }

      se_full[, keep, drop = FALSE]
    }

    .sync_tx_with_lipid <- function(se_tx_raw, se_lip, notify_no_overlap = FALSE) {
      if (is.null(se_tx_raw)) return(NULL)
      if (is.null(se_lip)) return(se_tx_raw)

      tx_ids  <- colnames(SummarizedExperiment::assay(se_tx_raw, "abundance"))
      lip_ids <- colnames(SummarizedExperiment::assay(se_lip, "abundance"))
      keep    <- intersect(lip_ids, tx_ids)

      if (length(keep) == 0L) {
        if (isTRUE(notify_no_overlap)) {
          shiny::showNotification(
            "No overlapping samples between Lipidomics and multiomics data after lipidomics update.",
            type = "warning",
            duration = 6
          )
        }
        return(se_tx_raw[, 0, drop = FALSE])
      }

      keep_ordered <- lip_ids[lip_ids %in% keep]
      se_tx_new <- se_tx_raw[, keep_ordered, drop = FALSE]

      cd_tx <- as.data.frame(SummarizedExperiment::colData(se_tx_new))
      if (!"sample_id" %in% names(cd_tx)) cd_tx$sample_id <- rownames(cd_tx)
      cd_tx$sample_id <- as.character(cd_tx$sample_id)
      rownames(cd_tx) <- cd_tx$sample_id
      cd_tx <- cd_tx[keep_ordered, , drop = FALSE]

      cd_lip <- as.data.frame(SummarizedExperiment::colData(se_lip))
      if (!"sample_id" %in% names(cd_lip)) cd_lip$sample_id <- rownames(cd_lip)
      cd_lip$sample_id <- as.character(cd_lip$sample_id)
      rownames(cd_lip) <- cd_lip$sample_id
      cd_lip <- cd_lip[keep_ordered, , drop = FALSE]

      if (!"class" %in% names(cd_lip)) cd_lip$class <- NA_character_

      shared_cols <- union(names(cd_tx), names(cd_lip))
      shared_cols <- unique(c(
        intersect(c("sample_id", "class", "use"), shared_cols),
        setdiff(shared_cols, c("sample_id", "class", "use"))
      ))

      for (nm in setdiff(shared_cols, names(cd_tx))) {
        cd_tx[[nm]] <- NA
      }
      for (nm in setdiff(shared_cols, names(cd_lip))) {
        cd_lip[[nm]] <- NA
      }

      cd_tx <- cd_tx[, shared_cols, drop = FALSE]
      cd_lip <- cd_lip[rownames(cd_tx), shared_cols, drop = FALSE]

      for (nm in setdiff(shared_cols, "sample_id")) {
        cd_tx[[nm]] <- cd_lip[[nm]]
      }

      SummarizedExperiment::colData(se_tx_new) <-
        S4Vectors::DataFrame(cd_tx, row.names = cd_tx$sample_id)

      se_tx_new
    }

    generic_assay_df <- shiny::reactive({
      req(input$generic_assay_file)
      df <- try(
        utils::read.csv(
          input$generic_assay_file$datapath,
          header = TRUE,
          check.names = FALSE,
          stringsAsFactors = FALSE
        ),
        silent = TRUE
      )
      shiny::validate(shiny::need(!inherits(df, "try-error") && is.data.frame(df), "Failed to read assay CSV."))
      shiny::validate(shiny::need(ncol(df) >= 2, "Assay CSV must have at least 2 columns."))
      df
    })

    generic_feature_df <- shiny::reactive({
      req(input$generic_feature_file)
      df <- try(
        utils::read.csv(
          input$generic_feature_file$datapath,
          header = TRUE,
          check.names = FALSE,
          stringsAsFactors = FALSE
        ),
        silent = TRUE
      )
      shiny::validate(shiny::need(!inherits(df, "try-error") && is.data.frame(df), "Failed to read feature CSV."))
      shiny::validate(shiny::need(ncol(df) >= 2, "Feature annotation CSV must have at least 2 columns."))
      df
    })

    output$generic_assay_col_ui <- shiny::renderUI({
      df <- generic_assay_df()
      cols <- names(df)

      default_sample <- if ("sample_id" %in% cols) "sample_id" else cols[1]
      default_class  <- if ("class" %in% cols) "class" else ""

      shiny::tagList(
        shiny::selectInput(
          ns("generic_sample_id_colname"),
          "Sample ID column",
          choices = cols,
          selected = default_sample
        ),
        shiny::selectInput(
          ns("generic_sample_class_colname"),
          "Class column (optional)",
          choices = c("- none -" = "", stats::setNames(cols, cols)),
          selected = default_class
        )
      )
    })

    output$generic_feature_col_ui <- shiny::renderUI({
      df <- generic_feature_df()
      cols <- names(df)

      lower_cols <- tolower(cols)
      default_name <- if (any(lower_cols %in% c("lipid", "lipid_name", "metabolite", "metabolite name", "metabolite.name", "name"))) {
        cols[which(lower_cols %in% c("lipid", "lipid_name", "metabolite", "metabolite name", "metabolite.name", "name"))[1]]
      } else {
        cols[1]
      }
      key_hits <- cols[lower_cols %in% c("feature_id", "feature_key", "feature", "id")]
      if (length(key_hits)) default_name <- key_hits[1]
      label_hits <- cols[lower_cols %in% c("label", "display_label", "display_name")]
      default_label <- if (length(label_hits)) label_hits[1] else default_name
      default_ont <- if ("Ontology" %in% cols) {
        "Ontology"
      } else if ("ontology" %in% cols) {
        "ontology"
      } else {
        ""
      }
      id_key <- gsub("[^a-z0-9]", "", tolower(cols))
      id_hits <- cols[id_key %in% c("lipidmaps", "lipidmapsid", "lmid", "lipidmapsclassid",
        "optgloballipidmaps", "optgloballipidmapsid", "databaseidentifier")]
      default_id <- if (length(id_hits)) id_hits[1] else ""

      shiny::tagList(
        shiny::selectInput(
          ns("generic_feature_name_colname"),
          "Feature key column (matches assay column names)",
          choices = cols,
          selected = default_name
        ),
        shiny::selectInput(
          ns("generic_label_colname"),
          "Display label column (required)",
          choices = cols,
          selected = default_label
        ),
        shiny::selectInput(
          ns("generic_lipidmaps_colname"),
          "LIPID MAPS ID column (recommended)",
          choices = c("- none -" = "", stats::setNames(cols, cols)),
          selected = default_id
        ),
        shiny::selectInput(
          ns("generic_ontology_colname"),
          "Ontology column (optional; takes priority)",
          choices = c("- none -" = "", stats::setNames(cols, cols)),
          selected = default_ont
        )
      )
    })

    shiny::observeEvent(input$build, {
      req(input$file)
      if (!identical(input$lipid_format, "msdial")) return()

      path <- input$file$datapath

      chk <- .check_msdial_csv(path)
      if (!isTRUE(chk$ok)) {
        shiny::showModal(
          shiny::modalDialog(
            title = "File format error",
            easyClose = TRUE,
            footer = shiny::modalButton("OK"),
            shiny::p("This file does not look like an MS-DIAL alignment table with the expected format."),
            shiny::hr(),
            shiny::p(chk$reasons)
          )
        )
        return(invisible(NULL))
      }

      se <- try(
        .read_msdial_se(path, chk$layout),
        silent = TRUE
      )

      if (inherits(se, "try-error")) {
        shiny::showModal(
          shiny::modalDialog(
            title = "Failed to build SE",
            easyClose = TRUE,
            footer = shiny::modalButton("OK"),
            shiny::p("An error occurred while parsing the file:"),
            shiny::code(as.character(se))
          )
        )
        return(invisible(NULL))
      }

      if (!methods::is(se, "SummarizedExperiment") ||
          !"abundance" %in% SummarizedExperiment::assayNames(se)) {
        shiny::showNotification("Invalid SummarizedExperiment structure.", type = "error")
        return(invisible(NULL))
      }

      cd <- as.data.frame(SummarizedExperiment::colData(se))
      if (!"sample_id" %in% names(cd)) cd$sample_id <- rownames(cd)
      if (!"class" %in% names(cd)) cd$class <- NA_character_

      shiny::showNotification(sprintf(
        "MS-DIAL: %d annotation columns, %d samples, %d classes, %d summary columns excluded.",
        length(chk$layout$annotation_cols), ncol(se), length(unique(cd$class)),
        length(chk$layout$summary_cols)), duration = 10)

      default_off <- c("Blank", "Quality control", "QC")
      cd$use <- !(cd$class %in% default_off)

      others <- setdiff(colnames(cd), c("sample_id", "class", "use"))
      cd <- cd[, c("sample_id", "class", "use", others), drop = FALSE]
      SummarizedExperiment::colData(se) <- S4Vectors::DataFrame(cd, row.names = cd$sample_id)

      se <- .add_acyl_chains_if_available(se)

      se_full_r(se)
      se_sel_r(.update_selected_from_use(se))

      shiny::showNotification("SE built successfully (MS-DIAL).", type = "message")
    })

    shiny::observeEvent(input$build_mztab, {
      if (!identical(input$lipid_format, "mztab_m")) return()
      req(input$mztab_file)

      path <- input$mztab_file$datapath
      parsed <- try(
        mztab_to_se(
          filename = path,
          identifier = "name",
          verbose = FALSE
        ),
        silent = TRUE
      )

      if (inherits(parsed, "try-error")) {
        shiny::showModal(
          shiny::modalDialog(
            title = "Failed to read mzTab-M",
            easyClose = TRUE,
            footer = shiny::modalButton("OK"),
            shiny::p("An error occurred while parsing the mzTab-M file:"),
            shiny::code(as.character(parsed))
          )
        )
        return(invisible(NULL))
      }

      se <- try(
        mztab_se_to_lipidomics_se(parsed, verbose = FALSE),
        silent = TRUE
      )

      if (inherits(se, "try-error")) {
        shiny::showModal(
          shiny::modalDialog(
            title = "Failed to build SE from mzTab-M",
            easyClose = TRUE,
            footer = shiny::modalButton("OK"),
            shiny::p("The mzTab-M file was read, but conversion to the MSLipidMapper structure failed:"),
            shiny::code(as.character(se))
          )
        )
        return(invisible(NULL))
      }

      if (!methods::is(se, "SummarizedExperiment") ||
          !"abundance" %in% SummarizedExperiment::assayNames(se)) {
        shiny::showNotification("Invalid SummarizedExperiment structure (mzTab-M).", type = "error")
        return(invisible(NULL))
      }

      cd <- as.data.frame(SummarizedExperiment::colData(se))
      if (!"sample_id" %in% names(cd)) cd$sample_id <- rownames(cd)
      if (!"class" %in% names(cd)) cd$class <- NA_character_

      default_off <- c("Blank", "Quality control", "QC")
      cd$use <- !(cd$class %in% default_off)

      lead <- intersect(c("sample_id", "class", "class_source", "use"), colnames(cd))
      others <- setdiff(colnames(cd), lead)
      cd <- cd[, c(lead, others), drop = FALSE]
      SummarizedExperiment::colData(se) <- S4Vectors::DataFrame(cd, row.names = cd$sample_id)

      se <- .add_acyl_chains_if_available(se)

      se_full_r(se)
      se_sel_r(.update_selected_from_use(se))

      rd <- as.data.frame(SummarizedExperiment::rowData(se))
      ontology_n <- if ("subclass" %in% names(rd)) {
        sum(!(is.na(rd$subclass) | rd$subclass == "" | rd$subclass == "Unknown"))
      } else {
        0L
      }
      used <- parsed$identifier_used %||% "name"
      shiny::showNotification(
        sprintf(
          "mzTab-M loaded: %d features, %d samples, %d classified; identifier=%s.",
          nrow(se), ncol(se), ontology_n, used
        ),
        type = "message",
        duration = 7
      )
    })

    shiny::observeEvent(input$build_generic, {
      if (!identical(input$lipid_format, "generic")) return()
      req(input$generic_assay_file, input$generic_feature_file)

      assay_df   <- generic_assay_df()
      feature_df <- generic_feature_df()

      req(input$generic_sample_id_colname)
      req(input$generic_feature_name_colname, input$generic_label_colname)

      sample_id_col <- input$generic_sample_id_colname
      class_col <- input$generic_sample_class_colname %||% ""
      if (!nzchar(class_col)) class_col <- NULL

      se <- try(
        .build_lipidomics_se_generic_cols(
          assay_df         = assay_df,
          feature_df       = feature_df,
          sample_id_col    = sample_id_col,
          sample_class_col = class_col,
          feature_name_col = input$generic_feature_name_colname,
          ontology_col     = input$generic_ontology_colname,
          lipidmaps_col    = input$generic_lipidmaps_colname,
          label_col        = input$generic_label_colname,
          assay_name       = "abundance"
        ),
        silent = TRUE
      )

      if (inherits(se, "try-error")) {
        shiny::showModal(
          shiny::modalDialog(
            title = "Failed to build SE (Generic)",
            easyClose = TRUE,
            footer = shiny::modalButton("OK"),
            shiny::p("An error occurred while parsing generic lipidomics files:"),
            shiny::code(as.character(se))
          )
        )
        return(invisible(NULL))
      }

      if (!methods::is(se, "SummarizedExperiment") ||
          !"abundance" %in% SummarizedExperiment::assayNames(se)) {
        shiny::showNotification("Invalid SummarizedExperiment structure (Generic).", type = "error")
        return(invisible(NULL))
      }

      cd <- as.data.frame(SummarizedExperiment::colData(se))
      if (!"sample_id" %in% names(cd)) cd$sample_id <- rownames(cd)
      if (!"class" %in% names(cd)) cd$class <- NA_character_

      default_off <- c("Blank", "Quality control", "QC")
      cd$use <- !(cd$class %in% default_off)

      others <- setdiff(colnames(cd), c("sample_id", "class", "use"))
      cd <- cd[, c("sample_id", "class", "use", others), drop = FALSE]
      SummarizedExperiment::colData(se) <- S4Vectors::DataFrame(cd, row.names = cd$sample_id)

      se <- .add_acyl_chains_if_available(se)

      se_full_r(se)
      se_sel_r(.update_selected_from_use(se))

      shiny::showNotification("SE built successfully (Generic).", type = "message")
    })

    output$summary_html <- shiny::renderUI({
      se_sel  <- se_sel_r()
      se_full <- se_full_r()
      se <- se_sel %||% se_full
      if (is.null(se)) return(shiny::HTML("<em>No data loaded.</em>"))

      sx <- .summarize_se(se, assay_name = "abundance", group_col = "class")
      htmltools::tagList(
        .render_kpi_cards(sx),
        if (length(sx$warnings)) {
          htmltools::tags$div(
            style = "margin-top:8px;color:#b45309;background:#fffbeb;border:1px solid #f59e0b;border-radius:8px;padding:8px;",
            htmltools::tags$strong("Warnings: "),
            htmltools::tags$ul(lapply(sx$warnings, htmltools::tags$li))
          )
        }
      )
    })

    # Sample metadata columns that can provide `class` (e.g. mzTab-M
    # study_variable_group factors and sample custom parameters).
    .class_source_choices <- function(cd) {
      cols <- setdiff(colnames(cd), c("sample_id", "class", "use", "class_source", "mz_sample_col"))
      cols[vapply(cols, function(nm) {
        v <- cd[[nm]]
        (is.atomic(v) || is.factor(v)) && any(!is.na(v) & nzchar(as.character(v)))
      }, logical(1))]
    }

    output$class_source_ui <- shiny::renderUI({
      se_full <- se_full_r()
      req(se_full)
      cd <- as.data.frame(SummarizedExperiment::colData(se_full))
      choices <- .class_source_choices(cd)
      if (length(choices) < 2) return(NULL)
      # Preselect the metadata most samples currently use.
      current <- if ("class_source" %in% names(cd)) {
        tab <- sort(table(as.character(cd$class_source)), decreasing = TRUE)
        names(tab)[names(tab) %in% choices][1]
      } else character(0)
      current <- current[!is.na(current)]
      shiny::div(
        style = "display:flex; flex-wrap:wrap; align-items:flex-end; gap:12px; margin-bottom:10px;",
        shiny::div(
          style = "min-width:260px;",
          shiny::selectInput(
            ns("class_source_all"),
            "Metadata used as class",
            choices = choices,
            selected = if (length(current) == 1) current else choices[1]
          )
        ),
        shiny::div(
          style = "margin-bottom:15px;",
          shiny::actionButton(ns("apply_class_source_all"), "Use for all samples", class = "btn btn-default")
        ),
        shiny::helpText(
          style = "flex-basis:100%; margin-top:-6px;",
          "This file has several sample metadata columns. Pick one for all samples here, ",
          "or choose per sample in the 'class_source' column of the table below, then click Apply changes to analysis."
        )
      )
    })

    shiny::observeEvent(input$apply_class_source_all, {
      se_full <- se_full_r()
      req(se_full, input$class_source_all)
      cd <- as.data.frame(SummarizedExperiment::colData(se_full))
      src <- input$class_source_all
      req(src %in% colnames(cd))
      cd$class <- as.character(cd[[src]])
      cd$class_source <- src
      others <- setdiff(colnames(cd), c("sample_id", "class", "class_source", "use"))
      cd <- cd[, c("sample_id", "class", "class_source", "use", others), drop = FALSE]
      SummarizedExperiment::colData(se_full) <- S4Vectors::DataFrame(cd, row.names = cd$sample_id, check.names = FALSE)
      se_full_r(se_full)
      se_sel_r(.update_selected_from_use(se_full))
      shiny::showNotification(sprintf("class now uses '%s' for all samples.", src), type = "message")
    })

    output$cd_hot <- rhandsontable::renderRHandsontable({
      se_full <- se_full_r()
      req(se_full)

      df <- as.data.frame(SummarizedExperiment::colData(se_full))
      src_choices <- .class_source_choices(df)
      lead <- c("sample_id", "class", "use")
      if (length(src_choices) >= 2) {
        if (!"class_source" %in% names(df)) df$class_source <- NA_character_
        df$class_source <- as.character(df$class_source)
        lead <- c("sample_id", "class", "class_source", "use")
      }
      others <- setdiff(colnames(df), lead)
      df <- df[, c(lead, others), drop = FALSE]

      hot <- rhandsontable::rhandsontable(
        df,
        readOnly   = FALSE,
        rowHeaders = NULL,
        stretchH   = "all"
      ) |>
        rhandsontable::hot_col("sample_id", readOnly = TRUE) |>
        rhandsontable::hot_col("use", type = "checkbox")
      if ("class_source" %in% lead) {
        hot <- rhandsontable::hot_col(hot, "class_source", type = "dropdown", source = src_choices, strict = TRUE)
      }
      hot |>
        htmlwidgets::onRender("function(el, x) {
          var hot = HTMLWidgets.getInstance(el).hot;
          if (!hot) return;
          if (hot._mslmPendingHooks) {
            hot.removeHook('afterChange', hot._mslmPendingHooks.change);
            hot.removeHook('afterRenderer', hot._mslmPendingHooks.renderer);
            if (hot._mslmPendingHooks.derive) hot.removeHook('afterChange', hot._mslmPendingHooks.derive);
          }
          // Choosing a metadata column in class_source copies that sample's value into class.
          var headers = hot.getColHeader();
          var srcCol = headers.indexOf('class_source');
          var classCol = headers.indexOf('class');
          var derive = function(changes, source) {
            if (!changes || source === 'mslmDerive' || srcCol < 0 || classCol < 0) return;
            var updates = [];
            changes.forEach(function(ch) {
              var col = typeof ch[1] === 'number' ? ch[1] : hot.propToCol(ch[1]);
              if (col !== srcCol || ch[3] === ch[2]) return;
              var from = headers.indexOf(ch[3]);
              if (from < 0) return;
              var v = hot.getDataAtCell(ch[0], from);
              updates.push([ch[0], classCol, v == null ? '' : String(v)]);
            });
            if (updates.length) hot.setDataAtCell(updates, 'mslmDerive');
          };
          hot.addHook('afterChange', derive);
          var baseline = hot.getData().map(function(row) { return row.slice(); });
          var notice = document.getElementById(el.id.replace(/cd_hot$/, 'sample_pending_notice'));
          var button = document.getElementById(el.id.replace(/cd_hot$/, 'apply_edits'));
          function equal(a, b) {
            if (a == null || a === '') return b == null || b === '';
            return String(a) === String(b);
          }
          function changed(row, col) {
            var physicalRow = hot.toPhysicalRow ? hot.toPhysicalRow(row) : row;
            var physicalCol = hot.toPhysicalColumn ? hot.toPhysicalColumn(col) : col;
            return baseline[physicalRow] &&
              !equal(hot.getDataAtCell(row, col), baseline[physicalRow][physicalCol]);
          }
          function update() {
            var count = 0;
            for (var r = 0; r < hot.countRows(); r++) {
              for (var c = 0; c < hot.countCols(); c++) if (changed(r, c)) count++;
            }
            if (notice) {
              notice.textContent = count ? count + ' unapplied cell change(s). Highlighted changes are not yet used in analysis. Click Apply changes to analysis.' : '';
              notice.style.cssText = count ? 'margin-top:10px;padding:10px 14px;background:#fff8df;border:1px solid #c58a16;border-radius:6px;color:#654300;' : 'margin-top:10px;';
            }
            if (button) {
              button.disabled = count === 0;
              button.setAttribute('aria-disabled', count === 0 ? 'true' : 'false');
              button.setAttribute('aria-describedby', notice ? notice.id : '');
              button.title = count ? 'Apply the highlighted changes to analysis' : 'No unapplied changes';
            }
          }
          var renderer = function(td, row, col) {
            var dirty = !!changed(row, col);
            td.classList.toggle('mslm-pending-cell', dirty);
            if (dirty) td.setAttribute('title', 'Unapplied change: click Apply changes to analysis');
            else if (td.getAttribute('title') === 'Unapplied change: click Apply changes to analysis') td.removeAttribute('title');
          };
          var change = function() { update(); hot.render(); };
          hot._mslmPendingHooks = {change: change, renderer: renderer, derive: derive};
          hot.addHook('afterChange', change);
          hot.addHook('afterRenderer', renderer);
          update();
          hot.render();
        }")
    })

    output$cd_hot_selected <- rhandsontable::renderRHandsontable({
      se_sel  <- se_sel_r()
      se_full <- se_full_r()
      se <- se_sel %||% se_full
      req(se)

      cd <- as.data.frame(SummarizedExperiment::colData(se))
      if (!"sample_id" %in% names(cd)) cd$sample_id <- rownames(cd)
      others <- setdiff(colnames(cd), c("sample_id", "class", "use"))
      cd <- cd[, c("sample_id", "class", "use", others), drop = FALSE]

      rhandsontable::rhandsontable(
        cd,
        readOnly   = TRUE,
        rowHeaders = NULL,
        stretchH   = "all"
      ) |>
        rhandsontable::hot_col("sample_id", readOnly = TRUE)
    })

    output$rd_hot <- rhandsontable::renderRHandsontable({
      se_sel  <- se_sel_r()
      se_full <- se_full_r()
      se <- se_sel %||% se_full
      req(se)

      rdfull <- as.data.frame(SummarizedExperiment::rowData(se))
      n_show <- min(200, nrow(rdfull))
      df <- utils::head(rdfull, n_show)
      df$feature_id <- rownames(rdfull)[seq_len(n_show)]
      df <- df[, c("feature_id", setdiff(colnames(df), "feature_id")), drop = FALSE]

      rhandsontable::rhandsontable(
        df,
        readOnly   = TRUE,
        rowHeaders = NULL,
        stretchH   = "all"
      ) |>
        rhandsontable::hot_col("feature_id", readOnly = TRUE)
    })

    shiny::observeEvent(input$apply_edits, {
      se_full <- se_full_r()
      req(se_full)

      if (!is.null(input$cd_hot)) {
        df_cd <- rhandsontable::hot_to_r(input$cd_hot)
        others <- setdiff(colnames(df_cd), c("sample_id", "class", "use"))
        df_cd <- df_cd[, c("sample_id", "class", "use", others), drop = FALSE]
        stopifnot("sample_id" %in% names(df_cd))

        rownames(df_cd) <- df_cd$sample_id
        if ("use" %in% names(df_cd)) {
          df_cd$use <- as.logical(df_cd$use)
          df_cd$use[is.na(df_cd$use)] <- FALSE
        }

        cd0 <- as.data.frame(SummarizedExperiment::colData(se_full))
        if (!"sample_id" %in% names(cd0)) cd0$sample_id <- rownames(cd0)
        rownames(cd0) <- cd0$sample_id

        # Columns added by the table itself (e.g. class_source) are kept.
        for (nm in setdiff(colnames(df_cd), colnames(cd0))) cd0[[nm]] <- rep(df_cd[[nm]][NA_integer_], nrow(cd0))
        common_cols <- intersect(colnames(cd0), colnames(df_cd))
        cd0[rownames(df_cd), common_cols] <- df_cd[rownames(df_cd), common_cols]

        lead2 <- intersect(c("sample_id", "class", "class_source", "use"), colnames(cd0))
        others2 <- setdiff(colnames(cd0), lead2)
        cd0 <- cd0[, c(lead2, others2), drop = FALSE]

        SummarizedExperiment::colData(se_full) <-
          S4Vectors::DataFrame(cd0, row.names = cd0$sample_id)

        se_full_r(se_full)
        se_sel_r(.update_selected_from_use(se_full))
      }

      shiny::showNotification("Edits applied and analysis samples updated from 'use'.", type = "message")
    })

    output$class_use_hot <- rhandsontable::renderRHandsontable({
      se_full <- se_full_r()
      req(se_full)

      cd <- as.data.frame(SummarizedExperiment::colData(se_full))
      if (!"class" %in% names(cd)) return(NULL)

      classes <- sort(unique(cd$class))
      classes <- classes[!is.na(classes) & nzchar(classes)]
      if (!length(classes)) return(NULL)

      if ("use" %in% names(cd)) {
        class_use <- vapply(
          classes,
          function(cl) {
            vals <- cd$use[cd$class == cl]
            any(isTRUE(as.logical(vals)))
          },
          logical(1)
        )
      } else {
        class_use <- rep(TRUE, length(classes))
      }

      tbl <- data.frame(
        class     = classes,
        use_class = class_use,
        stringsAsFactors = FALSE
      )

      rhandsontable::rhandsontable(
        tbl,
        readOnly   = FALSE,
        rowHeaders = NULL,
        stretchH   = "all"
      ) |>
        rhandsontable::hot_col("class", readOnly = TRUE) |>
        rhandsontable::hot_col("use_class", type = "checkbox")
    })

    shiny::observeEvent(input$apply_class_use, {
      se_full <- se_full_r()
      req(se_full)

      if (is.null(input$class_use_hot)) {
        shiny::showNotification("No class table available.", type = "warning")
        return()
      }

      tbl <- rhandsontable::hot_to_r(input$class_use_hot)
      if (is.null(tbl) || !nrow(tbl)) {
        shiny::showNotification("Class table is empty.", type = "warning")
        return()
      }

      if (!all(c("class", "use_class") %in% names(tbl))) {
        shiny::showNotification("Class table must have 'class' and 'use_class' columns.", type = "error")
        return()
      }

      tbl$class     <- as.character(tbl$class)
      tbl$use_class <- as.logical(tbl$use_class)
      tbl$use_class[is.na(tbl$use_class)] <- FALSE

      cd <- as.data.frame(SummarizedExperiment::colData(se_full))
      if (!"class" %in% names(cd)) {
        shiny::showNotification("No 'class' column in colData.", type = "error")
        return()
      }
      if (!"sample_id" %in% names(cd)) cd$sample_id <- rownames(cd)
      rownames(cd) <- cd$sample_id

      key <- match(cd$class, tbl$class)
      cd$use <- ifelse(is.na(key), FALSE, tbl$use_class[key])

      others <- setdiff(colnames(cd), c("sample_id", "class", "use"))
      cd <- cd[, c("sample_id", "class", "use", others), drop = FALSE]

      SummarizedExperiment::colData(se_full) <-
        S4Vectors::DataFrame(cd, row.names = cd$sample_id)

      se_full_r(se_full)
      se_sel_r(.update_selected_from_use(se_full))

      shiny::showNotification(
        sprintf("Updated colData$use from class table: %d TRUE, %d FALSE.", sum(cd$use), sum(!cd$use)),
        type = "message",
        duration = 5
      )
    })

    class_df <- shiny::reactive({
      req(input$class_file)
      sep <- if (identical(input$class_sep, "\t")) "\t" else ","
      df <- try(
        utils::read.delim(
          input$class_file$datapath,
          sep = sep,
          header = TRUE,
          check.names = FALSE,
          stringsAsFactors = FALSE
        ),
        silent = TRUE
      )
      shiny::validate(shiny::need(!inherits(df, "try-error") && !is.null(df), "Failed to read class file."))
      df
    })

    output$class_colpick_ui <- shiny::renderUI({
      df <- class_df()
      req(df)
      cols <- colnames(df)

      shiny::tagList(
        shiny::selectInput(
          ns("col_sample"),
          "Column for sample_id",
          choices = cols,
          selected = if ("sample_id" %in% cols) "sample_id" else cols[1]
        ),
        shiny::selectInput(
          ns("col_class"),
          "Primary grouping column",
          choices = cols,
          selected = if ("class" %in% cols) "class" else cols[min(2, length(cols))]
        )
      )
    })

    output$class_preview <- shiny::renderTable({
      df <- class_df()
      req(df)
      utils::head(df, 8)
    }, striped = TRUE, bordered = TRUE, spacing = "xs")

    output$class_import_msg <- shiny::renderText({ "" })

    shiny::observeEvent(input$apply_class_map, {
      se_full <- se_full_r()
      req(se_full)
      df <- class_df()
      req(df)
      req(input$col_sample, input$col_class)

      class_vals <- as.character(df[[input$col_class]])
      map <- df
      colnames(map)[colnames(map) == input$col_sample] <- "sample_id"
      map$class <- class_vals
      map$sample_id <- as.character(map$sample_id)

      cd <- as.data.frame(SummarizedExperiment::colData(se_full))
      if (!"sample_id" %in% names(cd)) cd$sample_id <- rownames(cd)
      cd$sample_id <- as.character(cd$sample_id)
      rownames(cd) <- cd$sample_id

      if (any(duplicated(map$sample_id))) {
        map <- map[!duplicated(map$sample_id, fromLast = TRUE), , drop = FALSE]
      }

      key <- match(cd$sample_id, map$sample_id)
      matched <- !is.na(key)
      n_match <- sum(matched)

      # Merge all imported metadata columns so plot modules can use multiple sample classes.
      incoming_cols <- setdiff(colnames(map), "sample_id")
      for (nm in incoming_cols) {
        incoming <- map[[nm]]
        if (is.factor(incoming)) incoming <- as.character(incoming)
        if (!nm %in% colnames(cd)) {
          # Preserve the imported column type. A bare logical NA leaves text
          # fields logical when no sample matches and later breaks colour maps.
          cd[[nm]] <- rep(incoming[NA_integer_], nrow(cd))
        } else if (is.factor(cd[[nm]])) {
          cd[[nm]] <- as.character(cd[[nm]])
        }
        cd[[nm]][matched] <- incoming[key[matched]]
      }
      cd$class <- as.character(cd$class)
      cd$class[matched] <- as.character(map$class[key[matched]])
      if (input$col_class %in% colnames(cd) && input$col_class != "class") {
        if (!"class_source" %in% names(cd)) cd$class_source <- NA_character_
        cd$class_source <- as.character(cd$class_source)
        cd$class_source[matched] <- input$col_class
      }

      if (!"use" %in% names(cd)) {
        cd$use <- TRUE
      }

      others <- setdiff(colnames(cd), c("sample_id", "class", "use"))
      cd <- cd[, c("sample_id", "class", "use", others), drop = FALSE]
      SummarizedExperiment::colData(se_full) <- S4Vectors::DataFrame(cd, row.names = cd$sample_id)

      se_full_r(se_full)
      se_sel_r(.update_selected_from_use(se_full))

      not_found <- setdiff(map$sample_id, cd$sample_id)
      msg <- sprintf(
        "Mapped class to %d/%d samples. Unmatched in SE: %d",
        n_match, nrow(cd), length(not_found)
      )
      if (length(not_found)) {
        msg <- paste0(
          msg,
          "\nUnmatched sample_id (first 5): ",
          paste(utils::head(not_found, 5), collapse = ", ")
        )
      }
      output$class_import_msg <- shiny::renderText(msg)
      shiny::showNotification("Sample metadata was merged into colData without changing the current filter checkboxes.", type = "message")
    })

    shiny::observeEvent(input$tx_build, {
      req(input$tx_file)

      se_tx_raw <- try(
        {
          if (exists("load_transcriptome_se_from_symbol_ensembl", mode = "function")) {
            load_transcriptome_se_from_symbol_ensembl(
              csv_path      = input$tx_file$datapath,
              symbol_col    = 1,
              ensembl_col   = 2,
              none_tokens   = "none",
              keep_unmapped = "keep_na"
            )
          } else {
            stop("The multiomics data loader is not available.")
          }
        },
        silent = TRUE
      )

      if (inherits(se_tx_raw, "try-error")) {
        shiny::showModal(
          shiny::modalDialog(
            title = "Failed to build multiomics SE",
            easyClose = TRUE,
            footer = shiny::modalButton("OK"),
            shiny::p("An error occurred while parsing the multiomics CSV:"),
            shiny::code(as.character(se_tx_raw))
          )
        )
        return(invisible(NULL))
      }

      if (!methods::is(se_tx_raw, "SummarizedExperiment") ||
          !"abundance" %in% SummarizedExperiment::assayNames(se_tx_raw)) {
        shiny::showNotification("Invalid multiomics SE structure.", type = "error")
        return(invisible(NULL))
      }

      se_tx_raw_r(se_tx_raw)

      se_lip_sel  <- se_sel_r()
      se_lip_full <- se_full_r()
      se_lip <- se_lip_sel %||% se_lip_full

      se_tx <- .sync_tx_with_lipid(se_tx_raw, se_lip, notify_no_overlap = TRUE)

      if (!is.null(se_lip)) {
        n_keep <- ncol(SummarizedExperiment::assay(se_tx, "abundance"))
        n_drop <- ncol(SummarizedExperiment::assay(se_tx_raw, "abundance")) - n_keep
        shiny::showNotification(
          sprintf("multiomics data aligned to Lipidomics: kept %d, dropped %d.", n_keep, n_drop),
          type = "message"
        )
      } else {
        shiny::showNotification(
          "Lipidomics SE not loaded yet: multiomics data kept as-is.",
          type = "warning"
        )
      }

      se_tx_r(se_tx)
      shiny::showNotification("multiomics SE built successfully.", type = "message")
    })

    shiny::observe({
      se_tx_raw <- se_tx_raw_r()
      req(se_tx_raw)

      se_lip_sel  <- se_sel_r()
      se_lip_full <- se_full_r()
      se_lip <- se_lip_sel %||% se_lip_full

      se_tx_new <- .sync_tx_with_lipid(se_tx_raw, se_lip, notify_no_overlap = FALSE)
      se_tx_r(se_tx_new)
    })

    output$tx_summary_html <- shiny::renderUI({
      se_tx <- se_tx_r()
      if (is.null(se_tx)) return(shiny::HTML("<em>No multiomics data loaded.</em>"))

      sx <- .summarize_se(se_tx, assay_name = "abundance", group_col = "class")
      htmltools::tagList(
        .render_kpi_cards_tx(sx),
        if (length(sx$warnings)) {
          htmltools::tags$div(
            style = "margin-top:8px;color:#b45309;background:#fffbeb;border:1px solid #f59e0b;border-radius:8px;padding:8px;",
            htmltools::tags$strong("Warnings: "),
            htmltools::tags$ul(lapply(sx$warnings, htmltools::tags$li))
          )
        }
      )
    })

    output$tx_row_preview <- rhandsontable::renderRHandsontable({
      se_tx <- se_tx_r()
      req(se_tx)

      rd <- as.data.frame(SummarizedExperiment::rowData(se_tx))
      n_show <- min(200, nrow(rd))
      df <- utils::head(rd, n_show)
      df$feature_id <- rownames(rd)[seq_len(n_show)]
      df <- df[, c("feature_id", setdiff(colnames(df), "feature_id")), drop = FALSE]

      rhandsontable::rhandsontable(
        df,
        readOnly = TRUE,
        rowHeaders = NULL,
        stretchH = "all"
      )
    })

    output$tx_col_preview <- rhandsontable::renderRHandsontable({
      se_tx <- se_tx_r()
      req(se_tx)

      cd <- as.data.frame(SummarizedExperiment::colData(se_tx))
      if (!"sample_id" %in% names(cd)) cd$sample_id <- rownames(cd)
      others <- setdiff(colnames(cd), "sample_id")
      cd <- cd[, c("sample_id", others), drop = FALSE]

      rhandsontable::rhandsontable(
        cd,
        readOnly = TRUE,
        rowHeaders = NULL,
        stretchH = "all"
      )
    })

    list(
      project_export = function() list(full = se_full_r(), selected = se_sel_r() %||% se_full_r(),
                                       tx = se_tx_r(), tx_raw = se_tx_raw_r()),
      project_restore = function(state) {
        se_full_r(state$full)
        se_sel_r(state$selected)
        se_tx_raw_r(state$tx_raw)
        se_tx_r(state$tx)
      },
      se_all   = shiny::reactive(se_full_r()),
      se       = shiny::reactive(se_sel_r() %||% se_full_r()),
      se_tx    = shiny::reactive(se_tx_r()),
      ready    = shiny::reactive(!is.null(se_full_r())),
      ready_tx = shiny::reactive(!is.null(se_tx_r()))
    )
  })
}

