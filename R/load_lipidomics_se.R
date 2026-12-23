# Make feature names unique by lettering repeated names in order of appearance:
# "PC 34:1", "PC 34:1" -> "PC 34:1 A", "PC 34:1 B" (after Z: AA, AB, ...).
# Names that occur once are left unchanged.
.mslm_letter_suffix <- function(i) {
  vapply(i, function(k) {
    s <- character(0)
    while (k > 0) {
      r <- (k - 1L) %% 26L
      s <- c(LETTERS[r + 1L], s)
      k <- (k - 1L) %/% 26L
    }
    paste(s, collapse = "")
  }, character(1))
}

.mslm_unique_feature_names <- function(x) {
  x <- as.character(x)
  x[is.na(x) | !nzchar(trimws(x))] <- "NA"
  dup <- x %in% x[duplicated(x)]
  if (!any(dup)) return(x)
  idx <- stats::ave(seq_along(x), x, FUN = seq_along)
  out <- x
  out[dup] <- paste(x[dup], .mslm_letter_suffix(idx[dup]))
  # A lettered name may coincide with an existing name; fall back for those.
  make.unique(out)
}

.detect_msdial_layout <- function(path, annotation_cols = NULL, header_rows = NULL,
                                  data_start_row = NULL) {
  # Keep duplicate group names and numeric-looking sample IDs intact.
  preview <- readr::read_csv(
    path, col_names = FALSE, n_max = if (is.null(header_rows)) 32L else header_rows,
    col_types = readr::cols(.default = "c"), progress = FALSE
  )
  h <- unname(as.matrix(preview))
  if (is.null(header_rows)) {
    hits <- which(rowSums(h == "Alignment ID", na.rm = TRUE) > 0)
    if (!length(hits)) stop("Cannot locate the Alignment ID header in the first 32 rows.")
    header_rows <- hits[1L]
  }
  if (length(header_rows) != 1L || is.na(header_rows) || header_rows < 2L ||
      header_rows > nrow(h)) stop("Invalid MS-DIAL header row.")
  if (is.null(data_start_row)) data_start_row <- header_rows + 1L
  if (length(data_start_row) != 1L || is.na(data_start_row) || data_start_row <= header_rows)
    stop("Data must start after the MS-DIAL header.")

  meta <- h[seq_len(header_rows - 1L), , drop = FALSE]
  # Metadata labels occupy the last annotation column, before any sample values.
  first <- apply(meta, 1L, function(x) match(TRUE, !is.na(x) & nzchar(x)))
  auto <- is.null(annotation_cols)
  if (auto) {
    edges <- unique(first[!is.na(first)])
    if (length(edges) != 1L) stop("Cannot identify a unique MS-DIAL annotation boundary.")
    annotation_cols <- seq_len(edges)
  }
  edge <- length(annotation_cols)
  if (!identical(as.integer(annotation_cols), seq_len(length(annotation_cols))) ||
      !length(annotation_cols) || edge >= ncol(h))
    stop("Expected consecutive annotation columns starting at 1, followed by samples.")
  labels <- tolower(meta[, edge])
  find_row <- function(label) {
    i <- which(labels == label)
    if (length(i) > 1L) stop("Duplicate metadata row: ", label)
    i
  }
  cls <- find_row("class")
  type <- find_row("file type")
  injection <- find_row("injection order")
  batch <- find_row("batch id")
  # The bundled legacy table uses its first row (Year) for grouping.
  legacy <- identical(labels[1L], "year (month)") && length(find_row("class name"))
  if (auto && (!length(type) || (!length(cls) && !legacy)))
    stop("Cannot verify MS-DIAL Class and File type metadata.")
  if (!auto && !length(cls) && any(tolower(meta) == "class", na.rm = TRUE))
    stop("annotation_cols conflicts with the Class metadata boundary.")
  if (!length(cls)) cls <- 1L
  cols <- seq.int(edge + 1L, ncol(h))
  summary <- integer()
  if (length(batch)) {
    is_stat <- tolower(meta[batch, cols]) %in% c("average", "stdev")
    summary <- cols[is_stat]
    if (length(summary) && any(!is_stat[cols >= summary[1L]]))
      stop("Expected Average and Stdev columns at the end of the table.")
    cols <- cols[!is_stat]
  }
  if (!length(cols)) stop("No sample columns detected.")
  for (i in c(type, injection)) {
    if (anyNA(meta[i, cols]) || any(!nzchar(meta[i, cols])))
      stop("Missing ", labels[i], " in the sample region. Check the column layout.")
  }
  names_row <- h[header_rows, ]
  ids <- names_row[cols]
  if (anyNA(ids) || any(!nzchar(ids)) || anyDuplicated(ids))
    stop("Sample names must be non-empty and unique.")
  classes <- meta[cls, cols]
  if (all(is.na(classes) | !nzchar(classes))) stop("No sample classes found.")
  list(header_row = header_rows, data_start_row = data_start_row,
       annotation_cols = annotation_cols, sample_cols = cols, summary_cols = summary,
       class_row = cls, file_type_row = type, injection_row = injection, batch_row = batch,
       column_names = names_row, classes = classes)
}

#' MS-DIAL lipidomics CSV -> SummarizedExperiment (molecule level)
#'
#' Detects annotation, sample and summary columns from MS-DIAL metadata.
#' @param csv_path Path to MS-DIAL alignment CSV.
#' @param annotation_cols Optional leading annotation column indices.
#' @param header_rows Optional column-name row (default searches the first 32 rows).
#' @param data_start_row Optional first data row (default follows the header).
#' @return A SummarizedExperiment object with assay "abundance".
#' @export
load_lipidomics_se <- function(csv_path, annotation_cols = NULL,
                               header_rows = NULL, data_start_row = NULL) {
  layout <- .detect_msdial_layout(csv_path, annotation_cols, header_rows, data_start_row)
  .read_msdial_se(csv_path, layout)
}

.read_msdial_se <- function(csv_path, layout) {
  df <- readr::read_csv(csv_path, skip = layout$data_start_row - 1L,
                        col_names = FALSE, show_col_types = FALSE)
  if (!nrow(df) || ncol(df) != length(layout$column_names) || nrow(readr::problems(df)))
    stop("Empty data or inconsistent MS-DIAL data rows.")
  row_data <- df[, layout$annotation_cols, drop = FALSE]
  names(row_data) <- layout$column_names[layout$annotation_cols]
  assay_data <- df[, layout$sample_cols, drop = FALSE]
  sample_names <- layout$column_names[layout$sample_cols]
  sample_class_labels <- layout$classes

  # MS-DIAL may prefix molecular names with a sum composition separated by |.
  # Keep the molecular annotation in both rowData and feature IDs.
  name_cols <- intersect(c("Metabolite name", "Metabolite.name", "Name", "Title"), names(row_data))
  for (name_col in name_cols) {
    lipid_names <- as.character(row_data[[name_col]])
    has_separator <- !is.na(lipid_names) & grepl("|", lipid_names, fixed = TRUE)
    lipid_names[has_separator] <- trimws(sub("^[^|]*\\|", "", lipid_names[has_separator]))
    row_data[[name_col]] <- lipid_names
  }

  # Step 4: coerce assay to numeric matrix
  assay_matrix <- vapply(assay_data, function(x) {
    values <- suppressWarnings(as.numeric(x))
    if (any(is.na(values) & !is.na(x))) stop("Non-numeric sample abundance detected.")
    values
  }, numeric(nrow(df)))
  dim(assay_matrix) <- c(nrow(df), length(sample_names))
  colnames(assay_matrix) <- sample_names

  # Step 5: build colData with sample class labels
  has_class <- length(sample_class_labels) == length(sample_names)
  col_data <- S4Vectors::DataFrame(
    sample_id = sample_names,
    class     = if (has_class) sample_class_labels else rep(NA_character_, length(sample_names))
  )
  base::rownames(col_data) <- sample_names

  # Step 5.5: drop samples whose class is NA/blank (requested)
  keep <- !is.na(col_data$class) & nzchar(trimws(as.character(col_data$class)))
  col_data <- col_data[keep, , drop = FALSE]
  assay_matrix <- assay_matrix[, keep, drop = FALSE]

  # Step 6: construct SE (keep all original row annotations)
  se <- SummarizedExperiment::SummarizedExperiment(
    assays  = list(abundance = assay_matrix),
    rowData = S4Vectors::DataFrame(row_data, check.names = FALSE),
    colData = col_data
  )

  # Step 7: set rownames from a best-effort "Metabolite name" (fallbacks included)
  rn_source <- "Metabolite name"
  if (!rn_source %in% colnames(SummarizedExperiment::rowData(se))) {
    alt <- c("Name", "Title", "Alignment ID")
    hit <- alt[alt %in% colnames(SummarizedExperiment::rowData(se))][1]
    rn_source <- if (length(hit)) hit else colnames(SummarizedExperiment::rowData(se))[1]
  }
  base::rownames(se) <- .mslm_unique_feature_names(SummarizedExperiment::rowData(se)[[rn_source]])

  # Ensure subclass is available from ontology
  rd <- SummarizedExperiment::rowData(se)
  if ("Ontology" %in% colnames(rd)) {
    if (!"subclass" %in% colnames(rd)) rd$subclass <- as.character(rd$Ontology)
  } else {
    if (!"subclass" %in% colnames(rd)) rd$subclass <- "Unknown"
  }
  SummarizedExperiment::rowData(se) <- rd

  se
}


