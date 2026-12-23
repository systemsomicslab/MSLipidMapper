# ============================================================
# msdialSE - mzTab-M (MS-DIAL) import helpers
#
# This file provides:
#   1) read_mztab_m():
#      - Reads an mzTab-M file exported by MS-DIAL
#      - Splits the file into section-wise tables and returns them as data.frames:
#          * MTD (metadata)
#          * SMH/SML (Small Molecule header/table), if present
#          * SFH/SMF (Small Molecule Feature header/table), if present
#      - Extracts helper mappings from metadata (assay map, study_variable map)
#
#   2) mztab_to_se():
#      - Parses MS-DIAL mzTab-M and builds a base SummarizedExperiment
#
#   3) mztab_se_to_lipidomics_se():
#      - Converts the mzTab-derived SummarizedExperiment into a "lipidomics-like" SE
#        compatible with the structure of load_lipidomics_se()
#
# Notes:
# - rgoslin is OPTIONAL (Suggests). If installed, it can infer subclass when no ontology exists.
# - The conversion utilities are robust against "pick = NA" and length-mismatch replacements.
# - "chemical_name" is preferred as the primary metabolite name source when available.
# ============================================================

#' Write a SummarizedExperiment as mzTab-M
#'
#' Writes the abundance assay and the sample/feature annotations needed by
#' MSLipidMapper as an mzTab-M 2.0-M small-molecule (SML) table. Sample groups
#' are represented as study variables and lipid ontology is written to
#' `opt_global_Ontology`.
#'
#' @param se A SummarizedExperiment.
#' @param file Output path or writable connection.
#' @param assay_name Preferred assay name. The first assay is used when this
#'   name is unavailable.
#' @param sample_id_col Preferred column in `colData(se)` for sample names.
#' @param class_col Preferred column in `colData(se)` for study-variable names.
#' @param normalized_by Optional label describing the normalization method.
#'
#' @return The output path or connection, invisibly.
#' @export
write_mztab_m <- function(
    se,
    file,
    assay_name = "abundance",
    sample_id_col = "sample_id",
    class_col = "class",
    normalized_by = NULL
) {
  if (!inherits(se, "SummarizedExperiment")) {
    stop("`se` must be a SummarizedExperiment.", call. = FALSE)
  }

  assay_names <- SummarizedExperiment::assayNames(se)
  if (!length(assay_names)) stop("No assays found in SummarizedExperiment.", call. = FALSE)
  assay_index <- if (assay_name %in% assay_names) assay_name else 1L
  mat <- as.matrix(SummarizedExperiment::assay(se, assay_index))
  if (!nrow(mat) || !ncol(mat)) stop("The assay must contain features and samples.", call. = FALSE)

  cd <- as.data.frame(SummarizedExperiment::colData(se), stringsAsFactors = FALSE)
  rd <- as.data.frame(SummarizedExperiment::rowData(se), stringsAsFactors = FALSE)

  clean <- function(x, fallback = "null") {
    x <- as.character(x)
    x[is.na(x) | !nzchar(trimws(x))] <- fallback
    x <- gsub("[\t\r\n]+", " ", x)
    x
  }
  pick <- function(df, candidates, fallback) {
    hit <- candidates[candidates %in% names(df)]
    if (length(hit)) clean(df[[hit[1]]], fallback) else rep(fallback, nrow(df))
  }

  sample_names <- if (sample_id_col %in% names(cd)) {
    clean(cd[[sample_id_col]], "")
  } else {
    clean(colnames(mat), "")
  }
  missing_sample <- !nzchar(sample_names)
  sample_names[missing_sample] <- paste0("sample_", which(missing_sample))
  sample_names <- make.unique(sample_names)

  groups <- if (class_col %in% names(cd)) clean(cd[[class_col]], "Unknown") else rep("Unknown", ncol(mat))
  group_levels <- unique(groups)
  group_index <- match(groups, group_levels)

  mtd <- list(
    c("MTD", "mzTab-version", "2.0.0-M"),
    c("MTD", "mzTab-ID", paste0("MSLipidMapper-", format(Sys.time(), "%Y%m%d%H%M%S"))),
    c("MTD", "software[1]", "[,,MSLipidMapper,]"),
    c("MTD", "small_molecule-quantification_unit", "[,,abundance,]")
  )
  if (!is.null(normalized_by) && nzchar(normalized_by)) {
    mtd <- append(mtd, list(c("MTD", "comment[1]", paste0("Normalization: ", clean(normalized_by)))))
  }
  for (i in seq_len(ncol(mat))) {
    mtd <- append(mtd, list(c("MTD", sprintf("assay[%d]", i), sample_names[i])))
  }
  for (i in seq_along(group_levels)) {
    refs <- paste0("assay[", which(group_index == i), "]", collapse = "|")
    mtd <- append(mtd, list(
      c("MTD", sprintf("study_variable[%d]", i), group_levels[i]),
      c("MTD", sprintf("study_variable[%d]-assay_refs", i), refs),
      c("MTD", sprintf("study_variable[%d]-description", i), group_levels[i])
    ))
  }

  matrix_row_names <- rownames(mat)
  if (is.null(matrix_row_names)) matrix_row_names <- paste0("feature_", seq_len(nrow(mat)))
  feature_names <- pick(rd, c("Metabolite name", "chemical_name"), "null")
  missing_feature <- feature_names == "null"
  feature_names[missing_feature] <- clean(matrix_row_names[missing_feature], "null")
  ontology <- pick(rd, c("opt_global_Ontology", "Ontology", "subclass"), "null")
  formula <- pick(rd, c("chemical_formula", "Formula", "formula"), "null")
  smiles <- pick(rd, c("smiles", "SMILES"), "null")
  inchi <- pick(rd, c("inchi", "InChI"), "null")
  mass <- pick(rd, c("theoretical_neutral_mass", "Precursor m/z", "m/z", "mz"), "null")
  adduct <- pick(rd, c("adduct_ions", "Adduct type", "adduct"), "null")
  database_id <- pick(rd, c("database_identifier", "Database identifier"), "null")

  assay_headers <- paste0("abundance_assay[", seq_len(ncol(mat)), "]")
  smh <- c(
    "SMH", "SML_ID", "SMF_ID_REFS", "database_identifier",
    "chemical_formula", "smiles", "inchi", "chemical_name", "uri",
    "theoretical_neutral_mass", "adduct_ions", "reliability",
    "best_id_confidence_measure", "best_id_confidence_value",
    assay_headers, "opt_global_Ontology"
  )
  sml <- lapply(seq_len(nrow(mat)), function(i) c(
    "SML", as.character(i), as.character(i), database_id[i], formula[i],
    smiles[i], inchi[i], feature_names[i], "null", mass[i], adduct[i],
    "null", "null", "null", clean(mat[i, ], "null"), ontology[i]
  ))

  con <- if (inherits(file, "connection")) file else base::file(file, open = "wb")
  close_on_exit <- !inherits(file, "connection")
  if (close_on_exit) on.exit(close(con), add = TRUE)
  writeLines(vapply(c(mtd, list(smh), sml), paste, collapse = "\t", FUN.VALUE = character(1)), con)
  invisible(file)
}


#' Read an MS-DIAL mzTab-M file and split into each table (MTD/SMH/SML/SFH/SMF)
#'
#' This function reads an mzTab-M file exported by MS-DIAL and returns each
#' major section as a separate data.frame:
#' - `mtd`: metadata lines (MTD)
#' - `smh`/`sml`: small molecule table header/body (SMH/SML) if present
#' - `sfh`/`smf`: small molecule feature header/body (SFH/SMF) if present
#'
#' In addition, it extracts useful helper mappings from metadata:
#' - `assay_map`: mapping of assay id (e.g., "assay[1]") to assay name/file label (V3)
#' - `study_variables`: a list of study_variable groups, their names, and assay_refs
#'
#' @param filename Path to the mzTab-M file.
#' @param sep Field separator (default tab).
#' @param na_strings Value(s) treated as NA when reading the file (default `"null"`).
#' @param quote Quote argument for `read.table` (default `""`).
#' @param fill Logical. Passed to `read.table` (default TRUE).
#' @param verbose If TRUE, prints messages.
#'
#' @return A list with elements:
#'   - `raw`: full raw table as read (data.frame with V1..Vn)
#'   - `mtd`: metadata rows (data.frame) or NULL
#'   - `smh`: SMH header (named 1-row data.frame) or NULL
#'   - `sml`: SML table (data.frame) or NULL
#'   - `sfh`: SFH header (named 1-row data.frame) or NULL
#'   - `smf`: SMF table (data.frame) or NULL
#'   - `assay_map`: named character vector (names=assay id, values=display name), possibly length 0
#'   - `study_variables`: list with:
#'        * `groups`: character vector like "study_variable[1]"
#'        * `names`:  character vector of group names (V3 for each group)
#'        * `assay_refs`: named list mapping each group -> character vector of assay ids
#'   - `has_sml`: TRUE/FALSE
#'   - `has_smf`: TRUE/FALSE
#'
#' @export
read_mztab_m <- function(
    filename,
    sep = "\t",
    na_strings = "null",
    quote = "",
    fill = TRUE,
    verbose = TRUE
) {
  .msg <- function(...) if (isTRUE(verbose)) message(...)
  .stop <- function(txt) stop(txt, call. = FALSE)

  if (!file.exists(filename)) .stop(paste0("File not found: ", filename))

  # ---- read mzTab (compute max columns first) ----
  ncol <- max(stats::na.omit(utils::count.fields(file = filename, sep = sep)))
  raw <- utils::read.table(
    file = filename,
    header = FALSE,
    row.names = NULL,
    dec = ".",
    fill = fill,
    col.names = paste0("V", seq_len(ncol)),
    sep = sep,
    na.strings = na_strings,
    quote = quote,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )

  if (!nrow(raw)) .stop("Empty mzTab file.")

  # ---- detect which blocks exist ----
  tags <- unique(as.character(raw$V1))
  has_sml <- sum(sapply(c("MTD", "SMH", "SML"), grepl, tags)) == 3
  has_smf <- sum(sapply(c("MTD", "SFH", "SMF"), grepl, tags)) == 3

  # ---- split MTD ----
  mtd <- raw[startsWith(as.character(raw$V1), "MTD"), , drop = FALSE]
  if (!nrow(mtd)) mtd <- NULL

  # ---- helper: build a named 1-row header data.frame ----
  .build_header <- function(hdr_row) {
    # hdr_row is a 1-row data.frame (raw subset)
    out <- as.character(hdr_row[1, , drop = TRUE])
    out <- out[!is.na(out) & nzchar(out)]
    # make sure we keep the order
    out_df <- as.data.frame(t(out), stringsAsFactors = FALSE)
    colnames(out_df) <- out
    out_df[0, , drop = FALSE] # return 0-row with correct colnames
  }

  # ---- helper: block extraction (tag -> header_tag + body_tag) ----
  .extract_block <- function(raw_df, header_tag, body_tag) {
    hdr <- raw_df[startsWith(as.character(raw_df$V1), header_tag), , drop = FALSE]
    body <- raw_df[startsWith(as.character(raw_df$V1), body_tag), , drop = FALSE]

    if (!nrow(hdr) || !nrow(body)) {
      return(list(header = NULL, body = NULL))
    }

    # mzTab uses header row as the true column names
    hdr_names <- as.character(hdr[1, ])
    df <- data.frame(body, stringsAsFactors = FALSE, check.names = FALSE)
    colnames(df) <- hdr_names

    # drop the tag column if present (usually first col is "SML"/"SMF")
    # but keep it if it is needed; many users prefer to keep it.
    # Here we KEEP all columns as-is; caller can drop later.

    list(header = hdr, body = df)
  }

  # ---- extract SMH/SML and SFH/SMF ----
  sm <- .extract_block(raw, "SMH", "SML")
  sf <- .extract_block(raw, "SFH", "SMF")

  smh <- sm$header
  sml <- sm$body
  sfh <- sf$header
  smf <- sf$body

  # ---- parse assay mapping and study_variable mapping from MTD ----
  assay_map <- character(0)
  study_variables <- list(groups = character(0), names = character(0), assay_refs = list())

  if (!is.null(mtd)) {
    # assay[n] -> V3 (display name)
    assay_rows <- mtd[grepl("^assay\\[[0-9]+\\]$", mtd$V2), , drop = FALSE]
    if (nrow(assay_rows)) {
      assay_map <- setNames(as.character(assay_rows$V3), as.character(assay_rows$V2))
    }

    # study_variable
    variables <- mtd[grepl("study_variable", mtd$V2), , drop = FALSE]
    if (nrow(variables)) {
      # Group IDs like "study_variable[1]" (strip "-..." suffix if exists)
      groups <- unique(gsub("-.*", "", as.character(variables$V2)))
      group_names <- as.character(mtd$V3[match(groups, mtd$V2)])
      names(group_names) <- groups

      assay_refs <- vector("list", length(groups))
      names(assay_refs) <- groups

      for (g in groups) {
        # Escape [] so grepl matches literally
        g2 <- gsub("\\[", "\\\\[", g)
        g2 <- gsub("\\]", "\\\\]", g2)
        all_info <- variables[grepl(g2, variables$V2), , drop = FALSE]

        refs <- all_info$V3[grepl("assay_refs", all_info$V2)]
        refs <- trimws(unlist(strsplit(as.character(refs), "\\|")))
        refs <- refs[nzchar(refs)]
        assay_refs[[g]] <- refs
      }

      study_variables <- list(
        groups = groups,
        names = unname(group_names),
        assay_refs = assay_refs
      )
      names(study_variables$names) <- groups
    }
  }

  .msg("Read mzTab-M: ", basename(filename))
  .msg("  has_sml: ", has_sml, " | has_smf: ", has_smf)
  if (length(assay_map)) .msg("  assays: ", length(assay_map))
  if (length(study_variables$groups)) .msg("  study_variables: ", length(study_variables$groups))

  list(
    raw = raw,
    mtd = mtd,
    smh = smh,
    sml = sml,
    sfh = sfh,
    smf = smf,
    assay_map = assay_map,
    study_variables = study_variables,
    has_sml = has_sml,
    has_smf = has_smf
  )
}

# ------------------------------------------------------------
# Sample metadata helpers (mzTab-M study_variable_group / sample custom)
# ------------------------------------------------------------

# Column names in colData that are not sample metadata factors.
.mztab_reserved_cols <- c("sample_id", "class", "use", "class_source", "mz_sample_col")

# "assay[12]" -> 12
.mztab_index <- function(x) suppressWarnings(as.integer(sub("^.*\\[([0-9]+)\\].*$", "\\1", x)))

# "[cv, accession, name, value]" -> list(name, value); value may contain commas.
.mztab_param <- function(x) {
  s <- trimws(as.character(x))
  if (is.na(s) || !nzchar(s)) return(list(name = NA_character_, value = NA_character_))
  s <- sub("^\\[", "", sub("\\]$", "", s))
  parts <- strsplit(s, ",", fixed = TRUE)[[1]]
  unq <- function(v) gsub('^"|"$', "", trimws(v))
  if (length(parts) < 3) return(list(name = unq(s), value = NA_character_))
  value <- if (length(parts) >= 4) unq(paste(parts[-(1:3)], collapse = ",")) else NA_character_
  if (!is.na(value) && !nzchar(value)) value <- NA_character_
  list(name = unq(parts[3]), value = value)
}

# Make a metadata column name that does not clash with reserved or used names.
.mztab_col_name <- function(name, used, fallback) {
  name <- trimws(as.character(name))
  if (is.na(name) || !nzchar(name)) name <- fallback
  # Syntactic names survive as.data.frame(colData(se)) used throughout the app.
  name <- gsub("^_+|_+$", "", gsub("[^A-Za-z0-9_]+", "_", name))
  if (!nzchar(name)) name <- fallback
  name <- make.names(name)
  if (name %in% .mztab_reserved_cols) name <- paste0("meta_", name)
  make.unique(c(used, name))[length(used) + 1L]
}

#' Build per-sample metadata factor columns from mzTab-M metadata
#'
#' Factors come from, in order:
#'  1. `study_variable_group[n]` (mzTab-M 2.1): one column per group, the value
#'     being the name of the group's study variable that references the assay.
#'  2. Otherwise the study variables, split into sets whose assays do not
#'     overlap, one column per set (`study_variable`, `study_variable_2`, ...).
#'  3. `sample[n]-custom[k]` parameters, mapped to assays via `assay[n]-sample_ref`.
#'
#' @return list(columns = named list of character vectors (one per factor,
#'   aligned with `samples_base`), default = name of the column proposed as
#'   class: the study-variable-derived column with the most distinct values).
#' @keywords internal
#' @noRd
.mztab_sample_factors <- function(metadata, samples_base, variables.list, group.names) {
  key <- as.character(metadata$V2)
  val <- as.character(metadata$V3)
  n <- length(samples_base)
  columns <- list()
  sv_cols <- character(0)

  sv_value <- function(svs) {
    out <- rep(NA_character_, n)
    for (sv in svs) {
      refs <- variables.list[[sv]]
      hit <- is.na(out) & samples_base %in% refs
      out[hit] <- group.names[[sv]]
    }
    out
  }

  # 1) study_variable_group[n]
  grp_ids <- unique(key[grepl("^study_variable_group\\[[0-9]+\\]$", key)])
  for (g in grp_ids[order(.mztab_index(grp_ids))]) {
    refs_row <- val[key == paste0(g, "-study_variable_refs")]
    svs <- trimws(unlist(strsplit(refs_row, "\\|")))
    svs <- svs[svs %in% names(variables.list)]
    if (!length(svs)) next
    nm <- .mztab_col_name(.mztab_param(val[key == g][1])$name, names(columns), g)
    columns[[nm]] <- sv_value(svs)
    sv_cols <- c(sv_cols, nm)
  }

  # 2) no groups: disjoint sets of study variables
  if (!length(sv_cols) && length(variables.list)) {
    sets <- list()
    for (sv in names(variables.list)) {
      refs <- variables.list[[sv]]
      placed <- FALSE
      for (k in seq_along(sets)) {
        if (!any(refs %in% unlist(variables.list[sets[[k]]]))) {
          sets[[k]] <- c(sets[[k]], sv)
          placed <- TRUE
          break
        }
      }
      if (!placed) sets[[length(sets) + 1L]] <- sv
    }
    for (k in seq_along(sets)) {
      nm <- .mztab_col_name(if (k == 1L) "study_variable" else paste0("study_variable_", k), names(columns), "study_variable")
      columns[[nm]] <- sv_value(sets[[k]])
      sv_cols <- c(sv_cols, nm)
    }
  }

  # 3) sample[n]-custom[k], via assay[n]-sample_ref
  sample_ref <- setNames(val[grepl("^assay\\[[0-9]+\\]-sample_ref$", key)],
                         sub("-sample_ref$", "", key[grepl("^assay\\[[0-9]+\\]-sample_ref$", key)]))
  sample_of_assay <- unname(trimws(sample_ref[samples_base]))
  custom_idx <- which(grepl("^sample\\[[0-9]+\\]-custom\\[[0-9]+\\]$", key))
  if (length(custom_idx) && any(!is.na(sample_of_assay))) {
    params <- lapply(val[custom_idx], .mztab_param)
    cust <- data.frame(
      sample = sub("-custom.*$", "", key[custom_idx]),
      name = vapply(params, `[[`, "", "name"),
      value = vapply(params, `[[`, "", "value"),
      stringsAsFactors = FALSE
    )
    cust <- cust[!is.na(cust$name) & nzchar(cust$name), , drop = FALSE]
    for (pn in unique(cust$name)) {
      sub_df <- cust[cust$name == pn, , drop = FALSE]
      v <- unname(setNames(sub_df$value, sub_df$sample)[sample_of_assay])
      if (all(is.na(v))) next
      same <- vapply(columns, function(x) identical(x, v), logical(1))
      if (any(same)) next  # already represented by a study_variable_group
      nm <- .mztab_col_name(pn, names(columns), "custom")
      columns[[nm]] <- v
    }
  }

  default <- ""
  if (length(sv_cols)) {
    n_levels <- vapply(sv_cols, function(nm) length(unique(stats::na.omit(columns[[nm]]))), integer(1))
    default <- sv_cols[which.max(n_levels)]
  }
  list(columns = columns, default = default)
}

# ------------------------------------------------------------
# Lipid class helpers (MS-DIAL ontology names used by the pathway maps)
# ------------------------------------------------------------

#' Normalise MS-DIAL 5 ontology names to the MS-DIAL 4 names of the pathway maps
#'
#' `Cer-NS` -> `Cer_NS`, `HexCer-NS` -> `HexCer_NS`, `EtherPE_P`/`EtherPE_O` ->
#' `EtherPE`, `SM+O` -> `SM`. Other values are returned trimmed and unchanged.
#' @keywords internal
#' @noRd
.normalize_msdial_ontology <- function(x) {
  x <- trimws(as.character(x))
  x <- sub("^((A|S)?Hex[0-9]?Cer|Cer)-([A-Z]+)$", "\\1_\\3", x)
  x <- sub("^(Ether[A-Za-z]+)_[OP]$", "\\1", x)
  x[x %in% "SM+O"] <- "SM"
  x
}

# Rewrite MS-DIAL / vendor spellings that rgoslin rejects into Goslin
# shorthand: "SPLASH " standard prefixes, isotope labels "(d9)", ";2O" -> ";O2",
# ";(2OH)" -> ";2OH".
.mslm_goslin_clean_name <- function(x) {
  x <- trimws(as.character(x))
  x <- sub("^SPLASH\\s+", "", x, ignore.case = TRUE)
  x <- gsub("\\((d|D)[0-9]+\\)", "", x)
  x <- gsub(";([0-9]+)O(?=$|[/_ )])", ";O\\1", x, perl = TRUE)
  x <- gsub(";\\(([0-9]+OH)\\)", ";\\1", x)
  x
}

#' Infer MS-DIAL ontology classes from lipid names with rgoslin
#'
#' Uses the LIPID MAPS main class from rgoslin and refines it to the MS-DIAL
#' names used by the pathway maps: ether lipids (`PC O-`/`PC P-` -> `EtherPC`),
#' ceramide subclasses from the sphingoid base and fatty acyl hydroxylation
#' (`Cer 18:1;O2/16:0` -> `Cer_NS`, `Cer 18:0;O2/22:0` -> `Cer_NDS`,
#' `;2OH` acyl -> `Cer_AS`, `;O3` base -> `Cer_NP`), `SE 27:1` -> `CE`,
#' `ST 27:1;O` -> `Cholesterol`, `Hex2NeuAcCer` -> `GM3`. Species-level
#' ceramides with two oxygens are assumed to be non-hydroxy (`NS`/`NDS`).
#'
#' @param lipid_names Character vector of lipid names (Goslin-parsable).
#' @return Character vector of classes; NA where the name could not be parsed.
#' @keywords internal
#' @noRd
.goslin_msdial_class <- function(lipid_names) {
  lipid_names <- as.character(lipid_names)
  out <- rep(NA_character_, length(lipid_names))
  ok_in <- !is.na(lipid_names) & nzchar(trimws(lipid_names))
  if (!any(ok_in) || !requireNamespace("rgoslin", quietly = TRUE)) return(out)

  nm <- .mslm_goslin_clean_name(lipid_names[ok_in])
  # MS-DIAL oxidised phospholipids ("OxPC 16:0_18:2;O"): parse as the parent
  # class and restore the Ox prefix below.
  is_ox <- grepl("^Ox(P[A-Z]|LP[A-Z]|TG|DG)\\s", nm)
  nm[is_ox] <- sub("^Ox", "", nm[is_ox])
  p <- try(suppressWarnings(suppressMessages(rgoslin::parseLipidNames(nm))), silent = TRUE)
  if (inherits(p, "try-error") || !is.data.frame(p) || nrow(p) != length(nm)) return(out)
  col <- function(x) if (x %in% names(p)) p[[x]] else rep(NA, nrow(p))
  num <- function(x) suppressWarnings(as.numeric(col(x)))

  main <- as.character(col("Lipid.Maps.Main.Class"))
  main[!nzchar(trimws(main))] <- NA_character_
  ext <- as.character(col("Extended.Species.Name"))
  cls <- main

  # Sterols and gangliosides
  cls[main %in% "SE 27:1"] <- "CE"
  cls[grepl("^SE ", main) & !(main %in% "SE 27:1")] <- "SE"
  cls[main %in% "ST 27:1;O"] <- "Cholesterol"
  cls[main %in% "Hex2NeuAcCer"] <- "GM3"
  # Goslin class names that differ from the pathway node names
  cls[main %in% "PEt"] <- "PEtOH"
  cls[main %in% "LCL"] <- "MLCL"

  # Ether lipids: "PC O-..."/"PC P-..." (Extended.Species.Name "PC O"/"PC P")
  ether_classes <- c("PC", "PE", "PS", "PI", "PG", "PA", "LPC", "LPE", "LPS",
                     "LPI", "LPG", "LPA", "MG", "DG", "TG", "MGDG", "DGDG",
                     "OxPC", "OxPE")
  is_ether <- grepl("^\\S+ [OP]-", nm) | grepl(" [OP]$", ext)
  ox <- is_ox & !is.na(main)
  cls[ox] <- paste0("Ox", main[ox])
  e <- is_ether & main %in% ether_classes
  cls[e] <- paste0("Ether", ifelse(ox[e], paste0("Ox", main[e]), main[e]))

  # Ceramide / HexCer subclasses: <acyl><base>, e.g. NS, NDS, AS, NP
  cer <- main %in% c("Cer", "HexCer")
  if (any(cer)) {
    lcb_o <- num("LCB.O"); lcb_db <- num("LCB.DB")
    # Acyl hydroxyls are reported in FA1.OH (";2OH") or FA1.O (";O").
    fa_oh <- suppressWarnings(pmax(num("FA1.OH"), num("FA1.O"), na.rm = TRUE))
    tot_o <- num("Total.O"); tot_db <- num("Total.DB")
    base <- ifelse(!is.na(lcb_o),
                   ifelse(lcb_o >= 3, "P", ifelse(lcb_db > 0, "S", "DS")),
                   ifelse(tot_o %in% 2, ifelse(tot_db > 0, "S", "DS"), NA_character_))
    acyl <- ifelse(!is.na(fa_oh),
                   ifelse(fa_oh > 0,
                          ifelse(grepl("[;(]2OH", nm), "A", ifelse(grepl("[;(]3OH", nm), "B", "H")),
                          "N"),
                   ifelse(tot_o %in% 2, "N", NA_character_))
    s <- cer & !is.na(base) & !is.na(acyl)
    cls[s] <- paste0(main[s], "_", acyl[s], base[s])
  }

  # Names rgoslin cannot parse (e.g. "FAHFA 16:0/18:1", "HBMP ...", "CoQ9"):
  # use the head word when it is a class of the bundled pathway maps.
  miss <- is.na(cls)
  if (any(miss)) {
    nodes <- .mslm_pathway_node_classes()
    head <- sub("^([A-Za-z][A-Za-z_-]*?)[0-9]*(\\s.*)?$", "\\1", nm[miss])
    ether <- grepl("^\\S+ [OP]-", nm[miss])
    cand <- ifelse(ether, paste0("Ether", head), head)
    cls[miss] <- ifelse(cand %in% nodes, cand, NA_character_)
  }

  out[ok_in] <- cls
  out
}

# Lipid class node labels of the bundled pathway maps (cached).
.mslm_pathway_node_classes <- local({
  cache <- NULL
  function() {
    if (!is.null(cache)) return(cache)
    dir <- tryCatch(.mslm_example_dir(), error = function(e) "")
    files <- if (nzchar(dir)) list.files(dir, "\\.cyjs$", full.names = TRUE) else character(0)
    labs <- unlist(lapply(files, function(f) {
      j <- tryCatch(jsonlite::fromJSON(f, simplifyVector = FALSE), error = function(e) NULL)
      vapply(j$elements$nodes %||% list(), function(n) {
        d <- n$data
        as.character(d$label %||% d$name %||% NA_character_)[1]
      }, character(1))
    }))
    cache <<- sort(unique(labs[!is.na(labs) & nzchar(labs)]))
    cache
  }
})

# ------------------------------------------------------------
# 1) mzTab -> SE
# ------------------------------------------------------------

#' Build a SummarizedExperiment from an MS-DIAL mzTab-M file (Small Molecule / Feature)
#'
#' @param filename Path to the mzTab file.
#' @param identifier Preferred identifier for rownames. One of:
#'   `"name"`, `"mass"`, `"sml_id"`, `"feature"`.
#' @param na_strings Value(s) treated as NA when reading the file.
#' @param sep Field separator (default tab).
#' @param quote Quote argument for read.table (default "").
#' @param add_err_msg Optional error callback. If NULL, errors will be raised via stop().
#' @param verbose If TRUE, prints messages.
#'
#' @return A list with:
#'   - `se`: SummarizedExperiment
#'   - `msg`: character vector of messages
#'   - `identifier_used`: identifier actually used (after fallbacks)
#'   - `mztab_table`: raw table (data.frame)
#'
#' @export
mztab_to_se <- function(
    filename,
    identifier = c("name", "mass", "sml_id", "feature"),
    na_strings = "null",
    sep = "\t",
    quote = "",
    add_err_msg = NULL,
    verbose = TRUE
) {
  identifier <- match.arg(identifier)

  # ---- helpers ----
  .msg <- function(...) if (isTRUE(verbose)) message(...)
  .fatal <- function(text) {
    if (is.function(add_err_msg)) {
      add_err_msg(text)
      return(invisible(0))
    } else {
      stop(text, call. = FALSE)
    }
  }

  # ---- input checks ----
  if (!file.exists(filename)) {
    return(.fatal(paste0("File not found: ", filename)))
  }

  # ---- read mzTab (compute max columns first) ----
  ncol <- max(stats::na.omit(utils::count.fields(file = filename, sep = sep)))

  mztab.table <- utils::read.table(
    file = filename,
    header = FALSE,
    row.names = NULL,
    dec = ".",
    fill = TRUE,
    col.names = paste0("V", seq_len(ncol)),
    sep = sep,
    na.strings = na_strings,
    quote = quote,
    stringsAsFactors = FALSE
  )

  msg <- character(0)

  # ---- sanity check for required sections ----
  tags <- unique(mztab.table$V1)
  has_sml <- sum(sapply(c("MTD", "SMH", "SML"), grepl, tags)) == 3
  has_smf <- sum(sapply(c("MTD", "SFH", "SMF"), grepl, tags)) == 3

  if (has_sml) {
    msg <- c(msg, "mzTab format ok!")
  } else if (has_smf) {
    msg <- c(msg, "Small molecule table not found. Using Small Molecule Feature table!")
    identifier <- "feature"
  } else {
    return(.fatal("Invalid mzTab format! Make sure mzTab file has been validated!"))
  }

  # ---- set up metadata ----
  metadata <- mztab.table[startsWith(as.character(mztab.table$V1), "MTD"), , drop = FALSE]
  # Only study_variable[n] rows; study_variable_group[n] (mzTab-M 2.1) is handled separately.
  variables <- metadata[grepl("^study_variable\\[", metadata$V2), , drop = FALSE]

  if (nrow(variables) < 1) {
    return(.fatal("Invalid mzTab format! Make sure mzTab file has been validated!"))
  }

  # Group IDs are like "study_variable[1]" (strip "-..." suffix)
  variables.groups <- unique(gsub("-.*", "", variables$V2))
  group.names <- metadata$V3[match(variables.groups, metadata$V2)]

  variables.list <- vector("list", length = length(variables.groups))
  names(variables.list) <- variables.groups

  for (i in seq_along(variables.groups)) {
    # Escape "[" and "]" so grepl works literally
    group2match <- gsub("\\[", "\\\\[", variables.groups[i])
    group2match <- gsub("\\]", "\\\\]", group2match)

    all.info <- variables[grepl(group2match, variables$V2), , drop = FALSE]
    assay.refs <- all.info$V3[grepl("assay_refs", all.info$V2)]
    variables.list[[i]] <- assay.refs
  }

  # ---- choose Small Molecule vs Feature block ----
  if (identifier != "feature") {
    smh <- mztab.table[startsWith(as.character(mztab.table$V1), "SMH"), , drop = FALSE]
    sml <- mztab.table[startsWith(as.character(mztab.table$V1), "SML"), , drop = FALSE]

    # Switch to feature table only if SML is empty; a one-feature export is valid.
    if (nrow(sml) < 1) {
      msg <- c(msg, "Small molecule table is empty. Using Small Molecule Feature table!")
      identifier <- "feature"
    }
  }
  if (identifier == "feature") {
    smh <- mztab.table[startsWith(as.character(mztab.table$V1), "SFH"), , drop = FALSE]
    sml <- mztab.table[startsWith(as.character(mztab.table$V1), "SMF"), , drop = FALSE]
  }

  if (nrow(sml) < 1) {
    return(.fatal("Invalid mzTab format! Make sure mzTab file has been validated!"))
  }

  sml.data.frame <- data.frame(sml, stringsAsFactors = FALSE)
  colnames(sml.data.frame) <- as.character(smh[1, ])

  # ---- fallback identifier if too many missing values ----
  if (identifier == "name") {
    miss_rate <- mean(is.na(sml.data.frame$chemical_name) | sml.data.frame$chemical_name == "")
    if (is.finite(miss_rate) && miss_rate > 0.5) {
      msg <- c(msg, "Too many missing chemical names, will use theoretical neutral mass instead!")
      identifier <- "mass"
    }
  }
  if (identifier == "mass") {
    miss_rate <- mean(is.na(sml.data.frame$theoretical_neutral_mass) | sml.data.frame$theoretical_neutral_mass == "")
    if (is.finite(miss_rate) && miss_rate > 0.5) {
      msg <- c(msg, "Too many missing m/z, will use mzTab SML_ID instead!")
      identifier <- "sml_id"
    }
  }

  # ---- build feature IDs and resolve duplicates ----
  if (identifier == "name") {
    id.og <- id <- sml.data.frame$chemical_name
    dup.id <- paste(sml.data.frame$chemical_name, sml.data.frame$adduct_ions, sep = "_")
    dup_idx <- which(duplicated(id, fromLast = TRUE) | duplicated(id))
    id[dup_idx] <- dup.id[dup_idx]
  } else if (identifier == "mass") {
    mass <- round(as.numeric(sml.data.frame$theoretical_neutral_mass), 5)
    id.og <- id <- mass
    dup.id <- paste(mass, sml.data.frame$adduct_ions, sep = "_")
    dup_idx <- which(duplicated(id, fromLast = TRUE) | duplicated(id))
    id[dup_idx] <- dup.id[dup_idx]
  } else if (identifier == "sml_id") {
    id <- sml.data.frame$SML_ID
  } else if (identifier == "feature") {
    id <- sml.data.frame$SMF_ID
  }

  # If still duplicated, append SML_ID (only possible if id.og exists)
  if (sum(duplicated(id)) > 1) {
    if (exists("id.og")) {
      if (!("SML_ID" %in% colnames(sml.data.frame))) {
        return(.fatal("Duplicate IDs detected but SML_ID column not found to disambiguate."))
      }
      id <- paste(id.og, sml.data.frame$SML_ID, sep = "_")
    } else {
      return(.fatal("Duplicate sample IDs are not allowed!"))
    }
  }

  # ---- get assay columns referenced by study_variable assay_refs ----
  # Study variables may overlap (e.g. one per factor in mzTab-M 2.1), so each
  # assay is taken once.
  assay_data <- unique(trimws(unlist(lapply(variables.list, function(x) strsplit(x, "\\|")))))
  assay_data <- assay_data[nzchar(assay_data)]
  assay_cols <- paste0("abundance_", assay_data)

  idx <- match(assay_cols, colnames(sml.data.frame))
  if (anyNA(idx)) {
    missing_cols <- assay_cols[is.na(idx)]
    return(.fatal(paste0(
      "Some abundance columns referenced in metadata are missing: ",
      paste(missing_cols, collapse = ", ")
    )))
  }
  idx <- idx[order(.mztab_index(assay_data))]

  assay_df <- sml.data.frame[, idx, drop = FALSE]
  rowdata  <- sml.data.frame[, -idx, drop = FALSE]
  rownames(rowdata) <- id

  assay_matrix <- as.matrix(assay_df)
  assay_matrix <- apply(assay_matrix, 2, as.numeric)
  rownames(assay_matrix) <- id

  # ---- sample-level metadata: class + sample_id (display name) ----
  samples <- colnames(assay_matrix)                  # e.g., "abundance_assay[1]"
  samples_base <- gsub("^abundance_", "", samples)   # e.g., "assay[1]"

  # Expand assay_refs lists into clean vectors
  variables.list <- lapply(variables.list, function(x) trimws(unlist(strsplit(x, "\\|"))))
  names(group.names) <- variables.groups

  # Map each assay[n] to the display name stored in metadata V3
  assay_rows <- metadata[grepl("^assay\\[[0-9]+\\]$", metadata$V2), , drop = FALSE]
  assay_id_to_name <- setNames(as.character(assay_rows$V3), as.character(assay_rows$V2))
  file.names <- unname(assay_id_to_name[samples_base])  # may contain NAs if missing

  # One column per metadata factor: study_variable_group factors (or disjoint
  # study_variable sets), then sample[n]-custom parameters.
  factors <- .mztab_sample_factors(metadata, samples_base, variables.list, group.names)

  sample_metadata <- data.frame(
    class = if (nzchar(factors$default)) factors$columns[[factors$default]] else rep(NA_character_, length(samples)),
    sample_id = as.character(file.names),
    stringsAsFactors = FALSE
  )
  if (nzchar(factors$default)) sample_metadata$class_source <- factors$default
  for (nm in names(factors$columns)) sample_metadata[[nm]] <- factors$columns[[nm]]
  rownames(sample_metadata) <- samples

  # ---- build SummarizedExperiment ----
  se <- SummarizedExperiment::SummarizedExperiment(
    assays  = list(abundance = assay_matrix),
    colData = S4Vectors::DataFrame(sample_metadata, check.names = FALSE),
    rowData = S4Vectors::DataFrame(rowdata, check.names = FALSE)
  )

  # Ensure SE rownames are set (helps downstream conversion)
  rownames(se) <- rownames(assay_matrix)

  .msg("Done: ", basename(filename), " (identifier_used = ", identifier, ")")

  list(
    se = se,
    msg = msg,
    identifier_used = identifier,
    mztab_table = mztab.table
  )
}

# ------------------------------------------------------------
# 2) mzTab SE -> lipidomics-like SE (rgoslin-based subclass fill; partial accept)
# ------------------------------------------------------------

#' Convert mzTab-derived SE (from mztab_to_se()) into a lipidomics-like SE
#'
#' This produces an SE compatible with the structure of `load_lipidomics_se()`:
#'  - assays$abundance: numeric matrix
#'  - colData: DataFrame with sample_id and class
#'  - rowData: keeps mzTab annotations and ensures `Metabolite name` and `subclass`
#'
#' If no Ontology-like column exists in rowData, this function can try to infer
#' subclass from lipid names using the rgoslin R package.
#'
#' NOTE: This version ACCEPTS PARTIAL rgoslin results:
#'   - parsed rows get inferred subclass
#'   - failed rows become "Unknown"
#'
#' @param x Output list from `mztab_to_se()` OR a SummarizedExperiment (`x$se`).
#' @param sample_id_col Column in mzTab colData used as sample_id (default "sample_id").
#' @param class_col Column in mzTab colData used as class (default "class").
#' @param name_priority Candidate rowData columns used to create "Metabolite name".
#' @param subclass_candidates Candidate rowData columns used to create subclass (if any).
#'   MS-DIAL mzTab-M exports commonly use `opt_global_Ontology`.
#' @param keep_original_sample_names If TRUE, keep original mzTab assay colnames in colData$mz_sample_col.
#' @param make_unique_sample_ids If TRUE, make sample_id unique.
#' @param use_rgoslin_if_no_ontology If TRUE, try rgoslin to infer subclass when no ontology-like info exists.
#' @param rgoslin_name_col Column used as input names for rgoslin (default "Metabolite name").
#' @param verbose If TRUE, prints messages about fallbacks.
#'
#' @return SummarizedExperiment
#' @export
mztab_se_to_lipidomics_se <- function(
    x,
    sample_id_col = "sample_id",
    class_col = "class",
    name_priority = c("Metabolite name", "chemical_name", "SML_ID", "SMF_ID_REFS"),
    subclass_candidates = c("opt_global_Ontology", "Ontology", "ontology", "subclass"),
    keep_original_sample_names = TRUE,
    make_unique_sample_ids = TRUE,
    use_rgoslin_if_no_ontology = TRUE,
    rgoslin_name_col = "Metabolite name",
    verbose = FALSE
) {
  .msg <- function(...) if (isTRUE(verbose)) message(...)

  # ---- normalize input ----
  if (inherits(x, "SummarizedExperiment")) {
    se0 <- x
  } else if (is.list(x) && !is.null(x$se) && inherits(x$se, "SummarizedExperiment")) {
    se0 <- x$se
  } else {
    stop("`x` must be a SummarizedExperiment or the list returned by mztab_to_se().", call. = FALSE)
  }

  # ---- extract matrix / metadata ----
  assay_mat <- SummarizedExperiment::assay(se0, "abundance")
  cd0 <- as.data.frame(SummarizedExperiment::colData(se0))
  rd0 <- as.data.frame(SummarizedExperiment::rowData(se0))

  colnames(cd0) <- trimws(colnames(cd0))
  colnames(rd0) <- trimws(colnames(rd0))

  # Align colData vs assay columns
  if (!identical(rownames(cd0), colnames(assay_mat))) {
    common <- intersect(rownames(cd0), colnames(assay_mat))
    if (length(common) < 1) stop("colData rownames and assay colnames do not match.", call. = FALSE)
    cd0 <- cd0[common, , drop = FALSE]
    assay_mat <- assay_mat[, common, drop = FALSE]
  }

  # ---- build lipidomics-style colData ----
  if (!(sample_id_col %in% colnames(cd0))) {
    stop(paste0("colData is missing `", sample_id_col, "`."), call. = FALSE)
  }
  if (!(class_col %in% colnames(cd0))) {
    stop(paste0("colData is missing `", class_col, "`."), call. = FALSE)
  }

  sample_id <- as.character(cd0[[sample_id_col]])
  miss_sid <- is.na(sample_id) | sample_id == ""
  sample_id[miss_sid] <- rownames(cd0)[miss_sid]

  if (isTRUE(make_unique_sample_ids)) {
    sample_id <- make.unique(sample_id)
  }

  if (isTRUE(keep_original_sample_names)) {
    cd0$mz_sample_col <- rownames(cd0)
  }

  col_data <- S4Vectors::DataFrame(
    sample_id   = sample_id,
    class       = as.character(cd0[[class_col]]),
    check.names = FALSE
  )

  extra_cols <- setdiff(colnames(cd0), c(sample_id_col, class_col))
  for (nm in extra_cols) {
    v <- cd0[[nm]]
    if (is.null(v) || length(v) == 0) next
    if (length(v) != nrow(cd0)) next
    col_data[[nm]] <- v
  }

  rownames(col_data) <- sample_id
  colnames(assay_mat) <- sample_id

  # ---- build lipidomics-style rowData ----
  rd <- S4Vectors::DataFrame(rd0, check.names = FALSE)
  names(rd) <- trimws(names(rd))

  # Create/ensure "Metabolite name"
  {
    rd_cols <- names(rd)
    pick <- name_priority[name_priority %in% rd_cols]
    pick <- if (length(pick)) pick[1] else NA_character_

    if (is.na(pick)) {
      rd[["Metabolite name"]] <- rownames(se0)
    } else {
      v <- rd[[pick]]
      if (is.null(v) || length(v) == 0 || length(v) != nrow(rd)) {
        rd[["Metabolite name"]] <- rownames(se0)
      } else {
        rd[["Metabolite name"]] <- as.character(v)
        miss <- is.na(rd[["Metabolite name"]]) | rd[["Metabolite name"]] == ""
        rd[["Metabolite name"]][miss] <- rownames(se0)[which(miss)]
      }
    }
  }

  # Create/ensure subclass:
  #  1) the first ontology-like column (matched case-insensitively: MS-DIAL
  #     writes opt_global_Ontology or opt_global_ontology), normalised to the
  #     MS-DIAL 4 class names used by the pathway maps;
  #  2) rows still without a class get the LIPID MAPS sub class from the
  #     bundled LMSD index (see R/lipidmaps_annotation.R), e.g. PC O-32:1
  #     (GP0102/GP0103) -> EtherPC;
  #  3) rows still without a class are inferred from lipid names via rgoslin.
  {
    ont_src <- NA_character_
    lc_names <- tolower(names(rd))
    for (cand in subclass_candidates) {
      hit <- which(lc_names == tolower(cand))
      if (!length(hit)) next
      v <- as.character(rd[[hit[1]]])
      if (length(v) == nrow(rd) && mean(!(is.na(v) | trimws(v) == "")) >= 0.05) {
        ont_src <- names(rd)[hit[1]]
        break
      }
    }

    subclass <- if (!is.na(ont_src)) {
      .normalize_msdial_ontology(rd[[ont_src]])
    } else {
      rep(NA_character_, nrow(rd))
    }

    nm_col <- if (rgoslin_name_col %in% names(rd)) rgoslin_name_col else "Metabolite name"

    # LIPID MAPS annotation from the bundled LMSD index (InChIKey, then
    # Goslin-normalised names). Kept for every feature; used as the class
    # where no ontology was supplied.
    ik_col <- names(rd)[grepl("inchi_?key", tolower(names(rd)))]
    lm <- lipidmaps_annotate_lipids(
      as.character(rd[[nm_col]]),
      inchikeys = if (length(ik_col)) as.character(rd[[ik_col[1]]]) else NULL
    )
    rd$LipidMAPS_class <- lm$lipidmaps_class
    rd$LipidMAPS_ID <- lm$lipidmaps_id
    rd$LipidMAPS_match <- lm$lipidmaps_match

    miss <- is.na(subclass) | !nzchar(trimws(subclass))
    if (any(miss)) {
      subclass[miss] <- lm$pathway_class[miss]
      .msg(sprintf("subclass assigned from LIPID MAPS for %d/%d unclassified features.",
                   sum(!is.na(lm$pathway_class[miss])), sum(miss)))
    }

    miss <- is.na(subclass) | !nzchar(trimws(subclass))
    if (any(miss) && isTRUE(use_rgoslin_if_no_ontology)) {
      if (requireNamespace("rgoslin", quietly = TRUE)) {
        inferred <- .goslin_msdial_class(as.character(rd[[nm_col]])[miss])
        subclass[miss] <- inferred
        .msg(sprintf("subclass inferred by rgoslin for %d/%d unclassified features.",
                     sum(!is.na(inferred)), sum(miss)))
      } else {
        .msg("rgoslin not available; unclassified features set to Unknown.")
      }
    }
    subclass[is.na(subclass) | !nzchar(trimws(subclass))] <- "Unknown"
    rd$subclass <- subclass
  }

  # Heatmap and other existing MSLipidMapper modules use the canonical
  # `Ontology` column. Keep both `Ontology` and `subclass` available with
  # identical fallbacks.
  if (!("Ontology" %in% names(rd))) {
    rd[["Ontology"]] <- as.character(rd$subclass)
  } else {
    rd[["Ontology"]] <- .normalize_msdial_ontology(rd[["Ontology"]])
    missing_ontology <- is.na(rd[["Ontology"]]) | rd[["Ontology"]] == ""
    rd[["Ontology"]][missing_ontology] <- as.character(rd$subclass[missing_ontology])
  }

  # Set rownames from "Metabolite name" (unique)
  new_rn <- .mslm_unique_feature_names(rd[["Metabolite name"]])
  rownames(rd) <- new_rn
  rownames(assay_mat) <- new_rn

  SummarizedExperiment::SummarizedExperiment(
    assays  = list(abundance = assay_mat),
    rowData = rd,
    colData = col_data
  )
}
