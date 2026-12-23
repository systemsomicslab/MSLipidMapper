# ============================================================
# LIPID MAPS (LMSD) class annotation
#
# Bundled data (inst/extdata/lipidmaps, built by scripts/build_lipidmaps_index.R
# from the LIPID MAPS Structure Database SDF, CC BY 4.0):
#   - lmsd_lipid_index.tsv.gz        LM_ID, InChIKey, classification codes and
#                                    Goslin-normalised species / molecular names
#   - lipidmaps_to_pathway_class.csv LIPID MAPS (sub/main) class code ->
#                                    pathway node class (MS-DIAL ontology name)
#
# Lipids are matched by InChIKey, then by Goslin-normalised molecular species
# name, then by species name. The LIPID MAPS sub classes found are converted to
# the pathway node class, so e.g. PC O-32:1 (GP0102/GP0103) maps to EtherPC.
# ============================================================

.mslm_lipidmaps_cache <- new.env(parent = emptyenv())

.mslm_lipidmaps_dir <- function() {
  candidates <- c(
    file.path(getwd(), "inst", "extdata", "lipidmaps"),
    system.file("extdata", "lipidmaps", package = "MSLipidMapper")
  )
  hit <- candidates[nzchar(candidates) & file.exists(file.path(candidates, "lipidmaps_to_pathway_class.csv"))]
  if (length(hit)) normalizePath(hit[1], winslash = "/", mustWork = FALSE) else ""
}

.mslm_lipidmaps_index <- function() {
  if (is.null(.mslm_lipidmaps_cache$index)) {
    dir <- .mslm_lipidmaps_dir()
    path <- file.path(dir, "lmsd_lipid_index.tsv.gz")
    .mslm_lipidmaps_cache$index <- if (nzchar(dir) && file.exists(path)) {
      utils::read.delim(path, colClasses = "character", na.strings = "", quote = "",
                        comment.char = "", encoding = "UTF-8")
    } else {
      NULL
    }
  }
  .mslm_lipidmaps_cache$index
}

# Row indices of the index grouped by each lookup key (built once).
.mslm_lipidmaps_keys <- function() {
  if (is.null(.mslm_lipidmaps_cache$keys)) {
    ix <- .mslm_lipidmaps_index()
    by <- function(key) {
      ok <- !is.na(key) & nzchar(key)
      split(which(ok), key[ok])
    }
    .mslm_lipidmaps_cache$keys <- list(
      inchikey = by(ix$inchikey),
      skeleton = by(substr(ix$inchikey, 1, 14)),
      molecular_species = by(ix$molecular_species),
      species = by(ix$species)
    )
  }
  .mslm_lipidmaps_cache$keys
}

.mslm_lipidmaps_class_map <- function() {
  if (is.null(.mslm_lipidmaps_cache$class_map)) {
    dir <- .mslm_lipidmaps_dir()
    .mslm_lipidmaps_cache$class_map <- if (nzchar(dir)) {
      m <- utils::read.csv(file.path(dir, "lipidmaps_to_pathway_class.csv"),
                           colClasses = "character", na.strings = character())
      m$refine[is.na(m$refine)] <- ""
      m
    } else {
      NULL
    }
  }
  .mslm_lipidmaps_cache$class_map
}

# LIPID MAPS classification codes (sub class, else main class) of index rows.
.mslm_lm_codes <- function(rows) {
  codes <- ifelse(is.na(rows$sub_class_code) | !nzchar(rows$sub_class_code),
                  rows$main_class_code, rows$sub_class_code)
  sort(unique(codes[!is.na(codes) & nzchar(codes)]))
}

# Convert LIPID MAPS codes to one pathway class, or NA when they disagree.
# `goslin_class` (from .goslin_msdial_class) and `total_o` refine ceramides.
.mslm_lm_codes_to_class <- function(codes, goslin_class = NA_character_, total_o = NA_real_) {
  map <- .mslm_lipidmaps_class_map()
  if (is.null(map) || !length(codes)) return(NA_character_)
  hit <- map[match(codes, map$lipidmaps_code), , drop = FALSE]
  hit <- hit[!is.na(hit$lipidmaps_code), , drop = FALSE]
  if (!nrow(hit)) return(NA_character_)
  cls <- vapply(seq_len(nrow(hit)), function(i) {
    refine <- hit$refine[i]
    base_cls <- hit$pathway_class[i]
    if (!nzchar(refine)) return(base_cls)
    # Ceramide-type classes: <class>_<acyl><base>, e.g. Cer_NS, HexCer_AS.
    # The structure parsed from the lipid's own name is more specific than a
    # LIPID MAPS match at species level, so a parsed subclass wins.
    if (!is.na(goslin_class) && grepl(paste0("^", base_cls, "_[A-Z]+$"), goslin_class)) {
      return(goslin_class)
    }
    g <- NA_character_
    acyl <- if (!is.na(g)) substr(g, 1, 1) else if (isTRUE(total_o == 2)) "N" else NA_character_
    base <- switch(refine, ceramide_S = "S", ceramide_DS = "DS", ceramide_P = "P",
                   if (!is.na(g)) substring(g, 2) else NA_character_)
    if (is.na(acyl) || is.na(base) || !nzchar(base)) return(NA_character_)
    paste0(base_cls, "_", acyl, base)
  }, character(1))
  cls <- unique(cls)
  if (length(cls) == 1L && !is.na(cls)) cls else NA_character_
}

.mslm_clean_inchikey <- function(x) {
  x <- toupper(trimws(as.character(x)))
  x <- sub("^.*INCHIKEY[:=]\\s*", "", x)
  x[!grepl("^[A-Z]{14}-[A-Z]{8,10}-[A-Z]$", x)] <- NA_character_
  x
}

#' Annotate lipids with LIPID MAPS classes
#'
#' Looks lipids up in the bundled LIPID MAPS Structure Database index by
#' InChIKey (full key, then the connectivity block), then by Goslin-normalised
#' molecular species name, then by species name, and converts the LIPID MAPS
#' sub classes found into the pathway node class (MS-DIAL ontology name).
#'
#' @param lipid_names Character vector of lipid names (Goslin-parsable).
#' @param inchikeys Optional character vector of InChIKeys (may carry an
#'   `inchikey:` prefix), aligned with `lipid_names`.
#' @return A data frame with one row per input: `lipidmaps_match` (`inchikey`,
#'   `inchikey_skeleton`, `molecular_species`, `species` or `none`),
#'   `lipidmaps_id` (LM_IDs of InChIKey or molecular-species matches),
#'   `lipidmaps_class` (LIPID MAPS sub/main class codes) and `pathway_class`
#'   (NA when unmatched or when the classes disagree).
#' @export
lipidmaps_annotate_lipids <- function(lipid_names, inchikeys = NULL) {
  lipid_names <- as.character(lipid_names)
  n <- length(lipid_names)
  out <- data.frame(
    lipidmaps_match = rep("none", n), lipidmaps_id = rep(NA_character_, n),
    lipidmaps_class = rep(NA_character_, n), pathway_class = rep(NA_character_, n),
    stringsAsFactors = FALSE
  )
  ix <- .mslm_lipidmaps_index()
  if (is.null(ix) || !n) return(out)
  if (is.null(inchikeys)) inchikeys <- rep(NA_character_, n)
  ik <- .mslm_clean_inchikey(inchikeys)

  # Goslin names for name-based lookup and ceramide refinement.
  sp <- ms <- gcls <- rep(NA_character_, n)
  tot_o <- rep(NA_real_, n)
  ok <- !is.na(lipid_names) & nzchar(trimws(lipid_names))
  lipid_names <- .mslm_goslin_clean_name(lipid_names)
  if (any(ok) && requireNamespace("rgoslin", quietly = TRUE)) {
    u <- unique(lipid_names[ok])
    p <- try(suppressWarnings(suppressMessages(rgoslin::parseLipidNames(u))), silent = TRUE)
    if (!inherits(p, "try-error") && is.data.frame(p) && nrow(p) == length(u)) {
      clean <- function(v) { v <- as.character(v); v[v %in% c("", "NA")] <- NA_character_; v }
      m <- match(lipid_names, u)
      sp <- clean(p[["Species.Name"]])[m]
      ms <- clean(p[["Molecular.Species.Name"]])[m]
      tot_o <- suppressWarnings(as.numeric(p[["Total.O"]]))[m]
      gcls <- .goslin_msdial_class(u)[m]
    }
  }

  keys <- .mslm_lipidmaps_keys()
  lookup <- function(key_index, key) {
    if (is.na(key)) return(integer(0))
    hit <- key_index[[key]]
    if (is.null(hit)) integer(0) else hit
  }
  for (i in seq_len(n)) {
    hit <- integer(0)
    level <- "none"
    if (!is.na(ik[i])) {
      hit <- lookup(keys$inchikey, ik[i])
      level <- "inchikey"
      if (!length(hit)) {
        hit <- lookup(keys$skeleton, substr(ik[i], 1, 14))
        level <- "inchikey_skeleton"
      }
    }
    if (!length(hit)) {
      hit <- lookup(keys$molecular_species, ms[i])
      level <- "molecular_species"
    }
    if (!length(hit)) {
      hit <- lookup(keys$species, sp[i])
      level <- "species"
    }
    if (!length(hit)) next
    rows <- ix[hit, , drop = FALSE]
    codes <- .mslm_lm_codes(rows)
    out$lipidmaps_match[i] <- level
    out$lipidmaps_class[i] <- paste(codes, collapse = "|")
    if (level != "species") out$lipidmaps_id[i] <- paste(sort(unique(rows$lm_id)), collapse = "|")
    out$pathway_class[i] <- .mslm_lm_codes_to_class(codes, gcls[i], tot_o[i])
  }
  out
}

# Resolve feature classes for pathway mapping. A supplied ontology is never
# overridden; otherwise LIPID MAPS IDs (LM_IDs, classification codes or
# database URLs) are converted through the bundled LIPID MAPS index.
.mslm_pathway_feature_classes <- function(rd, subclass_col = "subclass") {
  missing <- function(x) is.na(x) | tolower(trimws(x)) %in% c("", "unknown", "na", "null", "n/a")
  out <- rep(NA_character_, nrow(rd))
  for (column in unique(c("Ontology", "opt_global_Ontology", "ontology", subclass_col))) {
    if (!column %in% names(rd)) next
    value <- .normalize_msdial_ontology(rd[[column]])
    take <- missing(out) & !missing(value)
    out[take] <- value[take]
  }
  id_columns <- names(rd)[gsub("[^a-z0-9]", "", tolower(names(rd))) %in%
    c("lipidmaps", "lipidmapsid", "lmid", "lipidmapsclassid", "optgloballipidmaps",
      "optgloballipidmapsid", "databaseidentifier")]
  if (length(id_columns) && any(missing(out))) {
    ix <- .mslm_lipidmaps_index()
    for (i in which(missing(out))) {
      ids <- toupper(trimws(as.character(unlist(rd[i, id_columns, drop = FALSE], use.names = FALSE))))
      ids <- unlist(strsplit(ids[!is.na(ids)], "[|;,[:space:]]+"))
      ids <- sub("^.*[/#:=](LM[A-Z]{2}[0-9A-Z]+)$", "\\1", ids)
      lm_ids <- ids[grepl("^LM[A-Z]{2}[0-9]{4}[0-9A-Z]{4,}$", ids)]
      codes <- sub("^LM", "", ids[grepl("^LM[A-Z]{2}[0-9]{2}([0-9]{2})?$", ids)])
      codes <- c(codes, ids[grepl("^[A-Z]{2}[0-9]{2}([0-9]{2})?$", ids)])
      if (length(lm_ids) && !is.null(ix)) codes <- c(codes, .mslm_lm_codes(ix[ix$lm_id %in% lm_ids, , drop = FALSE]))
      cls <- .mslm_lm_codes_to_class(unique(codes))
      if (!is.na(cls)) out[i] <- cls
    }
  }
  out[missing(out)] <- "Unknown"
  out
}

#' LIPID MAPS classification codes of pathway node classes
#'
#' The inverse of the bundled class table: for each pathway class (MS-DIAL
#' ontology name), the LIPID MAPS classification codes that map to it,
#' joined with `|` (e.g. `EtherPC` -> `GP0102|GP0103|GP0104|GP0108`).
#' Ceramide-type classes get the code of their sphingoid base family.
#'
#' @param pathway_class Character vector of node classes.
#' @return Character vector of codes ("" when none).
#' @export
lipidmaps_codes_for_pathway_class <- function(pathway_class) {
  map <- .mslm_lipidmaps_class_map()
  pathway_class <- trimws(as.character(pathway_class))
  if (is.null(map)) return(rep("", length(pathway_class)))
  vapply(pathway_class, function(cl) {
    if (is.na(cl) || !nzchar(cl)) return("")
    direct <- map$lipidmaps_code[map$pathway_class == cl & !nzchar(map$refine)]
    m <- regmatches(cl, regexec("^(Cer|HexCer)_[A-Z](DS|S|P)$", cl))[[1]]
    refined <- if (length(m)) {
      fam <- map[map$pathway_class == m[2] & nzchar(map$refine), , drop = FALSE]
      want <- paste0("ceramide_", m[3])
      fam$lipidmaps_code[fam$refine %in% c(want, "ceramide")]
    } else character(0)
    paste(sort(unique(c(direct, refined))), collapse = "|")
  }, character(1), USE.NAMES = FALSE)
}
