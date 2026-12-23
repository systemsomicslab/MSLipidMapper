#!/usr/bin/env Rscript
# Build the bundled LIPID MAPS (LMSD) lipid index used to assign LIPID MAPS
# sub classes to measured lipids.
#
# Usage:
#   Rscript scripts/build_lipidmaps_index.R <LMSD.sdf.zip or structures.sdf> [output_dir]
#
# Input:  LMSD SDF from https://www.lipidmaps.org/databases/lmsd/download
#         (LIPID MAPS Structure Database, CC BY 4.0).
# Output: <output_dir>/lmsd_lipid_index.tsv.gz (default inst/extdata/lipidmaps)
#
# One row per LMSD record with a sub/main class, holding the LM_ID, InChIKey,
# the classification codes and Goslin-normalised species / molecular species
# names (from ABBREVIATION and NAME) used as lookup keys at import time.
# Requires the rgoslin package.

args <- commandArgs(trailingOnly = TRUE)
if (!length(args)) stop("Usage: Rscript scripts/build_lipidmaps_index.R <LMSD.sdf.zip|structures.sdf> [output_dir]")
input <- args[1]
out_dir <- if (length(args) >= 2) args[2] else file.path("inst", "extdata", "lipidmaps")
if (!requireNamespace("rgoslin", quietly = TRUE)) stop("rgoslin is required.")

fields <- c("LM_ID", "NAME", "ABBREVIATION", "CATEGORY", "MAIN_CLASS",
            "SUB_CLASS", "CLASS_LEVEL4", "INCHI_KEY")

# ---- stream the SDF and keep only the annotation fields we need ----
read_lmsd_sdf <- function(path) {
  con <- if (grepl("\\.zip$", path, ignore.case = TRUE)) {
    entry <- utils::unzip(path, list = TRUE)$Name
    unz(path, entry[grepl("\\.sdf$", entry, ignore.case = TRUE)][1])
  } else {
    file(path)
  }
  open(con, "r", encoding = "UTF-8")
  on.exit(close(con))
  recs <- list()
  cur <- setNames(rep(NA_character_, length(fields)), fields)
  key <- NA_character_
  n <- 0L
  repeat {
    lines <- readLines(con, n = 200000L, warn = FALSE)
    if (!length(lines)) break
    for (ln in lines) {
      if (startsWith(ln, "$$$$")) {
        n <- n + 1L
        recs[[n]] <- cur
        cur[] <- NA_character_
        key <- NA_character_
      } else if (startsWith(ln, "> <")) {
        k <- sub("^> <([^>]+)>.*$", "\\1", ln)
        key <- if (k %in% fields) k else NA_character_
      } else if (!is.na(key)) {
        if (nzchar(ln)) cur[[key]] <- if (is.na(cur[[key]])) ln else paste(cur[[key]], ln)
        else key <- NA_character_
      }
    }
  }
  out <- as.data.frame(do.call(rbind, recs), stringsAsFactors = FALSE)
  names(out) <- fields
  out
}

code_of <- function(x) {
  out <- sub("^.*\\[([A-Z]{2}[0-9]*)\\]\\s*$", "\\1", x)
  out[is.na(x) | out == x] <- NA_character_
  out
}

# Goslin normalisation, robust to names rgoslin cannot parse.
goslin_keys <- function(x) {
  keep <- !is.na(x) & nzchar(x)
  sp <- ms <- rep(NA_character_, length(x))
  if (any(keep)) {
    u <- unique(x[keep])
    p <- suppressWarnings(suppressMessages(rgoslin::parseLipidNames(u)))
    clean <- function(v) { v <- as.character(v); v[v %in% c("", "NA")] <- NA_character_; v }
    sp_u <- clean(p[["Species.Name"]])
    ms_u <- clean(p[["Molecular.Species.Name"]])
    sp[keep] <- sp_u[match(x[keep], u)]
    ms[keep] <- ms_u[match(x[keep], u)]
  }
  list(species = sp, molecular = ms)
}

message("Reading ", input)
lm <- read_lmsd_sdf(input)
message("  records: ", nrow(lm))

lm$category_code <- code_of(lm$CATEGORY)
lm$main_class_code <- code_of(lm$MAIN_CLASS)
lm$sub_class_code <- code_of(lm$SUB_CLASS)
lm$class_level4_code <- code_of(lm$CLASS_LEVEL4)
lm <- lm[!is.na(lm$main_class_code), , drop = FALSE]

message("Normalising names with rgoslin (this can take a few minutes)")
from_abbrev <- goslin_keys(lm$ABBREVIATION)
from_name <- goslin_keys(lm$NAME)
# Species keys follow the LMSD abbreviation (e.g. PC O-32:1, also for P- lipids);
# molecular species keys come from the structure name.
lm$species <- ifelse(!is.na(from_abbrev$species), from_abbrev$species, from_name$species)
lm$molecular_species <- from_name$molecular

index <- data.frame(
  lm_id = lm$LM_ID,
  inchikey = lm$INCHI_KEY,
  abbreviation = lm$ABBREVIATION,
  species = lm$species,
  molecular_species = lm$molecular_species,
  category_code = lm$category_code,
  main_class_code = lm$main_class_code,
  sub_class_code = lm$sub_class_code,
  class_level4_code = lm$class_level4_code,
  stringsAsFactors = FALSE
)

# Classification names (code -> label) for documentation and UI.
lab <- function(x) trimws(sub("\\s*\\[[A-Z]{2}[0-9]*\\]\\s*$", "", x))
classes <- unique(rbind(
  data.frame(level = "category", code = lm$category_code, name = lab(lm$CATEGORY)),
  data.frame(level = "main_class", code = lm$main_class_code, name = lab(lm$MAIN_CLASS)),
  data.frame(level = "sub_class", code = lm$sub_class_code, name = lab(lm$SUB_CLASS)),
  data.frame(level = "class_level4", code = lm$class_level4_code, name = lab(lm$CLASS_LEVEL4))
))
classes <- classes[!is.na(classes$code), , drop = FALSE]
classes <- classes[order(classes$code), , drop = FALSE]

dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
gz <- gzfile(file.path(out_dir, "lmsd_lipid_index.tsv.gz"), "w", encoding = "UTF-8")
utils::write.table(index, gz, sep = "\t", quote = FALSE, row.names = FALSE, na = "")
close(gz)
utils::write.csv(classes, file.path(out_dir, "lmsd_classes.csv"), row.names = FALSE, na = "")
message(sprintf("Wrote %d records (%d with species key, %d with molecular key) to %s",
                nrow(index), sum(!is.na(index$species)), sum(!is.na(index$molecular_species)), out_dir))
