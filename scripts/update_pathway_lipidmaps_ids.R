#!/usr/bin/env Rscript
# Fill the LipidMAPS_ID field of lipid nodes in the bundled pathway maps
# (*.cyjs) with the LIPID MAPS classification codes of the node class, taken
# from inst/extdata/lipidmaps/lipidmaps_to_pathway_class.csv, e.g.
#   PC -> GP0101, EtherPC -> GP0102|GP0103|GP0104|GP0108, Cer_NS -> SP0201.
#
# Usage (from the package root):
#   Rscript scripts/update_pathway_lipidmaps_ids.R [map.cyjs ...]
#
# The files are edited as text so the Cytoscape export layout is preserved:
# only the "LipidMAPS_ID" entry of a node's data block is replaced or added.
# Nodes whose class has no LIPID MAPS code keep an existing value.

source(file.path("R", "lipidmaps_annotation.R"))

files <- commandArgs(trailingOnly = TRUE)
if (!length(files)) {
  files <- c(list.files(file.path("inst", "extdata", "examples"), "\\.cyjs$", full.names = TRUE),
             list.files(file.path("inst", "examples"), "\\.cyjs$", full.names = TRUE))
}

# Node labels that differ from the class names used in the class table.
label_alias <- c("CDP-DAG" = "CDP_DAG", "LCL" = "MLCL")

json_value <- function(block, key) {
  m <- regmatches(block, regexec(paste0('"', key, '"\\s*:\\s*"([^"]*)"'), block))[[1]]
  if (length(m)) m[2] else NA_character_
}

update_file <- function(path) {
  txt <- rawToChar(readBin(path, "raw", file.info(path)$size))
  # data blocks of nodes contain no nested objects
  m <- gregexpr('"data"\\s*:\\s*\\{[^{}]*\\}', txt)[[1]]
  if (m[1] < 0) return(invisible(0L))
  blocks <- regmatches(txt, list(m))[[1]]
  changed <- 0L
  new_blocks <- vapply(blocks, function(b) {
    label <- json_value(b, "label")
    if (is.na(label)) label <- json_value(b, "name")
    if (is.na(label)) label <- json_value(b, "shared_name")
    if (is.na(label)) return(b)
    key <- if (label %in% names(label_alias)) label_alias[[label]] else label
    code <- lipidmaps_codes_for_pathway_class(key)
    has_field <- grepl('"LipidMAPS_ID"\\s*:', b)
    if (!nzchar(code)) return(b)
    if (has_field) {
      nb <- sub('("LipidMAPS_ID"\\s*:\\s*)"[^"]*"', paste0("\\1\"", code, "\""), b)
    } else {
      # insert as the first entry, copying the indentation/spacing of the block
      ind <- regmatches(b, regexec('\\{(\\r?\\n[ \\t]*)"', b))[[1]]
      sep <- if (grepl('" : ', b, fixed = TRUE)) " : " else ": "
      nb <- if (length(ind)) {
        sub("\\{", paste0("{", ind[2], '"LipidMAPS_ID"', sep, '"', code, '",'), b)
      } else {
        sub("\\{", paste0('{"LipidMAPS_ID"', sep, '"', code, '",'), b)
      }
    }
    if (!identical(nb, b)) changed <<- changed + 1L
    nb
  }, character(1), USE.NAMES = FALSE)
  regmatches(txt, list(m)) <- list(new_blocks)
  con <- file(path, "wb")
  writeBin(charToRaw(txt), con)
  close(con)
  message(sprintf("%s: %d node(s) updated", path, changed))
  invisible(changed)
}

invisible(lapply(files, update_file))
