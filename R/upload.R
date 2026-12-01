# Reading, checking and harmonizing user-provided count data -------------------
#
# Supported inputs:
#   * a count matrix (genes x samples) and a sample metadata table as delimited
#     text files (tab, comma or semicolon separated)
#   * an R object (.rds): DESeqDataSet or SummarizedExperiment
# Genes can be given as gene symbols or as human Ensembl gene IDs (with or
# without version suffix). Everything is converted to a DESeqDataSet with the
# gene symbols used by the GD2Viz network and training data.


#' Read a delimited text file (count matrix or sample metadata)
#'
#' Detects the delimiter (tab, comma or semicolon), keeps column names as they
#' are (no `check.names`), skips leading comment lines (e.g. featureCounts) and
#' uses the first column as row names when it holds identifiers.
#'
#' @param path Path to the file.
#' @param type `"counts"` (numeric matrix, genes x samples) or `"metadata"`
#'   (data frame, samples x variables).
#'
#' @return For `"counts"` a numeric matrix with gene identifiers as row names
#'   (duplicated identifiers are kept), for `"metadata"` a data frame with the
#'   sample names as row names.
#'
#' @examples
#' f <- tempfile(fileext = ".csv")
#' writeLines(c("gene,S-1,S-2", "B4GALNT1,10,3", "ST8SIA1,0,7"), f)
#' readTabularFile(f, "counts")
#'
#' @export
readTabularFile <- function(path, type = c("counts", "metadata")) {
  type <- match.arg(type)
  lines <- readLines(path, n = 200, warn = FALSE)
  lines <- lines[nzchar(trimws(lines))]
  skip <- 0
  while (length(lines) && startsWith(lines[1], "#")) {   # e.g. featureCounts header
    lines <- lines[-1]
    skip <- skip + 1
  }
  if (length(lines) < 2) {
    stop("The ", type, " file must contain a header line and at least one data line.")
  }

  seps <- c("\t", ",", ";")
  n_sep <- vapply(seps, function(s) lengths(regmatches(lines[1], gregexpr(s, lines[1], fixed = TRUE))), 1)
  if (all(n_sep == 0)) {
    stop("Could not detect the column delimiter of the ", type,
         " file (expected tab, comma or semicolon separated values).")
  }
  sep <- seps[which.max(n_sep)]

  # header and data are read separately: names are kept as they are and
  # duplicated identifiers do not fail as row names
  read <- function(...) utils::read.table(path, sep = sep, header = FALSE, quote = "\"",
                                          comment.char = "", stringsAsFactors = FALSE,
                                          strip.white = TRUE, check.names = FALSE, ...)
  header <- as.character(unlist(read(skip = skip, nrows = 1, colClasses = "character",
                                     na.strings = character(0))))
  df <- read(skip = skip + 1, na.strings = c("NA", ""))

  # the first column holds the identifiers; its header may be missing
  # (header with one field less than the data lines, e.g. write.table output)
  ids <- NULL
  if (length(header) == ncol(df) - 1) {
    ids <- as.character(df[[1]])
    df <- df[, -1, drop = FALSE]
    colnames(df) <- header
  } else if (length(header) == ncol(df)) {
    colnames(df) <- header
    first <- df[[1]]
    if (type == "metadata" || !is.numeric(first)) {
      ids <- as.character(first)
      df <- df[, -1, drop = FALSE]
    }
  } else {
    stop("The header of the ", type, " file has ", length(header), " fields, but the data lines have ",
         ncol(df), ". Please check the file format.")
  }
  if (is.null(ids)) {
    stop("The first column of the ", type, " file must contain the ",
         if (type == "counts") "gene identifiers." else "sample names.")
  }

  if (type == "metadata") {
    if (anyDuplicated(ids)) {
      stop("Duplicated sample names in the metadata file: ",
           paste(utils::head(unique(ids[duplicated(ids)]), 5), collapse = ", "))
    }
    rownames(df) <- ids
    return(df)
  }

  # counts: drop annotation columns (e.g. featureCounts Chr/Start/End/Strand/Length)
  annot <- intersect(colnames(df), c("Chr", "Start", "End", "Strand", "Length"))
  non_numeric <- colnames(df)[!vapply(df, is.numeric, logical(1))]
  drop <- union(annot, non_numeric)
  if (length(drop)) {
    warning("Ignored non-count columns of the counts file: ", paste(drop, collapse = ", "))
    df <- df[, setdiff(colnames(df), drop), drop = FALSE]
  }
  if (!ncol(df)) stop("The counts file does not contain numeric sample columns.")

  m <- as.matrix(df)
  rownames(m) <- ids
  m
}


#' Detect the type of gene identifiers
#'
#' @param ids Character vector of gene identifiers.
#' @return `"ensembl"` if most identifiers are human Ensembl gene IDs
#'   (ENSG..., optionally with version suffix), otherwise `"symbol"`.
#' @examples
#' detectGeneIdType(c("ENSG00000128274.17", "ENSG00000135454"))
#' detectGeneIdType(c("B4GALNT1", "ST8SIA1"))
#' @export
detectGeneIdType <- function(ids) {
  ids <- ids[!is.na(ids)]
  if (!length(ids)) return("symbol")
  if (mean(grepl("^ENS[A-Z]*G[0-9]{6,}", ids)) < 0.5) return("symbol")
  if (mean(grepl("^ENSG[0-9]{11}", ids)) < 0.5) {
    stop("Only human Ensembl gene IDs (ENSG...) are supported.")
  }
  "ensembl"
}


#' Validate a raw count matrix
#'
#' Errors for missing, negative or non-numeric values; non-integer values (e.g.
#' expected counts of RSEM/Salmon) are rounded with a warning.
#' @keywords internal
#' @noRd
checkCountMatrix <- function(m) {
  if (!is.numeric(m)) stop("The count data must be numeric.")
  if (!nrow(m) || !ncol(m)) stop("The count data does not contain any genes or samples.")
  if (is.null(colnames(m)) || anyNA(colnames(m)) || any(!nzchar(colnames(m)))) {
    stop("All samples (columns) of the count data must have a name.")
  }
  if (anyDuplicated(colnames(m))) {
    stop("Duplicated sample names in the count data: ",
         paste(utils::head(unique(colnames(m)[duplicated(colnames(m))]), 5), collapse = ", "))
  }
  if (anyNA(m)) {
    bad <- colnames(m)[colSums(is.na(m)) > 0]
    stop("The count data contains missing values (samples: ",
         paste(utils::head(bad, 5), collapse = ", "), ").")
  }
  if (any(m < 0)) stop("The count data contains negative values. Please provide raw counts.")
  if (any(m != round(m))) {
    warning("The count data contains non-integer values; they were rounded. ",
            "GD2Viz expects raw (not normalized) counts.")
    m <- round(m)
  }
  zero <- colnames(m)[colSums(m) == 0]
  if (length(zero)) {
    warning("Samples without any counts: ", paste(utils::head(zero, 5), collapse = ", "))
  }
  storage.mode(m) <- "integer"
  m
}


#' Gene symbol / Entrez ID map of the genes of the substrate graph
#' @keywords internal
#' @noRd
graphGeneMap <- function(mgraph) {
  m <- unique(data.frame(
    entrez = as.character(unlist(igraph::edge_attr(mgraph, "miriam.ncbigene"))),
    symbol = as.character(unlist(igraph::edge_attr(mgraph, "symbol"))),
    stringsAsFactors = FALSE
  ))
  m[!duplicated(m$entrez), ]
}


#' Harmonize gene identifiers of a count matrix
#'
#' Converts the row names of a count matrix to the gene symbols used by GD2Viz:
#' \itemize{
#'   \item Ensembl gene IDs (version suffixes are removed) are mapped to gene
#'     symbols with org.Hs.eg.db; genes of the metabolic network are mapped via
#'     their Entrez ID to the symbol used in the network. Unmapped IDs are
#'     removed.
#'   \item Gene symbols of network genes that are not found directly (e.g.
#'     current HGNC symbols such as "GBA1" for "GBA") are mapped via
#'     alias / Entrez ID to the symbol used in the network.
#'   \item Rows with the same resulting symbol are summed.
#' }
#'
#' @param counts Numeric matrix, genes x samples.
#' @param gene_id_type `"auto"`, `"symbol"` or `"ensembl"`.
#' @param mgraph Substrate graph (igraph) with the edge attributes `symbol` and
#'   `miriam.ncbigene`.
#'
#' @return A list with the harmonized `counts` and a `report` (list) with the
#'   detected identifier type, the number of input, unmapped and merged genes,
#'   renamed network genes and network genes missing in the data.
#'
#' @importFrom AnnotationDbi mapIds
#' @export
harmonizeGeneIds <- function(counts, gene_id_type = c("auto", "symbol", "ensembl"),
                             mgraph = readRDS(system.file("extdata", "substrate_graph.Rds",
                                                          package = "GD2Viz"))) {
  gene_id_type <- match.arg(gene_id_type)
  mgraph <- igraph::upgrade_graph(mgraph)
  ids <- trimws(as.character(rownames(counts)))
  if (gene_id_type == "auto") gene_id_type <- detectGeneIdType(ids)
  graph_map <- graphGeneMap(mgraph)
  map_ids <- function(keys, column, keytype, multi = "first") {
    keys <- keys[!is.na(keys) & nzchar(keys)]
    if (!length(keys)) return(if (multi == "list") list() else character(0))
    suppressMessages(AnnotationDbi::mapIds(org.Hs.eg.db::org.Hs.eg.db, keys = unique(keys),
                                           column = column, keytype = keytype,
                                           multiVals = multi))
  }

  report <- list(id_type = gene_id_type, n_input = length(ids), n_unmapped = 0L,
                 unmapped_examples = character(0), n_merged = 0L, renamed = character(0))

  if (gene_id_type == "ensembl") {
    ens <- sub("[.][0-9]+(_PAR_Y)?$", "", ids)           # ENSG...12.5 / _PAR_Y
    sym <- unname(map_ids(ens, "SYMBOL", "ENSEMBL")[ens])
    # network genes: Ensembl -> Entrez -> symbol of the network
    ez <- map_ids(ens, "ENTREZID", "ENSEMBL", multi = "list")[ens]
    graph_sym <- vapply(ez, function(e) {
      hit <- graph_map$symbol[graph_map$entrez %in% e]
      if (length(hit)) hit[1] else NA_character_
    }, "", USE.NAMES = FALSE)
    sym[!is.na(graph_sym)] <- graph_sym[!is.na(graph_sym)]
    unmapped <- is.na(sym) | !nzchar(sym)
    report$n_unmapped <- sum(unmapped)
    report$unmapped_examples <- utils::head(ids[unmapped], 5)
    counts <- counts[!unmapped, , drop = FALSE]
    ids <- sym[!unmapped]
  } else {
    # network genes not found directly: alias / current symbol -> Entrez -> network symbol
    missing_graph <- setdiff(graph_map$symbol, ids)
    if (length(missing_graph)) {
      candidates <- setdiff(ids, graph_map$symbol)
      ez <- map_ids(candidates, "ENTREZID", "ALIAS", multi = "list")
      missing_ez <- graph_map$entrez[graph_map$symbol %in% missing_graph]
      for (cand in names(ez)) {
        hit <- intersect(ez[[cand]], missing_ez)
        if (length(hit) == 1 && length(ez[[cand]]) == 1) {
          target <- graph_map$symbol[graph_map$entrez == hit]
          if (!target %in% ids) {
            ids[ids == cand] <- target
            report$renamed <- c(report$renamed, stats::setNames(target, cand))
            missing_ez <- setdiff(missing_ez, hit)
          }
        }
      }
    }
  }

  if (!length(ids)) {
    stop("None of the gene identifiers could be mapped to gene symbols.")
  }

  # sum rows with the same symbol
  dup <- duplicated(ids) | duplicated(ids, fromLast = TRUE)
  if (any(dup)) {
    report$n_merged <- sum(dup) - length(unique(ids[dup]))
    counts <- rowsum(counts, ids, reorder = FALSE)
  } else {
    rownames(counts) <- ids
  }

  report$n_genes <- nrow(counts)
  report$missing_graph_genes <- setdiff(graph_map$symbol, rownames(counts))
  list(counts = counts, report = report)
}


#' Prepare uploaded count data for the GD2 score computation
#'
#' Validates the input, harmonizes the gene identifiers (see
#' [harmonizeGeneIds()]) and returns a DESeqDataSet (design `~ 1`) with gene
#' symbols as row names.
#'
#' @param counts Count matrix or data frame (genes x samples). Used with `metadata`.
#' @param metadata Data frame with the sample metadata; row names are the sample names.
#' @param object A DESeqDataSet or SummarizedExperiment. If given, `counts` and
#'   `metadata` are ignored.
#' @param assay_name Assay of `object` with the raw counts. By default `"counts"`
#'   if present, otherwise the first assay.
#' @param gene_id_type `"auto"`, `"symbol"` or `"ensembl"`.
#' @param mgraph Substrate graph (igraph).
#'
#' @return A list with the DESeqDataSet `dds` and the `report` of [harmonizeGeneIds()].
#'
#' @importFrom SummarizedExperiment assayNames assay colData
#' @export
prepareCountData <- function(counts = NULL, metadata = NULL, object = NULL,
                             assay_name = NULL, gene_id_type = c("auto", "symbol", "ensembl"),
                             mgraph = readRDS(system.file("extdata", "substrate_graph.Rds",
                                                          package = "GD2Viz"))) {
  gene_id_type <- match.arg(gene_id_type)

  if (!is.null(object)) {
    if (!methods::is(object, "SummarizedExperiment")) {
      stop("The uploaded object must be a DESeqDataSet or a SummarizedExperiment (found: ",
           paste(class(object), collapse = ", "), ").")
    }
    an <- SummarizedExperiment::assayNames(object)
    if (!length(SummarizedExperiment::assays(object))) stop("The object does not contain any assay.")
    if (is.null(an)) an <- paste0("assay", seq_along(SummarizedExperiment::assays(object)))
    if (is.null(assay_name)) assay_name <- if ("counts" %in% an) "counts" else an[1]
    if (!assay_name %in% an) stop("Assay '", assay_name, "' not found in the object.")
    counts <- as.matrix(SummarizedExperiment::assays(object)[[match(assay_name, an)]])
    metadata <- as.data.frame(SummarizedExperiment::colData(object))
    if (is.null(rownames(counts))) stop("The object has no row names (gene identifiers).")
    if (is.null(colnames(counts))) colnames(counts) <- rownames(metadata)
  } else {
    if (is.null(counts) || is.null(metadata)) {
      stop("Please provide either a count matrix and the sample metadata or a DESeqDataSet/SummarizedExperiment object.")
    }
    counts <- as.matrix(counts)
    metadata <- as.data.frame(metadata)
  }

  counts <- checkCountMatrix(counts)

  # samples of the counts and the metadata
  missing_meta <- setdiff(colnames(counts), rownames(metadata))
  if (length(missing_meta)) {
    stop(length(missing_meta), " of ", ncol(counts), " samples of the count data are missing in the metadata (e.g. ",
         paste(utils::head(missing_meta, 3), collapse = ", "), "). The sample names (column names of the counts) ",
         "must match the sample names (first column) of the metadata.")
  }
  metadata <- metadata[colnames(counts), , drop = FALSE]

  harm <- harmonizeGeneIds(counts, gene_id_type, mgraph)
  miss <- harm$report$missing_graph_genes
  if (length(miss)) {
    shown <- paste(utils::head(miss, 10), collapse = ", ")
    if (length(miss) > 10) shown <- paste0(shown, " and ", length(miss) - 10, " more")
    warning(length(miss), " genes of the metabolic network are missing in the data ",
            "and contribute 0 to the reaction activity: ", shown)
  }

  dds <- suppressMessages(suppressWarnings(DESeq2::DESeqDataSetFromMatrix(
    countData = harm$counts, colData = metadata, design = ~1)))
  list(dds = dds, report = harm$report)
}


#' Human-readable summary of a gene identifier report
#' @keywords internal
#' @noRd
formatGeneReport <- function(report) {
  if (is.null(report)) return(character(0))
  out <- sprintf("Gene identifiers: %s (%s rows) → %s genes.",
                 if (report$id_type == "ensembl") "Ensembl gene IDs" else "gene symbols",
                 format(report$n_input, big.mark = ","), format(report$n_genes, big.mark = ","))
  if (report$n_unmapped > 0) {
    out <- c(out, sprintf("%s Ensembl IDs without gene symbol were removed (e.g. %s).",
                          format(report$n_unmapped, big.mark = ","),
                          paste(report$unmapped_examples, collapse = ", ")))
  }
  if (report$n_merged > 0) {
    out <- c(out, sprintf("%s rows with the same gene symbol were summed.",
                          format(report$n_merged, big.mark = ",")))
  }
  if (length(report$renamed)) {
    out <- c(out, paste0("Renamed to the gene symbols of the network: ",
                         paste(names(report$renamed), "→", report$renamed, collapse = ", "), "."))
  }
  out
}
