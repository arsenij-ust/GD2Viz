mgraph <- igraph::upgrade_graph(readRDS(system.file("extdata", "substrate_graph.Rds", package = "GD2Viz")))

write_lines <- function(lines, ext = ".tsv") {
  f <- tempfile(fileext = ext)
  writeLines(lines, f)
  f
}

test_that("readTabularFile keeps sample names and detects the delimiter", {
  f_tsv <- write_lines(c("gene\tTCGA-AB-01\t1-sample", "B4GALNT1\t10\t3", "ST8SIA1\t0\t7"))
  f_csv <- write_lines(c("gene,TCGA-AB-01,1-sample", "B4GALNT1,10,3", "ST8SIA1,0,7"), ".csv")
  f_sc  <- write_lines(c("gene;TCGA-AB-01;1-sample", "B4GALNT1;10;3", "ST8SIA1;0;7"), ".txt")
  for (f in c(f_tsv, f_csv, f_sc)) {
    m <- readTabularFile(f, "counts")
    expect_equal(colnames(m), c("TCGA-AB-01", "1-sample"))
    expect_equal(rownames(m), c("B4GALNT1", "ST8SIA1"))
    expect_equal(unname(m[, 1]), c(10, 0))
  }
})

test_that("readTabularFile handles headers without identifier column and duplicated genes", {
  # write.table style: header has one field less than the data lines
  f <- write_lines(c("S1\tS2", "A\t1\t2", "A\t3\t4", "B\t5\t6"))
  m <- readTabularFile(f, "counts")
  expect_equal(rownames(m), c("A", "A", "B"))
  expect_equal(colnames(m), c("S1", "S2"))
})

test_that("readTabularFile skips featureCounts comments and annotation columns", {
  f <- write_lines(c("# Program:featureCounts v2.0.1",
                     "Geneid\tChr\tStart\tEnd\tStrand\tLength\tS1\tS2",
                     "ENSG00000135454\tchr12\t1\t10\t-\t2000\t5\t6"))
  expect_warning(m <- readTabularFile(f, "counts"), "Ignored non-count columns")
  expect_equal(colnames(m), c("S1", "S2"))
  expect_equal(rownames(m), "ENSG00000135454")
})

test_that("readTabularFile reads metadata with sample names in the first column", {
  f <- write_lines(c("sample\tgroup", "TCGA-AB-01\ttumor", "1-sample\tnormal"))
  md <- readTabularFile(f, "metadata")
  expect_equal(rownames(md), c("TCGA-AB-01", "1-sample"))
  expect_equal(colnames(md), "group")
  f_dup <- write_lines(c("sample\tgroup", "S1\ta", "S1\tb"))
  expect_error(readTabularFile(f_dup, "metadata"), "Duplicated sample names")
})

test_that("gene identifier types are detected", {
  expect_equal(detectGeneIdType(c("ENSG00000135454.12", "ENSG00000111728", "foo")), "ensembl")
  expect_equal(detectGeneIdType(c("B4GALNT1", "ST8SIA1")), "symbol")
  expect_error(detectGeneIdType(c("ENSMUSG00000006731", "ENSMUSG00000030283")), "human")
})

test_that("Ensembl IDs are mapped to the gene symbols of the network and summed", {
  counts <- matrix(c(1, 2, 3, 4, 5, 6, 7, 8, 9, 10), ncol = 2, byrow = TRUE,
                   dimnames = list(c("ENSG00000135454.12",   # B4GALNT1
                                     "ENSG00000177628.16",   # GBA1 -> network symbol GBA
                                     "ENSG00000111728",      # ST8SIA1
                                     "ENSG00000111728.3",    # same gene again -> summed
                                     "ENSG99999999999"),     # unknown -> removed
                                   c("S1", "S2")))
  h <- harmonizeGeneIds(counts, "auto", mgraph)
  expect_equal(h$report$id_type, "ensembl")
  expect_true(all(c("B4GALNT1", "GBA", "ST8SIA1") %in% rownames(h$counts)))
  expect_equal(unname(h$counts["ST8SIA1", ]), c(5 + 7, 6 + 8))
  expect_equal(h$report$n_unmapped, 1)
  expect_equal(h$report$n_merged, 1)
  expect_false("GBA" %in% h$report$missing_graph_genes)
})

test_that("current gene symbols of network genes are renamed (GBA1 -> GBA)", {
  counts <- matrix(1:4, ncol = 2, dimnames = list(c("GBA1", "B4GALNT1"), c("S1", "S2")))
  h <- harmonizeGeneIds(counts, "symbol", mgraph)
  expect_true("GBA" %in% rownames(h$counts))
  expect_equal(unname(h$report$renamed), "GBA")
  expect_equal(names(h$report$renamed), "GBA1")
  # an existing network symbol is not overwritten
  counts2 <- matrix(1:6, ncol = 2, dimnames = list(c("GBA1", "GBA", "B4GALNT1"), c("S1", "S2")))
  h2 <- harmonizeGeneIds(counts2, "symbol", mgraph)
  expect_equal(length(h2$report$renamed), 0)
})

test_that("prepareCountData accepts SummarizedExperiment and DESeqDataSet", {
  genes <- c("B4GALNT1", "ST8SIA1", "ST8SIA5", "B3GALT4")
  cnt <- matrix(c(10L, 0L, 5L, 7L, 3L, 9L, 2L, 1L), ncol = 2,
                dimnames = list(genes, c("S1", "S2")))
  cd <- S4Vectors::DataFrame(group = c("a", "b"), row.names = c("S1", "S2"))
  se <- SummarizedExperiment::SummarizedExperiment(assays = list(tpm = cnt / 2, counts = cnt), colData = cd)

  p <- suppressWarnings(prepareCountData(object = se, mgraph = mgraph))
  expect_s4_class(p$dds, "DESeqDataSet")
  expect_equal(DESeq2::counts(p$dds)[genes, ], cnt)
  expect_equal(SummarizedExperiment::colData(p$dds)$group, c("a", "b"))

  # first assay (tpm) would be rounded
  w <- testthat::capture_warnings(prepareCountData(object = se, assay_name = "tpm", mgraph = mgraph))
  expect_true(any(grepl("rounded", w)))
  expect_error(prepareCountData(object = se, assay_name = "foo", mgraph = mgraph), "not found")
  expect_error(prepareCountData(object = list(1), mgraph = mgraph), "DESeqDataSet or a SummarizedExperiment")

  dds <- DESeq2::DESeqDataSetFromMatrix(cnt, as.data.frame(cd), ~1)
  p2 <- suppressWarnings(prepareCountData(object = dds, mgraph = mgraph))
  expect_equal(DESeq2::counts(p2$dds)[genes, ], cnt)
})

test_that("prepareCountData checks counts and sample names", {
  cnt <- matrix(c(1, 2, 3, 4), ncol = 2, dimnames = list(c("B4GALNT1", "ST8SIA1"), c("S1", "S2")))
  md <- data.frame(group = c("a", "b"), row.names = c("S1", "S2"))
  # single metadata column / single sample work
  p <- suppressWarnings(prepareCountData(cnt[, 1, drop = FALSE], md, mgraph = mgraph))
  expect_equal(ncol(p$dds), 1)

  expect_error(prepareCountData(cnt, data.frame(group = "a", row.names = "S1"), mgraph = mgraph),
               "missing in the metadata")
  neg <- cnt; neg[1, 1] <- -1
  expect_error(prepareCountData(neg, md, mgraph = mgraph), "negative")
  na <- cnt; na[1, 1] <- NA
  expect_error(prepareCountData(na, md, mgraph = mgraph), "missing values")
  expect_warning(prepareCountData(cnt, md, mgraph = mgraph), "genes of the metabolic network are missing")
})
