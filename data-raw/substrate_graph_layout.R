## -----------------------------------------------------------------------------
## Builds inst/extdata/substrate_graph_layout.tsv
##
## Node coordinates of the substrate graph for the interactive network views of
## the app (e.g. the selection of the GD2 model reactions). KEGG pathway images
## are copyrighted, so the KEGG map is not reused. Instead, the network is laid
## out after the textbook scheme of glycosphingolipid metabolism:
##   * sphingolipid core (de novo synthesis -> ceramide -> GlcCer/GalCer) on
##     the left, lactosylceramide as central hub,
##   * ganglio series as grid (rows: 0-, a-, b-, c-series; columns: elongation
##     steps) at the top right,
##   * globo/isoglobo series in the middle right,
##   * lacto/neolacto series (layered layout) at the bottom right.
## Every node is assigned to the KEGG pathway most of its edges belong to (used
## for colouring). Coordinates are grid units (scaled below) and can be edited.
##
## Usage (from the package root):  Rscript data-raw/substrate_graph_layout.R
## -----------------------------------------------------------------------------

suppressPackageStartupMessages(library(igraph))

out_file <- "inst/extdata/substrate_graph_layout.tsv"
unit_x <- 230
unit_y <- 95

g <- upgrade_graph(readRDS("inst/extdata/substrate_graph.Rds"))
V(g)$name <- as.character(unlist(V(g)$name))
V(g)$label <- as.character(unlist(V(g)$label))

pathway_names <- c(
  hsa00600 = "Sphingolipid metabolism",
  hsa00601 = "Glycosphingolipid biosynthesis - lacto and neolacto series",
  hsa00603 = "Glycosphingolipid biosynthesis - globo and isoglobo series",
  hsa00604 = "Glycosphingolipid biosynthesis - ganglio series"
)

## manual positions (grid units) ------------------------------------------------
manual <- read.table(header = TRUE, colClasses = c("character", "numeric", "numeric"), text = "
id      x     y
C00065  0     0.3
C00154  0     1.7
C02934  1     1
C00836  2     1
C01120  2     3
C00346  3     4
C12126  3     1
C12144  3    -0.6
C12145  4    -0.6
C00195  4     1
C02960  4.6   -0.2
C00550  5     0
C00319  4     2.6
C06124  3.3   3.4
C01190  5.6   1
C01290  7     1
C02686  5     3
C06125  5.6   4
C06126  6.2   3
C06127  7.2   3
C06128  4.4   4
C03405  7.4   -0.3
C22467  8.4   -0.3
00123   8    -6.5
00124   9    -6.5
00125   10   -6.5
00126   11   -7.1
00127   11   -5.9
00108   8    -4.7
00109   9    -4.7
00110   10   -4.7
00111   11   -4.7
00112   12   -5.2
00128   12   -4.2
00113   8    -3.1
00114   9    -3.1
00115   10   -3.1
00116   11   -3.1
00117   12   -3.6
00129   12   -2.6
00118   8    -1.5
00119   9    -1.5
00120   10   -1.5
00093   8.4   2.2
00094   9.4   2.2
00095   10.4  1.5
00097   10.4  2.4
11492   10.4  3.3
00098   11.4  2.0
00099   11.4  2.8
13080   11.4  3.6
13081   12.4  3.6
00403   8.4   4.4
00392   9.4   4.4
02977   10.4  4.4
00103   11.4  4.6
00104   12.4  4.6
")

## lacto/neolacto series: tree layout (growing to the right) of the remaining
## nodes; roots are the nodes without incoming edges inside this block
rest <- setdiff(V(g)$name, manual$id)
sub <- induced_subgraph(g, rest)
roots <- V(sub)$name[degree(sub, mode = "in") == 0]
# order roots by their size so that the large Lc3Cer tree comes first
roots <- roots[order(-vapply(roots, function(r) length(subcomponent(sub, r, mode = "out")), 1))]
lay <- layout_as_tree(sub, root = match(roots, V(sub)$name), mode = "out")
auto <- data.frame(
  id = V(sub)$name,
  x = 8 + (max(lay[, 2]) - lay[, 2]) * 1.15,      # tree depth -> columns
  y = 6 + (lay[, 1] - min(lay[, 1])) * 0.75,      # siblings -> rows
  stringsAsFactors = FALSE
)

pos <- rbind(manual, auto)
stopifnot(setequal(pos$id, V(g)$name), !any(duplicated(pos$id)))

## pathway of a node: most frequent pathway of its incident edges --------------
edges <- igraph::as_data_frame(g, what = "edges")
edges$pathway_id <- vapply(edges$miriam.kegg.pathway, function(x) unique(unlist(x))[1], "")
node_pathway <- vapply(V(g)$name, function(n) {
  p <- c(edges$pathway_id[edges$from == n], edges$pathway_id[edges$to == n])
  names(sort(table(p), decreasing = TRUE))[1]
}, "")
node_pathway["C01290"] <- "hsa00600"  # lactosylceramide: hub of all series

res <- data.frame(
  id = V(g)$name,
  label = V(g)$label,
  x = round(pos$x[match(V(g)$name, pos$id)] * unit_x),
  y = round(pos$y[match(V(g)$name, pos$id)] * unit_y),
  pathway_id = unname(node_pathway),
  pathway = unname(pathway_names[node_pathway]),
  stringsAsFactors = FALSE
)

write.table(res, out_file, sep = "\t", quote = FALSE, row.names = FALSE)
message("Wrote layout of ", nrow(res), " nodes to ", out_file)
