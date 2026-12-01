# Reaction activity scores (RAS) and transition probabilities -----------------
#
# RAS of a reaction are computed from its gene-protein-reaction (GPR) rule:
#   * AND (e.g. subunits of a complex)  -> minimum of the operands
#   * OR  (e.g. isoenzymes)             -> sum of the operands
# Rules are evaluated as a tree, i.e. "A and (B or C)" gives min(A, B + C).
# The rules of the KEGG reactions of the substrate graph are stored in
# inst/extdata/reaction_gpr_rules.tsv (built by data-raw/reaction_gpr_rules.R).
# Reactions without a rule fall back to the sum over all genes of the edge.


#' Load the Gene-Protein-Reaction Rules of the Substrate Graph
#'
#' Reads the GPR rule lookup table shipped with GD2Viz
#' (`inst/extdata/reaction_gpr_rules.tsv`). KEGG is the primary data source
#' (gene sets), the AND/OR logic is taken from the Human1 genome-scale
#' metabolic model (Robinson et al. 2020).
#'
#' @param file Path to a tab-separated rule table with at least the columns
#'   `reaction`, `rule_symbol` and `rule_entrez`.
#'
#' @return A data frame with one row per KEGG reaction. `rule_symbol` and
#'   `rule_entrez` contain the rule with gene symbols and Entrez IDs,
#'   `rule_class` is one of "single", "OR", "AND" or "AND+OR".
#'
#' @examples
#' rules <- getReactionRules()
#' table(rules$rule_class)
#' rules[rules$rule_class == "AND+OR", c("reaction", "rule_symbol")]
#'
#' @export
getReactionRules <- function(file = system.file("extdata", "reaction_gpr_rules.tsv",
                                                package = "GD2Viz")) {
  if (!nzchar(file) || !file.exists(file)) {
    stop("GPR rule file not found: ", file)
  }
  utils::read.delim(file, colClasses = "character", na.strings = "")
}


#' Parse a Gene-Protein-Reaction Rule
#'
#' @param rule A GPR rule such as `"A and (B or C)"`.
#' @return A nested list: either a gene identifier (character) or
#'   `list(op = "and"|"or", args = list(...))`.
#' @keywords internal
#' @noRd
parseGPR <- function(rule) {
  if (is.null(rule) || is.na(rule) || !nzchar(trimws(rule))) return(NULL)
  tok <- regmatches(rule, gregexpr("[()]|[^[:space:]()]+", rule, perl = TRUE))[[1]]
  pos <- 1L
  peek <- function() if (pos <= length(tok)) tolower(tok[pos]) else ""
  node <- function(op, args) if (length(args) == 1L) args[[1L]] else list(op = op, args = args)
  parse_or <- function() {
    args <- list(parse_and())
    while (peek() == "or") { pos <<- pos + 1L; args <- c(args, list(parse_and())) }
    node("or", args)
  }
  parse_and <- function() {
    args <- list(parse_atom())
    while (peek() == "and") { pos <<- pos + 1L; args <- c(args, list(parse_atom())) }
    node("and", args)
  }
  parse_atom <- function() {
    t <- peek()
    if (t == "(") {
      pos <<- pos + 1L
      res <- parse_or()
      if (peek() != ")") stop("Missing closing bracket in GPR rule: ", rule)
      pos <<- pos + 1L
      return(res)
    }
    if (t %in% c("", ")", "and", "or")) stop("Malformed GPR rule: ", rule)
    pos <<- pos + 1L
    tok[pos - 1L]
  }
  res <- parse_or()
  if (pos <= length(tok)) stop("Unexpected token '", tok[pos], "' in GPR rule: ", rule)
  res
}

#' Genes of a parsed GPR rule
#' @keywords internal
#' @noRd
gprGenes <- function(tree) {
  if (is.null(tree)) return(character())
  if (is.character(tree)) return(tree)
  unique(unlist(lapply(tree$args, gprGenes), use.names = FALSE))
}

#' Evaluate a parsed GPR rule for all samples at once
#'
#' Missing genes (not in `expr`) and `NA` values are ignored, analogous to
#' `sum(..., na.rm = TRUE)`; a rule without any measured gene gives 0.
#'
#' @param tree Parsed rule (see `parseGPR()`).
#' @param expr Numeric matrix, genes x samples.
#' @return Numeric vector of length `ncol(expr)`.
#' @keywords internal
#' @noRd
evalGPR <- function(tree, expr) {
  ev <- function(nd) {
    if (is.null(nd)) return(NULL)
    if (is.character(nd)) {
      i <- match(nd, rownames(expr))
      if (is.na(i)) return(NULL)
      return(expr[i, ])
    }
    vals <- lapply(nd$args, ev)
    vals <- vals[!vapply(vals, is.null, logical(1))]
    if (!length(vals)) return(NULL)
    if (nd$op == "or") {
      # colSums() accumulates like sum(), i.e. identical to the former
      # rule-free implementation sum(expr[genes], na.rm = TRUE)
      colSums(do.call(rbind, vals), na.rm = TRUE)
    } else {
      do.call(pmin, c(vals, na.rm = TRUE))
    }
  }
  res <- ev(tree)
  if (is.null(res)) return(rep(0, ncol(expr)))
  res[is.na(res)] <- 0
  unname(res)
}

#' Build the rule (parsed tree) for every edge of a graph
#'
#' The rule of an edge is taken from `rules` when its reaction has a rule whose
#' genes are identical to the genes annotated to the edge; otherwise the edge
#' gets an OR rule over all its genes (sum of the expression values).
#' @keywords internal
#' @noRd
edgeRules <- function(igraph, gene_column = "symbol",
                      rowname_column = "miriam.kegg.reaction",
                      rules = getReactionRules(), rule_column = NULL) {
  n_edges <- igraph::ecount(igraph)
  if (n_edges == 0) return(list())

  genes <- igraph::edge_attr(igraph, gene_column)
  if (is.null(genes)) genes <- vector("list", n_edges)
  genes <- lapply(genes, function(x) {
    x <- unique(as.character(unlist(x)))
    x[!is.na(x) & nzchar(x)]
  })

  reactions <- igraph::edge_attr(igraph, rowname_column)
  rule_map <- NULL
  if (!is.null(rules) && !is.null(reactions)) {
    if (is.null(rule_column)) {
      rule_column <- switch(gene_column,
                            symbol = "rule_symbol",
                            miriam.ncbigene = "rule_entrez",
                            NULL)
    }
    if (!is.null(rule_column) && rule_column %in% colnames(rules)) {
      rule_map <- stats::setNames(rules[[rule_column]], rules$reaction)
    }
  }

  lapply(seq_len(n_edges), function(i) {
    or_rule <- function() {
      if (!length(genes[[i]])) return(NULL)
      if (length(genes[[i]]) == 1L) genes[[i]] else list(op = "or", args = as.list(genes[[i]]))
    }
    if (is.null(rule_map)) return(or_rule())
    r <- unique(as.character(unlist(reactions[[i]])))
    if (length(r) != 1L || is.na(rule_map[r])) return(or_rule())
    tree <- parseGPR(rule_map[[r]])
    if (!setequal(gprGenes(tree), genes[[i]])) return(or_rule())
    tree
  })
}


#' Compute Reaction Activity per Graph Edge
#'
#' Computes the reaction activity of every edge of the graph for all samples
#' at once. The activity is obtained from the GPR rule of the edge's reaction
#' (AND = minimum, OR = sum, evaluated as a tree); edges without a rule get the
#' sum of the expression of their genes.
#'
#' @param igraph An igraph object; edges carry gene identifiers in `gene_column`.
#' @param counts A numeric matrix or data frame (genes x samples) or a named
#'   numeric vector (one sample).
#' @param gene_column Edge attribute holding the gene identifiers.
#' @param rowname_column Edge attribute holding the reaction identifiers.
#' @param rules GPR rule table (see [getReactionRules()]) or `NULL` to sum all
#'   genes of an edge (rule-free behaviour of GD2Viz <= 0.01.2).
#' @param rule_column Column of `rules` to use. By default `"rule_symbol"` for
#'   `gene_column = "symbol"` and `"rule_entrez"` for
#'   `gene_column = "miriam.ncbigene"`; rules are not used for other columns.
#'
#' @return A numeric matrix (edges x samples). Row names are the reaction IDs
#'   (if available).
#'
#' @examples
#' library(igraph)
#' g <- make_graph(c(1, 2, 2, 3))
#' E(g)$miriam.kegg.reaction <- c("R1", "R2")
#' E(g)$symbol <- list(c("a", "b"), "c")
#' counts <- matrix(1:6, nrow = 3, dimnames = list(c("a", "b", "c"), c("S1", "S2")))
#' computeEdgeActivity(g, counts, rules = NULL)
#' rules <- data.frame(reaction = "R1", rule_symbol = "a and b")
#' computeEdgeActivity(g, counts, rules = rules)
#'
#' @export
computeEdgeActivity <- function(igraph, counts, gene_column = "symbol",
                                rowname_column = "miriam.kegg.reaction",
                                rules = getReactionRules(), rule_column = NULL) {
  if (is.null(dim(counts))) {
    counts <- matrix(counts, ncol = 1, dimnames = list(names(counts), NULL))
  }
  counts <- as.matrix(counts)

  trees <- edgeRules(igraph, gene_column, rowname_column, rules, rule_column)
  needed <- unique(unlist(lapply(trees, gprGenes), use.names = FALSE))
  expr <- counts[match(intersect(needed, rownames(counts)), rownames(counts)), , drop = FALSE]
  storage.mode(expr) <- "double"

  res <- matrix(0, nrow = length(trees), ncol = ncol(counts),
                dimnames = list(NULL, colnames(counts)))
  for (i in seq_along(trees)) {
    res[i, ] <- evalGPR(trees[[i]], expr)
  }

  reactions <- igraph::edge_attr(igraph, rowname_column)
  if (!is.null(reactions) && length(trees)) {
    rownames(res) <- vapply(reactions, function(x) paste(unlist(x), collapse = ";"), "", USE.NAMES = FALSE)
  }
  res
}


#' Assign Sample Expression Values to Graph Edges
#'
#' Computes the reaction activity of every edge for one sample (see
#' [computeEdgeActivity()]) and either returns it or stores it as edge
#' attribute.
#'
#' @param igraph An igraph object representing the graph to which sample expression data should be assigned.
#' @param sample_expr A named numeric vector containing sample expression values for individual genes. The names of the vector should correspond to gene identifiers used in the gene_column.
#' @param gene_column A character string specifying the name of the edge attribute in the graph that contains gene identifiers. Defaults to "symbol".
#' @param attr_name A character string specifying the name of the edge attribute to which the aggregated sample expression values should be assigned. Defaults to "edge_sum".
#' @param output_graph A logical value indicating whether the function should return the graph with assigned edge attributes (TRUE) or just a vector of aggregated expression values (FALSE). Defaults to FALSE.
#' @param rowname_column Edge attribute holding the reaction identifiers (used to look up the GPR rules).
#' @param rules GPR rule table (see [getReactionRules()]) or `NULL` to sum all genes of an edge.
#'
#' @return If `output_graph` is TRUE, returns a modified igraph object with edge attributes assigned. If `output_graph` is FALSE, returns a numeric vector containing the reaction activity of each edge.
#'
#' @importFrom igraph E edge_attr
#' @export
#'
#' @examples
#' # Create a sample igraph object
#' library(igraph)
#' g <- make_ring(10)
#' E(g)$symbol <- sample(letters, 10, replace = TRUE)
#'
#' # Create a sample expression vector
#' sample_expr <- setNames(runif(26), letters)
#'
#' # Assign sample expression values to graph edges
#' g_with_expr <- assignSampleExpression(g, sample_expr, output_graph = TRUE)
#'
#' # Get the aggregated sample expression values as a vector
#' edge_expr_vec <- assignSampleExpression(g, sample_expr, output_graph = FALSE)
assignSampleExpression <- function(igraph, sample_expr, gene_column = "symbol",
                                   attr_name = "edge_sum", output_graph = FALSE,
                                   rowname_column = "miriam.kegg.reaction",
                                   rules = getReactionRules()) {
  edge_vec <- unname(computeEdgeActivity(igraph, sample_expr, gene_column = gene_column,
                                         rowname_column = rowname_column, rules = rules)[, 1])
  if (output_graph) {
    if (length(edge_vec)) {
      igraph <- igraph::set_edge_attr(igraph, attr_name, value = edge_vec)
    }
    return(igraph)
  }
  edge_vec
}


#' Compute Reaction Activity Values for Graph Edges
#'
#' Computes reaction activity scores (RAS) from gene expression data using the
#' GPR rules of the reactions: AND-connected genes (e.g. subunits) contribute
#' their minimum, OR-connected genes (e.g. isoenzymes) their sum. Rules are
#' evaluated as a tree (`"A and (B or C)"` gives `min(A, B + C)`). Reactions
#' without a rule get the sum over all genes of the edge.
#'
#' @param igraph An igraph object representing the graph to which reaction activity values should be assigned.
#' @param counts A numeric matrix or data frame containing gene expression counts data. Each column represents a sample, and each row corresponds to a gene.
#' @param gene_column A character string specifying the name of the edge attribute in the graph that contains gene identifiers. Defaults to "symbol".
#' @param attr_name A character string specifying the name of the edge attribute to which the computed reaction activity values should be assigned. Defaults to "edge_sum".
#' @param output_graph A logical value indicating whether the function should return the modified graph with assigned edge attributes (TRUE) or a matrix of computed reaction activities (FALSE). Defaults to FALSE.
#' @param rowname_column Edge attribute holding the reaction identifiers; used as row names and to look up the GPR rules.
#' @param rules GPR rule table (see [getReactionRules()]) or `NULL` to sum all genes of an edge.
#'
#' @return If `output_graph` is TRUE, returns a list of modified igraph objects (one per sample) with assigned reaction activity edge attributes. If `output_graph` is FALSE, returns a matrix of reaction activities (reactions x samples; duplicated reactions are kept once).
#'
#' @importFrom igraph edge_attr
#' @export
#'
#' @examples
#' # Create a sample igraph object
#' library(igraph)
#' g <- make_ring(10)
#' E(g)$symbol <- sample(letters, 10, replace = TRUE)
#'
#' # Create a sample counts matrix
#' counts <- matrix(runif(260), nrow = 26, dimnames = list(letters, paste0("Sample", 1:10)))
#'
#' # Compute reaction activity values and modify the graph
#' g_with_activity <- computeReactionActivity(g, counts, output_graph = TRUE)
#'
#' # Compute reaction activity values and get as a data frame
#' reaction_activity_df <- computeReactionActivity(g, counts, output_graph = FALSE)
computeReactionActivity <- function(igraph, counts, gene_column = "symbol",
                                    attr_name = "edge_sum", output_graph = FALSE,
                                    rowname_column = "miriam.kegg.reaction",
                                    rules = getReactionRules()) {
  W <- computeEdgeActivity(igraph, counts, gene_column = gene_column,
                           rowname_column = rowname_column, rules = rules)

  if (output_graph) {
    res <- lapply(seq_len(ncol(W)), function(s) {
      if (nrow(W)) igraph::set_edge_attr(igraph, attr_name, value = unname(W[, s])) else igraph
    })
    names(res) <- colnames(W)
    return(res)
  }

  if (!is.null(rownames(W))) {
    W <- W[!duplicated(rownames(W)), , drop = FALSE]
  }
  W
}


#' Get Edge Weight N Steps Away
#'
#' The `getEdgeWeightNStepsAway` function finds the weight of an edge that is a certain number of steps away from a specified node in a graph. This function is used within the context of the `computeTransitionProbability` function to calculate transition probabilities along paths.
#'
#' @param g A numeric matrix representing the adjacency matrix of the graph. The matrix should contain edge weights as its values.
#' @param start_col An integer specifying the column index of the starting node.
#' @param start_row An integer specifying the row index of the starting node.
#'
#' @return If the edge is not reachable due to no incoming edges, the function returns NULL. If the edge is reachable, the function returns the weight of the edge that is a certain number of steps away.
#'
#' @note The function assumes that the input graph is represented as an adjacency matrix with non-negative edge weights.
#'
#' @export
#'
#' @examples
#' # Create a sample adjacency matrix
#' g <- matrix(c(0, 1, 2, 0, 0, 0, 1, 0, 0), nrow = 3, byrow = TRUE)
#'
#' # Get the weight of an edge n steps away
#' weight <- getEdgeWeightNStepsAway(g, 2, 3)
getEdgeWeightNStepsAway <- function(g, start_col, start_row) {
  current_col <- start_col
  current_row <- start_row

  prev_cols <- current_row
  prev_rows <- which(g[, prev_cols] != 0)

  if (length(prev_rows) == 0) {
    # No incoming edge, n steps away not reachable
    return(NULL)
  } else {
    # Find the maximum weight among incoming edges
    max_weight <- max(g[prev_rows, prev_cols])
    # Find the indices of the incoming edge(s) with the maximum weight
    max_indices <- which(g[prev_rows, prev_cols] == max_weight)
    # If there are multiple edges with the same maximum weight, select one randomly
    max_index <- resample(max_indices, 1)

    # Follow the selected incoming edge to the previous node
    current_col <- prev_cols[1]
    current_row <- prev_rows[max_index]

    if (g[current_row, current_col] == 1) {
      return(getEdgeWeightNStepsAway(g, current_col, current_row))
    } else {
      return(g[current_row, current_col])
    }
  }
  return(NULL)
}


#' Assign Transition Probabilities to Graph Edges
#'
#' The `assignTP` function assigns transition probabilities to edges in an input graph based on the specified transition probability data. This function enhances a graph's edges with additional attributes representing transition probabilities associated with specific reactions or entities. It is used within the context of the `computeTransitionProbability` function.
#'
#' @param igraph An igraph object representing the graph to which transition probabilities should be assigned.
#' @param transition_probability A named numeric vector containing transition probabilities for individual reactions or entities. The names of the vector should correspond to the identifiers used in the specified column.
#' @param column A character string specifying the name of the edge attribute in the graph that contains identifiers for reactions or entities. Defaults to "miriam.kegg.reaction".
#' @param attr_name A character string specifying the name of the edge attribute to which the transition probabilities should be assigned. Defaults to "tp".
#'
#' @return The input igraph object with the transition probabilities assigned as edge attributes.
#'
#' @importFrom igraph E edge_attr
#' @export
#'
#' @examples
#' # Create a sample igraph object
#' library(igraph)
#' g <- make_ring(10)
#' E(g)$`miriam.kegg.reaction` <- sample(letters[1:5], 10, replace = TRUE)
#'
#' # Create a sample transition probability vector
#' tp <- setNames(runif(5), letters[1:5])
#'
#' # Assign transition probabilities to graph edges
#' g_with_tp <- assignTP(g, tp)
assignTP <- function(igraph, transition_probability, column = "miriam.kegg.reaction", attr_name = "tp") {
  if (igraph::ecount(igraph) == 0) return(igraph)
  reactions <- vapply(igraph::edge_attr(igraph, column),
                      function(x) unique(unlist(x))[1], character(1))
  igraph::set_edge_attr(igraph, attr_name, value = unname(transition_probability[reactions]))
}


#' Transition probabilities from an edge weight matrix (internal core)
#'
#' @param graph igraph object (the network topology).
#' @param W Numeric matrix, edges x samples (edge order of `graph`).
#' @param attr_rownames Edge attribute with the reaction identifiers.
#' @param target_node,pass_through,mgraph See [computeTransitionProbability()].
#' @param tp1 Optional precomputed step-1 transition probabilities
#'   (as returned with `target_node = NULL`, `pass_through = FALSE`).
#' @keywords internal
#' @noRd
transitionProbabilityFromWeights <- function(graph, W, attr_rownames,
                                             target_node = NULL, pass_through = FALSE,
                                             mgraph = graph, tp1 = NULL) {
  if (pass_through) target_node <- NULL
  if (is.null(dim(W))) W <- matrix(W, ncol = 1)

  edges <- igraph::as_data_frame(graph, what = "edges")
  reactions <- igraph::edge_attr(graph, attr_rownames)
  reaction_ids <- if (is.null(reactions)) character(0) else
    vapply(reactions, function(x) paste(unlist(x), collapse = ";"), "", USE.NAMES = FALSE)

  ## step length 1: weight of an edge / sum of the weights of all outgoing
  ## edges of its source node
  if (is.null(tp1)) {
    if (nrow(W) == 0 || length(reaction_ids) != nrow(W)) {
      res <- matrix(numeric(0), nrow = 0, ncol = ncol(W), dimnames = list(NULL, colnames(W)))
    } else {
      W[is.na(W)] <- 0
      # Equivalent to the row-normalized adjacency matrix: the transition
      # probability of an edge is its weight (parallel edges summed up) divided
      # by the row sum of its source node, i.e. the weights of all outgoing
      # edges (directed) or all incident edges (undirected). Weights are summed
      # with colSums() in the column order of the adjacency matrix to give
      # results identical to the former implementation.
      el <- igraph::as_edgelist(graph, names = FALSE)
      ne <- nrow(el)
      if (igraph::is_directed(graph)) {
        inc <- data.frame(node = el[, 1], other = el[, 2], edge = seq_len(ne))
      } else {
        inc <- data.frame(node = c(el[, 1], el[, 2]), other = c(el[, 2], el[, 1]),
                          edge = c(seq_len(ne), seq_len(ne)))
        inc <- inc[!(duplicated(inc$edge) & inc$node == inc$other), ]  # loops once
      }
      inc <- inc[order(inc$node, inc$other, inc$edge), ]
      numer <- W
      denom <- matrix(0, nrow = ne, ncol = ncol(W))
      for (rows in split(seq_len(nrow(inc)), inc$node)) {
        d <- inc[rows, ]
        cells <- split(d$edge, d$other)   # adjacency cells of this row
        cell_sums <- lapply(cells, function(e) colSums(W[e, , drop = FALSE]))
        row_sum <- colSums(do.call(rbind, cell_sums))
        for (k in seq_along(cells)) {
          e <- cells[[k]]
          e <- e[el[e, 1] == d$node[1]]  # edges whose source is this node
          if (!length(e)) next
          if (length(cells[[k]]) > 1) numer[e, ] <- rep(cell_sums[[k]], each = length(e))
          denom[e, ] <- rep(row_sum, each = length(e))
        }
      }
      res <- numer / denom
      res[is.nan(res)] <- 0
      dimnames(res) <- list(reaction_ids, colnames(W))
      res <- stats::na.omit(res)
      attr(res, "na.action") <- NULL
      res <- res[!duplicated(rownames(res)), , drop = FALSE]
    }
  } else {
    res <- tp1
  }

  ## path-based: product of the transition probabilities along all simple
  ## paths starting at the target node; a reaction gets the value of the path
  ## that ends with it
  if (!is.null(target_node)) {
    path_list <- igraph::all_simple_paths(graph, from = target_node)
    path_tp <- vector("list", length(path_list))
    last_reaction <- character(length(path_list))

    for (p in seq_along(path_list)) {
      VP <- names(path_list[[p]]) %||% as.integer(path_list[[p]])
      EP <- rep(VP, each = 2)[-1]
      EP <- EP[-length(EP)]
      eid <- igraph::get_edge_ids(mgraph, EP)
      r <- unlist(igraph::edge_attr(mgraph, attr_rownames, eid))
      last_reaction[p] <- utils::tail(r, n = 1)
      m <- res[r, , drop = FALSE]
      path_tp[[p]] <- if (nrow(m) > 1) apply(m, 2, prod) else m[1, ]
    }

    res3 <- matrix(unlist(path_tp, use.names = FALSE), nrow = length(path_tp),
                   byrow = TRUE, dimnames = list(last_reaction, colnames(res)))

    # reactions not reached from the target node get 0
    missing_edges <- setdiff(reaction_ids, rownames(res3))
    res3 <- rbind(res3, matrix(0, nrow = length(missing_edges), ncol = ncol(res3),
                               dimnames = list(missing_edges, colnames(res3))))
    res <- res3[rownames(res), , drop = FALSE]
  }

  ## pass-through (recursive): reactions with a transition probability of 1
  ## (single outgoing edge) inherit the highest transition probability among
  ## the incoming edges of their source node (walking further upstream while
  ## this value is 1)
  if (pass_through && nrow(res) > 0) {
    nodes <- vertexNames(graph)
    if (is.null(nodes)) nodes <- as.character(seq_len(igraph::vcount(graph)))
    from_chr <- as.character(edges$from)
    to_chr <- as.character(edges$to)
    ft_idx <- cbind(match(from_chr, nodes), match(to_chr, nodes))
    # undirected graphs have a symmetric adjacency matrix
    if (!igraph::is_directed(graph)) ft_idx <- rbind(ft_idx, ft_idx[, 2:1])
    edge_rows <- rep(seq_along(from_chr), length.out = nrow(ft_idx))

    # edges of each reaction (as in the original implementation: only
    # reactions with exactly one edge are adjusted)
    edge_of_reaction <- lapply(rownames(res), function(r) which(reaction_ids == r))
    res_dimnames <- dimnames(res)

    res <- apply(res, 2, function(x) {
      adm <- matrix(0, nrow = length(nodes), ncol = length(nodes),
                    dimnames = list(nodes, nodes))
      adm[ft_idx] <- unname(x[reaction_ids[edge_rows]])

      vapply(seq_along(x), function(i) {
        if (x[i] != 1) return(unname(x[i]))
        e <- edge_of_reaction[[i]]
        if (length(e) != 1) return(1)
        new_weight <- tryCatch(
          getEdgeWeightNStepsAway(adm, to_chr[e], from_chr[e]),
          error = function(err) 1
        )
        if (is.null(new_weight)) 1 else unname(new_weight)
      }, numeric(1))
    })
    res <- matrix(res, nrow = length(res_dimnames[[1]]), dimnames = res_dimnames)
  }
  res
}


`%||%` <- function(a, b) if (is.null(a)) b else a


#' Compute Transition Probabilities for Graph Edges
#'
#' The `computeTransitionProbability` function computes transition probabilities for edges in a list of igraph objects based on adjacency and edge attributes. The transition probability of an edge is its weight divided by the sum of the weights of all outgoing edges of its source node. Optionally, transition probabilities are multiplied along the paths starting at a target node, or adjusted recursively (pass-through).
#'
#' @param igraph_list A list of igraph objects (one per sample, same topology) for which transition probabilities are to be computed.
#' @param attr_name A character string specifying the name of the edge attribute in the graph that contains the edge weights.
#' @param attr_rownames A character string specifying the name of the edge attribute that provides row names for the transition probability matrix.
#' @param target_node An optional character string specifying the target node from which paths are considered. Defaults to NULL.
#' @param pass_through A logical value indicating whether to compute transition probabilities with an additional step (recursive adjustment). Defaults to FALSE.
#' @param mgraph The metabolic network (igraph) used to look up the edges of the paths. Defaults to the first graph of `igraph_list`.
#'
#' @return A matrix of computed transition probabilities. Rows correspond to edge attributes specified by `attr_rownames`, and columns correspond to the igraph objects in `igraph_list` (samples).
#'
#' @importFrom igraph as_data_frame E edge_attr all_simple_paths get_edge_ids
#' @export
#'
#' @examples
#' # Create a list of sample igraph objects
#' library(igraph)
#' g1 <- make_ring(10)
#' g2 <- make_ring(10)
#' E(g1)$`miriam.kegg.reaction` <- sample(letters[1:5], 10, replace = TRUE)
#' E(g2)$`miriam.kegg.reaction` <- sample(letters[1:5], 10, replace = TRUE)
#' igraph_list <- list(g1, g2)
#'
#' # Compute transition probabilities
#' transition_probs <-
#'   computeTransitionProbability(igraph_list, attr_name = "weight",
#'                                attr_rownames = "miriam.kegg.reaction")
computeTransitionProbability <- function(igraph_list, attr_name, attr_rownames,
                                         target_node = NULL, pass_through = FALSE,
                                         mgraph = NULL) {
  if (!length(igraph_list)) {
    return(matrix(numeric(0), nrow = 0, ncol = 0))
  }
  graph <- igraph_list[[1]]
  if (is.null(mgraph)) mgraph <- graph

  W <- vapply(igraph_list, function(g) {
    w <- igraph::edge_attr(g, attr_name)
    if (is.null(w)) rep(NA_real_, igraph::ecount(g)) else as.numeric(w)
  }, numeric(igraph::ecount(graph)))
  if (is.null(dim(W))) W <- matrix(W, nrow = igraph::ecount(graph))
  colnames(W) <- names(igraph_list)

  res <- transitionProbabilityFromWeights(graph, W, attr_rownames,
                                          target_node = target_node,
                                          pass_through = pass_through,
                                          mgraph = mgraph)
  as.matrix(res)
}


#' Compute Reaction Activity Scores for Custom Dataset
#'
#' The `computeReactionActivityScores` function computes reaction activity scores for a custom dataset using the provided metabolic network, training data geometric means, and other parameters. It integrates gene expression data with the metabolic network to derive reaction activity scores, transition probabilities, and adjusted reaction activity matrices.
#'
#' @param counts A data frame or matrix containing raw unnormalized RNA-Seq gene counts. Columns are samples, rows are genes (gene symbols or human Ensembl gene IDs).
#' @param metadata A data frame containing sample metadata (row names = sample names). Required if counts is provided.
#' @param dds A DESeqDataSet or SummarizedExperiment object with raw counts. If provided, counts and metadata are ignored.
#' @param mgraph The graph object representing the metabolic network.
#' @param geom A named numeric vector containing the geometric means of the training dataset.
#' @param rules GPR rule table (see [getReactionRules()]) or `NULL` to sum all genes of a reaction.
#' @param gene_id_type Type of the gene identifiers: `"auto"` (detect), `"symbol"` or `"ensembl"`. Ensembl IDs are mapped to gene symbols, see [harmonizeGeneIds()].
#' @param assay_name Assay of `dds` with the raw counts (default: `"counts"` if present, otherwise the first assay).
#'
#' @return A list containing the Reaction Activity scores computed for the custom dataset:
#' \describe{
#'   \item{custom_dds}{The DESeqDataSet with the estimated size factors.}
#'   \item{ras}{The original Reaction Activity matrix.}
#'   \item{ras_prob}{The Reaction Activity matrix adjusted by transition probabilities.}
#'   \item{ras_prob_path}{The Reaction Activity matrix adjusted by path-based transition probabilities (target node C01290).}
#'   \item{ras_prob_rec}{The Reaction Activity matrix adjusted by recursive transition probabilities.}
#'   \item{gene_report}{Report of the gene identifier harmonization (see [harmonizeGeneIds()]).}
#' }
#'
#' @details Size factors are estimated with the geometric means of the training dataset; the RAS are computed on log10(normalized counts + 1) using the GPR rules of the reactions (AND = minimum, OR = sum). Transition probabilities are computed directly from the edge activity matrix (one pass for all samples).
#'
#' @seealso \code{\link{DESeqDataSetFromMatrix}}, \code{\link{estimateSizeFactorsForMatrix}}, \code{\link{computeReactionActivity}}, \code{\link{computeTransitionProbability}}
#' @importFrom stringr str_detect
#' @importFrom igraph as_data_frame
#' @importFrom igraph all_simple_paths
#' @export
#'
#' @examples
#' \dontrun{
#' # Load necessary data
#' geom <- readRDS("./SVM_GD2_dashboard/data/geom_train_data.Rds")
#' custom_counts <-
#'   read.table("SVM_GD2_dashboard/data/datasets/custom_counts.tsv", sep = "\t", header = TRUE)
#' custom_coldata <-
#'   read.table("SVM_GD2_dashboard/data/datasets/custom_metadata.tsv", sep = "\t", header = TRUE)
#' mgraph <- load_metabolic_network("path/to/metabolic_network.graphml")
#'
#' # Compute Reaction Activity scores for the custom dataset
#' reaction_activity <- computeReactionActivityScores(custom_counts, custom_coldata, mgraph, geom)
#' }
computeReactionActivityScores <- function(counts = NULL, metadata = NULL, dds = NULL,
                                          mgraph, geom, rules = getReactionRules(),
                                          gene_id_type = c("auto", "symbol", "ensembl"),
                                          assay_name = NULL) {
  gene_id_type <- match.arg(gene_id_type)
  mgraph <- igraph::upgrade_graph(mgraph)
  prep <- prepareCountData(counts = counts, metadata = metadata, object = dds,
                           assay_name = assay_name, gene_id_type = gene_id_type,
                           mgraph = mgraph)
  custom_dds <- normalizeTestDataset(dds = prep$dds, geom = geom)

  required <- c("B3GALT4", "ST8SIA1", "ST8SIA5", "B4GALNT1")
  if (!all(required %in% rownames(custom_dds))) {
    stop("Necessary genes not found in the count data: ",
         paste(setdiff(required, rownames(custom_dds)), collapse = ", "),
         ". Please provide gene symbols or human Ensembl gene IDs.")
  }

  # only the genes of the network are needed for the RAS (normalization is
  # element-wise, so the values are identical to normalizing all genes)
  graph_genes <- unique(as.character(unlist(igraph::edge_attr(mgraph, "symbol"))))
  graph_genes <- intersect(rownames(custom_dds), graph_genes)
  norm_counts <- log10(DESeq2::counts(custom_dds[graph_genes, , drop = FALSE], normalized = TRUE) + 1)
  if (is.null(dim(norm_counts))) {
    norm_counts <- as.matrix(norm_counts) # Ensure matrix format for single sample
    colnames(norm_counts) <- colnames(DESeq2::counts(custom_dds))
  }

  message("Computing RAS...")
  W <- computeEdgeActivity(mgraph, norm_counts, rules = rules)
  ras <- W[!duplicated(rownames(W)), , drop = FALSE]

  message("Computing transition probabilities...")
  rn <- "miriam.kegg.reaction"
  transition_probability <- transitionProbabilityFromWeights(mgraph, W, rn)
  transition_probability_paths <- transitionProbabilityFromWeights(
    mgraph, W, rn, target_node = "C01290", tp1 = transition_probability)
  transition_probability_rec <- transitionProbabilityFromWeights(
    mgraph, W, rn, pass_through = TRUE, tp1 = transition_probability)

  r <- intersect(rownames(ras), rownames(transition_probability))

  ras_prob <- ras[r, , drop = FALSE] * transition_probability[r, , drop = FALSE]
  ras_prob_path <- ras[r, , drop = FALSE] * transition_probability_paths[r, , drop = FALSE]
  ras_prob_rec <- ras[r, , drop = FALSE] * transition_probability_rec[r, , drop = FALSE]

  return(list(
    custom_dds = custom_dds,
    ras = as.matrix(ras),
    ras_prob = as.matrix(ras_prob),
    ras_prob_path = as.matrix(ras_prob_path),
    ras_prob_rec = as.matrix(ras_prob_rec),
    gene_report = prep$report
  ))
}


#' Vertex names as character vector (older igraph objects store them as list)
#' @keywords internal
#' @noRd
vertexNames <- function(graph) {
  n <- igraph::vertex_attr(graph, "name")
  if (is.null(n)) return(NULL)
  as.character(unlist(n))
}
