## -----------------------------------------------------------------------------
## Builds inst/extdata/reaction_gpr_rules.tsv
##
## Gene-protein-reaction (GPR) rules for every KEGG reaction of the substrate
## graph (inst/extdata/substrate_graph.Rds; KEGG pathways hsa00600, hsa00601,
## hsa00603, hsa00604).
##
## * KEGG is the primary source: the gene set of a reaction is the set of KEGG
##   genes annotated to the reaction's edge(s) in the substrate graph.
## * Human-GEM / Human1 (Robinson et al. 2020) only contributes the AND/OR logic:
##   Human1 reactions are matched via `rxnKEGGID` (reactions.tsv), their GPRs
##   (Human-GEM.txt) are converted to disjunctive normal form, restricted to the
##   KEGG genes, and KEGG genes missing in Human1 are added as OR alternatives.
##   Reactions without a Human1 match get an OR rule over all KEGG genes.
## * Manual overrides (see `overrides`) replace the derived rule and keep their
##   nested (parenthesised) form, which matters for the RAS:
##   "A and (B or C)" -> min(A, B + C).
##
## Usage: set `human_gem_dir` and run from the package root:
##   Rscript data-raw/reaction_gpr_rules.R
## -----------------------------------------------------------------------------

human_gem_dir <- Sys.getenv(
  "HUMAN_GEM_MODEL_DIR",
  "../Human-GEM-KEGG/Human-GEM/model"
)
out_file <- "inst/extdata/reaction_gpr_rules.tsv"

suppressPackageStartupMessages(library(igraph))

## Manual overrides: nested rules written with the gene symbols of the graph.
overrides <- c(
  # Serine palmitoyltransferase: SPTLC1 is obligatory, SPTLC2 and SPTLC3 are
  # alternative catalytic subunits (Human1 MAR00738: SPTLC1 and SPTLC2 and SPTLC3)
  R01281 = "SPTLC1 and (SPTLC2 or SPTLC3)"
)

## --- KEGG: reactions and genes from the substrate graph ----------------------
g <- upgrade_graph(readRDS("inst/extdata/substrate_graph.Rds"))
edges <- igraph::as_data_frame(g, what = "edges")
edges$rxn <- vapply(edges$miriam.kegg.reaction, paste, "", collapse = ";")
stopifnot(!any(grepl(";", edges$rxn)))  # one reaction per edge

ez2sym <- unlist(Map(function(e, s) setNames(s, e), edges$miriam.ncbigene, edges$symbol))
ez2sym <- ez2sym[!duplicated(names(ez2sym))]
sym2ez <- setNames(names(ez2sym), ez2sym)

kegg_genes <- tapply(seq_len(nrow(edges)), edges$rxn, function(i)
  sort(unique(unlist(edges$miriam.ncbigene[i]))), simplify = FALSE)

## --- Human1 -------------------------------------------------------------------
rx  <- read.delim(file.path(human_gem_dir, "reactions.tsv"), stringsAsFactors = FALSE)
txt <- read.delim(file.path(human_gem_dir, "Human-GEM.txt"), stringsAsFactors = FALSE,
                  check.names = FALSE)
gpr <- setNames(txt[["Gene-reaction association"]], txt[["Rxn name"]])
gn  <- read.delim(file.path(human_gem_dir, "genes.tsv"), stringsAsFactors = FALSE)
ens2ez <- setNames(as.character(gn$geneEntrezID), gn$genes)

k2h <- do.call(rbind, lapply(seq_len(nrow(rx)), function(i) {
  k <- trimws(strsplit(rx$rxnKEGGID[i], ";")[[1]])
  k <- k[k != ""]
  if (length(k)) data.frame(kegg = k, mar = rx$rxns[i])
}))

## --- helpers ------------------------------------------------------------------
tokenize <- function(s) regmatches(s, gregexpr("[()]|[^[:space:]()]+", s, perl = TRUE))[[1]]

# GPR string -> DNF (list of AND clauses); tokens mapped with `map`
to_dnf <- function(s, map = ens2ez) {
  if (is.na(s) || trimws(s) == "") return(list())
  tok <- tokenize(s)
  pos <- 1
  peek <- function() if (pos <= length(tok)) tolower(tok[pos]) else ""
  parse_or <- function() {
    r <- parse_and()
    while (peek() == "or") { pos <<- pos + 1; r <- c(r, parse_and()) }
    r
  }
  parse_and <- function() {
    r <- parse_atom()
    while (peek() == "and") {
      pos <<- pos + 1
      b <- parse_atom()
      r <- unlist(lapply(r, function(x) lapply(b, function(y) union(x, y))), recursive = FALSE)
    }
    r
  }
  parse_atom <- function() {
    if (peek() == "(") { pos <<- pos + 1; r <- parse_or(); pos <<- pos + 1; return(r) }
    t <- tok[pos]; pos <<- pos + 1
    list(unname(ifelse(is.na(map[t]), t, map[t])))
  }
  parse_or()
}

simplify_dnf <- function(d) {  # drop duplicates and absorbed clauses
  d <- unique(lapply(d, sort))
  d <- d[lengths(d) > 0]
  keep <- !vapply(seq_along(d), function(i) any(vapply(seq_along(d), function(j)
    j != i && length(d[[j]]) < length(d[[i]]) && all(d[[j]] %in% d[[i]]), TRUE)), TRUE)
  d[keep]
}

classify <- function(d) {
  if (!length(d)) return(NA_character_)
  if (all(lengths(d) == 1)) return(if (length(d) == 1) "single" else "OR")
  if (length(d) == 1) return("AND")
  "AND+OR"
}

dnf2str <- function(d, map = NULL) paste(vapply(d, function(cl) {
  if (!is.null(map)) cl <- unname(map[cl])
  if (length(cl) > 1) paste0("(", paste(cl, collapse = " and "), ")") else cl
}, ""), collapse = " or ")

map_rule <- function(rule, map) {  # replace gene tokens, keep operators/brackets
  tok <- tokenize(rule)
  is_gene <- !tolower(tok) %in% c("and", "or", "(", ")")
  stopifnot(all(tok[is_gene] %in% names(map)))
  tok[is_gene] <- map[tok[is_gene]]
  gsub("\\( ", "(", gsub(" \\)", ")", paste(tok, collapse = " ")))
}

## --- build the rules ------------------------------------------------------------
res <- do.call(rbind, lapply(names(kegg_genes), function(r) {
  kg   <- kegg_genes[[r]]
  mar  <- unique(k2h$mar[k2h$kegg == r])
  full <- simplify_dnf(unlist(lapply(gpr[mar], to_dnf), recursive = FALSE))
  restricted <- simplify_dnf(lapply(full, intersect, kg))
  missing    <- setdiff(kg, unique(unlist(restricted)))
  dnf <- simplify_dnf(c(restricted, as.list(missing)))

  source <- if (!length(full)) "KEGG (no Human1 match, OR)" else
    if (length(missing)) "Human1 + KEGG genes" else "Human1"
  rule_ez <- dnf2str(dnf)

  if (r %in% names(overrides)) {
    rule_ez <- map_rule(overrides[[r]], sym2ez)
    dnf     <- simplify_dnf(to_dnf(rule_ez, map = character()))
    source  <- "manual"
    stopifnot(setequal(unique(unlist(dnf)), kg))
  }

  data.frame(
    reaction         = r,
    rule_symbol      = map_rule(rule_ez, ez2sym),
    rule_entrez      = rule_ez,
    rule_class       = classify(dnf),
    rule_source      = source,
    n_genes          = length(kg),
    human1_reactions = paste(mar, collapse = ";"),
    stringsAsFactors = FALSE
  )
}))

write.table(res, out_file, sep = "\t", quote = FALSE, row.names = FALSE)
message("Wrote ", nrow(res), " rules to ", out_file)
print(table(res$rule_class))
