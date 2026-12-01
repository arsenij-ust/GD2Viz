library(igraph)

expr <- matrix(c(5, 20,
                 10, 1,
                 2, 3),
               nrow = 3, byrow = TRUE,
               dimnames = list(c("A", "B", "C"), c("S1", "S2")))

test_that("GPR rules are evaluated as a tree (AND = min, OR = sum)", {
  ev <- function(rule) GD2Viz:::evalGPR(GD2Viz:::parseGPR(rule), expr)
  expect_equal(ev("A"), c(5, 20))
  expect_equal(ev("A or B or C"), c(17, 24))
  expect_equal(ev("A and B and C"), c(2, 1))
  expect_equal(ev("A and (B or C)"), c(5, 4))            # min(A, B + C)
  expect_equal(ev("(A and B) or (A and C)"), c(7, 4))    # min(A,B) + min(A,C)
  expect_equal(ev("A AND (B OR C)"), c(5, 4))            # operators case-insensitive
})

test_that("missing genes are ignored and rules without measured genes give 0", {
  ev <- function(rule) GD2Viz:::evalGPR(GD2Viz:::parseGPR(rule), expr)
  expect_equal(ev("A or X"), c(5, 20))
  expect_equal(ev("A and X"), c(5, 20))
  expect_equal(ev("X or Y"), c(0, 0))
})

test_that("malformed GPR rules raise an error", {
  expect_error(GD2Viz:::parseGPR("A and (B or C"), "closing bracket")
  expect_error(GD2Viz:::parseGPR("A and"), "Malformed")
})

test_that("computeEdgeActivity uses the rule of a reaction and falls back to OR", {
  g <- make_graph(c("u", "v", "v", "w", "w", "z"), directed = TRUE)
  E(g)$miriam.kegg.reaction <- c("R1", "R2", "R3")
  E(g)$symbol <- list(c("A", "B", "C"), c("A", "B"), c("A", "C"))
  rules <- data.frame(reaction = c("R1", "R3"),
                      rule_symbol = c("A and (B or C)", "A and B"))  # R3: genes differ

  W <- computeEdgeActivity(g, expr, rules = rules)
  expect_equal(rownames(W), c("R1", "R2", "R3"))
  expect_equal(unname(W["R1", ]), c(5, 4))     # rule
  expect_equal(unname(W["R2", ]), c(15, 21))   # no rule -> sum
  expect_equal(unname(W["R3", ]), c(7, 23))    # rule genes != edge genes -> sum

  W0 <- computeEdgeActivity(g, expr, rules = NULL)
  expect_equal(unname(W0["R1", ]), c(17, 24))
})

test_that("the shipped rule table covers the substrate graph", {
  rules <- getReactionRules()
  mgraph <- upgrade_graph(readRDS(system.file("extdata", "substrate_graph.Rds", package = "GD2Viz")))
  reactions <- unique(unlist(E(mgraph)$miriam.kegg.reaction))
  expect_setequal(rules$reaction, reactions)
  expect_true(all(rules$rule_class %in% c("single", "OR", "AND", "AND+OR")))
  expect_equal(rules$rule_symbol[rules$reaction == "R01281"], "SPTLC1 and (SPTLC2 or SPTLC3)")

  # all rules parse and use exactly the genes of their edges
  edges <- igraph::as_data_frame(mgraph)
  for (i in seq_len(nrow(edges))) {
    r <- edges$miriam.kegg.reaction[[i]]
    genes <- GD2Viz:::gprGenes(GD2Viz:::parseGPR(rules$rule_symbol[rules$reaction == r]))
    expect_setequal(genes, unique(edges$symbol[[i]]))
  }
})

test_that("R01281 (serine palmitoyltransferase) uses min(SPTLC1, SPTLC2 + SPTLC3)", {
  mgraph <- upgrade_graph(readRDS(system.file("extdata", "substrate_graph.Rds", package = "GD2Viz")))
  genes <- unique(unlist(E(mgraph)$symbol))
  counts <- matrix(1, nrow = length(genes), ncol = 2, dimnames = list(genes, c("S1", "S2")))
  counts["SPTLC1", ] <- c(5, 20)
  counts["SPTLC2", ] <- c(10, 1)
  counts["SPTLC3", ] <- c(2, 3)

  ras <- computeReactionActivity(mgraph, counts)
  expect_equal(unname(ras["R01281", ]), c(5, 4))
  ras_sum <- computeReactionActivity(mgraph, counts, rules = NULL)
  expect_equal(unname(ras_sum["R01281", ]), c(17, 24))
  # all other reactions are OR/single rules, i.e. unchanged
  other <- setdiff(rownames(ras), "R01281")
  expect_equal(ras[other, ], ras_sum[other, ])
})
