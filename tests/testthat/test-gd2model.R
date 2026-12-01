test_that("the SVM reaction configuration defines the former default reactions", {
  def <- getDefaultSVMReactions()
  expect_equal(def$promoting, c("R05946", "R05940"))
  expect_equal(def$diminishing, c("R05939", "R05948", "R05947", "R05941"))
})

test_that("locked reactions (R01281) are not selectable", {
  expect_false("R01281" %in% getSelectableSVMReactions(c("R01281", "R05946")))
  expect_true("R05946" %in% getSelectableSVMReactions(c("R01281", "R05946")))

  # unlocking only requires changing the configuration
  cfg <- getSVMReactionConfig()
  cfg$selectable[cfg$reaction == "R01281"] <- TRUE
  expect_true("R01281" %in% getSelectableSVMReactions(c("R01281", "R05946"), cfg))
})

test_that("invalid feature definitions are rejected", {
  expect_error(GD2Viz:::checkSVMReactions(character(0), "R1"), "At least one")
  expect_error(GD2Viz:::checkSVMReactions("R1", "R1"), "same time")
  expect_error(GD2Viz:::checkSVMReactions("R1", "R2", available = "R1"), "not found")
})

test_that("GD2 model and score use the selected reactions", {
  set.seed(1)
  reactions <- c("R05946", "R05940", "R05939", "R05948", "R05947", "R05941", "R0X")
  n <- 60
  RAS <- matrix(runif(length(reactions) * n), nrow = length(reactions),
                dimnames = list(reactions, paste0("S", seq_len(n))))
  RAS["R05946", 1:30] <- RAS["R05946", 1:30] + 2
  train <- SummarizedExperiment::SummarizedExperiment(
    assays = list(ras = RAS),
    colData = data.frame(X_study = rep(c("A", "B"), each = 30), row.names = colnames(RAS))
  )

  m_def <- trainGD2model(train, adjust_ras = "ras", adjust_input = "raw")
  s_def <- computeGD2Score(RAS, m_def, adjust_input = "raw")
  expect_equal(s_def$input_df$x, unname(colSums(RAS[c("R05946", "R05940"), ])))
  expect_equal(s_def$input_df$y,
               unname(colSums(RAS[c("R05939", "R05948", "R05947", "R05941"), ])))

  m_cus <- trainGD2model(train, adjust_ras = "ras", adjust_input = "ranged",
                         promoting = c("R05946", "R0X"), diminishing = "R05941")
  s_cus <- computeGD2Score(RAS, m_cus, adjust_input = "ranged",
                           promoting = c("R05946", "R0X"), diminishing = "R05941")
  expect_equal(s_cus$input_df$x, unname(range01(RAS["R05946", ]) + range01(RAS["R0X", ])))
  expect_equal(s_cus$input_df$y, unname(range01(RAS["R05941", ])))
  expect_length(s_cus$preds, n)
  expect_named(s_cus$preds, colnames(RAS))

  expect_error(computeGD2Score(RAS, m_cus, promoting = "R_missing", diminishing = "R05941"),
               "not found")
})

test_that("reaction and reverse reaction are separate arrows in the selection graph", {
  mgraph <- igraph::upgrade_graph(readRDS(system.file("extdata", "substrate_graph.Rds", package = "GD2Viz")))
  w <- GD2Viz:::svmFeatureNetwork(mgraph, "R01497", "R01498",
                                  selectable = c("R01497", "R01498"))
  e <- w$x$edges
  ugcg <- e[e$reaction == "R01497", ]
  gba  <- e[e$reaction == "R01498", ]
  expect_equal(nrow(ugcg), 1)
  expect_equal(nrow(gba), 1)
  expect_false(identical(ugcg$id, gba$id))
  expect_equal(c(ugcg$smooth.type, gba$smooth.type), c("curvedCW", "curvedCW"))
  expect_match(ugcg$label, "UGCG")
  expect_match(gba$label, "GBA")
  expect_equal(GD2Viz:::shortGeneList("A, B, C, D, E"), "A, B, C +2")
})
