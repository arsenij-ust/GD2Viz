# GD2 score model: SVM features, training, prediction --------------------------


#' SVM Reaction Configuration
#'
#' Reads the configuration of the reactions that can be used as features of the
#' GD2 score model (`inst/extdata/svm_reaction_config.tsv`). The file defines
#' the default GD2-promoting and GD2-diminishing reactions (`default_role`) and
#' reactions that must not be selected (`selectable = FALSE`).
#'
#' Reactions that are not listed in the file are selectable and have no default
#' role. To unlock a reaction (e.g. R01281 after the precomputed RAS datasets
#' have been recomputed with the current GPR rules), set its `selectable` value
#' to `TRUE` or remove its row.
#'
#' @param file Path to the tab-separated configuration file with the columns
#'   `reaction`, `default_role` ("promoting", "diminishing" or "none") and
#'   `selectable` (TRUE/FALSE).
#'
#' @return A data frame with the columns `reaction`, `default_role`,
#'   `selectable` (logical) and `note`.
#'
#' @examples
#' getSVMReactionConfig()
#'
#' @export
getSVMReactionConfig <- function(file = system.file("extdata", "svm_reaction_config.tsv",
                                                    package = "GD2Viz")) {
  if (!nzchar(file) || !file.exists(file)) {
    stop("SVM reaction configuration not found: ", file)
  }
  cfg <- utils::read.delim(file, colClasses = "character", na.strings = "")
  cfg$selectable <- toupper(trimws(cfg$selectable)) %in% c("TRUE", "T", "1", "YES")
  if (!"note" %in% colnames(cfg)) cfg$note <- NA_character_
  cfg
}


#' Default GD2 Model Reactions
#'
#' Returns the default GD2-promoting and GD2-diminishing reactions used as
#' features of the GD2 score model (as defined in
#' `inst/extdata/svm_reaction_config.tsv`).
#'
#' @param config Configuration data frame (see [getSVMReactionConfig()]).
#'
#' @return A list with the character vectors `promoting` and `diminishing`.
#'
#' @examples
#' getDefaultSVMReactions()
#'
#' @export
getDefaultSVMReactions <- function(config = getSVMReactionConfig()) {
  list(
    promoting = config$reaction[config$default_role %in% "promoting"],
    diminishing = config$reaction[config$default_role %in% "diminishing"]
  )
}


#' Reactions Selectable as GD2 Model Features
#'
#' @param available Reaction IDs available in the data (e.g. the row names of
#'   the training RAS matrix).
#' @param config Configuration data frame (see [getSVMReactionConfig()]).
#'
#' @return The reaction IDs of `available` that are not locked in `config`.
#'
#' @examples
#' getSelectableSVMReactions(c("R05946", "R05940", "R01281"))
#'
#' @export
getSelectableSVMReactions <- function(available, config = getSVMReactionConfig()) {
  locked <- config$reaction[!config$selectable]
  setdiff(available, locked)
}


#' Validate a GD2 model feature definition
#' @keywords internal
#' @noRd
checkSVMReactions <- function(promoting, diminishing, available = NULL) {
  promoting <- unique(as.character(promoting))
  diminishing <- unique(as.character(diminishing))
  if (!length(promoting) || !length(diminishing)) {
    stop("At least one GD2-promoting and one GD2-diminishing reaction are required.")
  }
  both <- intersect(promoting, diminishing)
  if (length(both)) {
    stop("Reactions cannot be GD2-promoting and GD2-diminishing at the same time: ",
         paste(both, collapse = ", "))
  }
  if (!is.null(available)) {
    missing <- setdiff(c(promoting, diminishing), available)
    if (length(missing)) {
      stop("Necessary reaction IDs not found in the RAS data: ", paste(missing, collapse = ", "))
    }
  }
  list(promoting = promoting, diminishing = diminishing)
}


#' Sum the (adjusted) RAS of a set of reactions per sample
#' @keywords internal
#' @noRd
sumReactionGroup <- function(RAS, reactions, adjust_input, center = TRUE) {
  m <- t(RAS[reactions, , drop = FALSE])  # samples x reactions
  if (adjust_input == "ranged") {
    m[] <- apply(m, 2, range01)
  } else if (adjust_input == "scaled") {
    m <- scale(x = m, center = center)
  }
  rowSums(m)
}


#' Compute GD2 Score
#'
#' The `computeGD2Score` function calculates a GD2 score using a given reaction activity score (RAS) matrix and an SVM model.
#' The RAS of the GD2-promoting and GD2-diminishing reactions are summed per sample (after optional adjustment) and used as the two features of the model.
#'
#' @param RAS A matrix of reaction activity scores with reaction IDs as row names and samples as columns.
#' @param svm_model An SVM model used for predicting the GD2 score.
#' @param adjust_input A character string indicating how to adjust the input data.
#' Options are "raw" (no adjustment), "ranged" (rescale to \[0, 1\]), and "scaled" (standardize with mean 0 and standard deviation 1). Default is "raw".
#' @param range_output A logical value indicating whether to rescale the output data. Default is FALSE.
#' @param center A logical value indicating whether to center the data when scaling. Default is TRUE.
#' @param promoting Reaction IDs of the GD2-promoting reactions (x feature). Must be the same as used for training the model.
#' @param diminishing Reaction IDs of the GD2-diminishing reactions (y feature). Must be the same as used for training the model.
#'
#' @return A list with the GD2 scores (`preds`, named numeric vector) and the model input (`input_df`, data frame with the columns `x` = sum of promoting and `y` = sum of diminishing reactions).
#'
#' @examples
#' # Example RAS matrix with necessary reaction IDs
#' RAS <- matrix(runif(6 * 10), nrow = 6,
#'   dimnames = list(c("R05946", "R05940", "R05939", "R05948", "R05947", "R05941")))
#'
#' # Example SVM model
#' svm_model <- e1071::svm(x = data.frame(x = rnorm(10), y = rnorm(10)),
#'   y = rnorm(10),
#'   type = "eps-regression")
#'
#' # Compute GD2 scores with raw input
#' scores <- computeGD2Score(RAS, svm_model, adjust_input = "raw")
#'
#' @export
computeGD2Score <- function(RAS, svm_model, adjust_input = c("raw", "ranged", "scaled"),
                            range_output = FALSE, center = TRUE,
                            promoting = getDefaultSVMReactions()$promoting,
                            diminishing = getDefaultSVMReactions()$diminishing) {
  adjust_input <- match.arg(adjust_input)
  RAS <- as.matrix(RAS)
  feats <- checkSVMReactions(promoting, diminishing, available = rownames(RAS))

  promotingSum <- sumReactionGroup(RAS, feats$promoting, adjust_input, center)
  diminishingSum <- sumReactionGroup(RAS, feats$diminishing, adjust_input, center)

  df_custom <- data.frame(x = promotingSum, y = diminishingSum)
  preds_custom <- predict(svm_model, df_custom[, c("x", "y")], type = "decision")

  if (range_output) {
    preds_custom <- range01(preds_custom)
  }

  preds_custom <- as.numeric(preds_custom)

  names(preds_custom) <- colnames(RAS)
  return(list(preds = preds_custom, input_df = df_custom))
}


#' Train GD2 Model
#'
#' The `trainGD2model` function trains a GD2 model using a specified reaction activity score (RAS) matrix from training data
#' stored as a SummarizedExperiment object. The features of the linear SVM are the sums of the RAS of the GD2-promoting (x) and GD2-diminishing (y) reactions.
#'
#' @param train_data A SummarizedExperiment object containing training data. It should include:
#'   \itemize{
#'     \item assays: "ras", "ras_prob", "ras_prob_path", "ras_prob_rec".
#'     \item colData: Column data information.
#'     \item metadata(train_data)$geom: A numeric vector of geometric mean data for genes.
#'   }
#' @param adjust_ras Which assay to use. One of "ras", "ras_prob", or "ras_prob_rec".
#' @param adjust_input How to adjust the input matrix: "raw", "ranged", or "scaled".
#' @param center Logical; whether to mean-center data if using "scaled" adjustment.
#' @param type_column Column name in colData indicating the sample type.
#' @param promoting Reaction IDs of the GD2-promoting reactions. Defaults to the reactions of [getDefaultSVMReactions()].
#' @param diminishing Reaction IDs of the GD2-diminishing reactions. Defaults to the reactions of [getDefaultSVMReactions()].
#' @export
#' @return An SVM model trained using kernlab::ksvm.
#'
#' @examples
#' \dontrun{
#' # Train GD2 model with raw input
#' model <- trainGD2model(train_data, adjust_ras = "ras", adjust_input = "raw")
#'
#' # Train GD2 model with user-defined reactions
#' model <- trainGD2model(train_data, adjust_ras = "ras_prob",
#'                        promoting = c("R05946", "R05940"),
#'                        diminishing = c("R05939", "R05941"))
#' }
trainGD2model <- function(train_data,
                          adjust_ras = c("ras", "ras_prob", "ras_prob_rec"),
                          adjust_input = c("raw", "ranged", "scaled"),
                          center = TRUE,
                          type_column = "X_study",
                          promoting = getDefaultSVMReactions()$promoting,
                          diminishing = getDefaultSVMReactions()$diminishing) {

  if (!is(train_data, "SummarizedExperiment")) {
    stop("train_data must be a SummarizedExperiment object.")
  }

  adjust_ras <- match.arg(adjust_ras)
  adjust_input <- match.arg(adjust_input)

  # Check for assay
  if (!adjust_ras %in% SummarizedExperiment::assayNames(train_data)) {
    stop("Selected RAS type not found in assays of train_data.")
  }

  RAS <- SummarizedExperiment::assay(train_data, adjust_ras)
  feats <- checkSVMReactions(promoting, diminishing, available = rownames(RAS))

  promotingSum <- sumReactionGroup(RAS, feats$promoting, adjust_input, center)
  diminishingSum <- sumReactionGroup(RAS, feats$diminishing, adjust_input, center)

  coldata <- as.data.frame(SummarizedExperiment::colData(train_data))

  if (!type_column %in% colnames(coldata)) {
    stop("type_column not found in colData of train_data.")
  }

  df.train <- data.frame(
    x = promotingSum,
    y = diminishingSum,
    type = factor(coldata[[type_column]])
  )

  kernfit <- kernlab::ksvm(data = df.train, x = type ~ ., type = "C-svc", kernel = "vanilladot")
  return(kernfit)
}
