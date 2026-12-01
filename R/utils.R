#' Resample Function
#'
#' The `resample` function randomly selects elements from a vector with replacement.
#'
#' @param x A vector from which elements will be sampled.
#' @param ... Additional arguments to be passed to `sample.int`.
#'
#' @return A vector containing a random sample of elements from `x`, with replacement.
#'
#' @details This function is a wrapper around the `sample.int` function in R, providing a more concise way to resample elements from a vector.
#'
#' @seealso \code{\link{sample.int}}
#'
#' @examples
#' # Resample elements from a vector
#' x <- c(1, 2, 3, 4, 5)
#' resample(x, 3)
#'
#' @export
resample <- function(x, ...) x[sample.int(length(x), ...)]


#' Rescale Vector to Range 0-1
#'
#' The `range01` function rescales a vector to the range \[0, 1\].
#'
#' @param x A numeric vector to be rescaled.
#' @param ... Additional arguments to be passed to `min` and `max` functions.
#'
#' @return A numeric vector with values rescaled to the range \[0, 1\].
#'
#' @examples
#' # Rescale a vector to the range [0, 1]
#' x <- c(1, 2, 3, 4, 5)
#' range01(x)
#'
#' @export
range01 <- function(x, ...){
  (x - min(x, ...)) / (max(x, ...) - min(x, ...))
}

#' Estimate Size Factors for New Dataset Based on Training Geometric Means
#'
#' This function estimates size factors for a new dataset based on the geometric means from a training dataset.
#' It can take either a counts table with metadata or a DESeqDataSet object.
#'
#' @param counts A data frame or matrix containing raw unnormalized RNA-Seq gene counts. Columns are samples, rows are genes.
#' @param metadata A data frame containing sample metadata. Required if counts is provided.
#' @param dds A DESeqDataSet object. If provided, counts and metadata are ignored.
#' @param geom A named numeric vector containing the geometric means of the training dataset.
#'
#' @return A DESeqDataSet object with estimated size factors.
#'
#' @importFrom DESeq2 DESeqDataSetFromMatrix estimateSizeFactorsForMatrix sizeFactors counts
#' @export
#'
#' @examples
#' \dontrun{
#' geom <- readRDS("./SVM_GD2_dashboard/data/geom_train_data.Rds")
#'
#' counts <-
#'   read.table("SVM_GD2_dashboard/data/datasets/rus_cell_lines_counts.tsv",
#'              sep = "\t", header = TRUE)
#' metadata <-
#'   read.table("SVM_GD2_dashboard/data/datasets/rus_cell_lines_metadata.tsv",
#'              sep = "\t", header = TRUE)
#'
#' dds <- normalizeTestDataset(counts = counts, metadata = metadata, geom = geom)
#' }
normalizeTestDataset <- function(counts = NULL, metadata = NULL, dds = NULL, geom) {
  if (is.null(dds)) {
    if (is.null(counts) || is.null(metadata)) {
      stop("Either a DESeqDataSet object or both counts and metadata must be provided.")
    }

    if (!all(colnames(counts) %in% rownames(metadata))) {
      stop("Sample names in counts must match row names in metadata.")
    }

    # Align metadata with counts, handling single sample
    if (ncol(counts) == 1) {
      metadata <- metadata[rownames(metadata) == colnames(counts), , drop = FALSE]
    } else {
      metadata <- metadata[colnames(counts),]
    }
    
    dds <- suppressWarnings(DESeqDataSetFromMatrix(countData = as.matrix(counts),
                                  colData = metadata,
                                  design = ~1))
  }

  # Sanity check for DESeqDataSet object
  if (!inherits(dds, "DESeqDataSet")) {
    stop("dds must be a DESeqDataSet object.")
  }

  # Intersect the genes of the count data and geom
  features <- intersect(names(geom), rownames(dds))

  if (length(features) == 0) {
    stop("No common genes between the count data and geometric means. Gene names must be in the Gene Symbol format.")
  }

  # Estimate size factors for the new dataset based on the training dataset
  sizeFactors(dds) <- DESeq2::estimateSizeFactorsForMatrix(DESeq2::counts(dds)[features,,drop=FALSE], geoMeans = geom[features])
  return(dds)
}




#' Plot GD2 Scores with Various Plot Types
#'
#' This function generates a plot for GD2 scores using different plot types (scatter, box, violin).
#' It also allows highlighting specific groups within the plot.
#'
#' @param df A data frame containing the data to be plotted. Must include columns 'Score' and 'Group'.
#' @param plot_type A character string specifying the type of plot to be generated. Can be "scatter", "box", or "violin". Default is "scatter".
#' @param Group.1 A character vector specifying the order of the groups to be displayed on the axis.
#' @param group_title A character string specifying the title for the group axis.
#' @param colors A vector of colors to be used for the groups.
#' @param HighlightGroup A character vector specifying the groups to be highlighted in the plot.
#'
#' @return A plotly object representing the generated plot.
#' @examples
#' plot_df <- data.frame(
#'   Score = c(1.5, 2.3, 3.6, 4.8),
#'   Group = c("A", "B", "A", "C")
#' )
#' Group.1 <- c("A", "B", "C")
#' group_title <- "Groups"
#' colors <- c("blue", "green", "orange")
#' HighlightGroup <- c("B", "C")
#'
#' fig <- plotGD2Score(plot_df, "scatter", Group.1, group_title, colors, HighlightGroup)
#' fig
#' @export
plotGD2Score <- function(df, plot_type = "scatter", Group.1 = NULL, group_title = "", colors = NULL, HighlightGroup = "") {
  common_trace <- function(fig, df, HighlightGroup, plot_type, highlight_color = "red") {
    if (length(HighlightGroup) != 0 && any(HighlightGroup != "")) {
      trace_data <- df[df$Group %in% HighlightGroup, ]
      if (plot_type == "scatter") {
        fig <- fig %>% add_trace(
          x = trace_data$Score,
          y = trace_data$Group,
          type = "scatter",
          mode = "markers",
          color = I(highlight_color),
          inherit = FALSE,
          name = "Highlighted"
        )
      } else if (plot_type == "box") {
        fig <- fig %>% add_trace(
          y = trace_data$Score,
          x = trace_data$Group,
          type = "box",
          color = I(highlight_color),
          inherit = FALSE,
          name = "Highlighted"
        )
      } else if (plot_type == "violin") {
        fig <- fig %>% add_trace(
          y = trace_data$Score,
          x = trace_data$Group,
          type = "violin",
          color = I(highlight_color),
          inherit = FALSE,
          box = list(visible = TRUE),
          meanline = list(visible = TRUE),
          name = "Highlighted"
        )
      }
    }
    return(fig)
  }

  yaxisls <- NULL
  xaxisls <- NULL

  if (plot_type == "scatter") {
    fig <- plot_ly(
      data = df,
      x = ~Score,
      # y = ~as.character(Group),
      y = ~replace(as.character(Group), is.na(Group), "NA"),
      type = "scatter",
      mode = "markers",
      text = rownames(df),
      # color = ~as.character(Group),
      color = ~replace(as.character(Group), is.na(Group), "NA"),
      colors = colors
    ) %>% toWebGL()
    yaxisls <- list(
      categoryorder = "array",
      categoryarray = Group.1,
      title = group_title,
      showticklabels = TRUE
    )
    xaxisls <- list(
      title = 'GD2 Score'
    )
  } else if (plot_type == "box") {
    fig <- plot_ly(
      data = df,
      x = ~as.character(Group),
      y = ~Score,
      type = "box",
      text = rownames(df),
      color = ~as.character(Group),
      colors = colors,
      boxpoints = "all",
      jitter = 0.2
    )
    xaxisls <- list(
      categoryorder = "array",
      categoryarray = Group.1,
      title = group_title,
      showticklabels = TRUE
    )
    yaxisls <- list(
      title = 'GD2 Score'
    )
  } else if (plot_type == "violin") {
    fig <- plot_ly(
      data = df,
      x = ~as.character(Group),
      y = ~Score,
      type = "violin",
      text = rownames(df),
      color = ~as.character(Group),
      colors = colors,
      box = list(visible = TRUE),
      meanline = list(visible = TRUE)
    )
    xaxisls <- list(
      categoryorder = "array",
      categoryarray = Group.1,
      title = group_title,
      showticklabels = TRUE
    )
    yaxisls <- list(
      title = 'GD2 Score'
    )
  }

  fig <- common_trace(fig, df, HighlightGroup, plot_type)

  fig <- fig %>%
    layout(
      showlegend = FALSE,
      yaxis = yaxisls,
      xaxis = xaxisls
    )

  return(fig)
}

# helper function from R ideal package:
# https://github.com/federicomarini/ideal/blob/devel/R/table-enhancers.R
createLinkGeneSymbol <- function(val) {
  # possibilities:
  # ncbi
  # genecards
  paste0('<a href="http://www.ncbi.nlm.nih.gov/gene/?term=', val, '[sym]" target="_blank" class="btn btn-primary">', val, "</a>")
}

# helper function from R ideal package:
# https://github.com/federicomarini/ideal/blob/devel/R/table-enhancers.R
geneinfo <- function(gene_id) {
  entrezinfo <- rentrez::entrez_summary("gene", gene_id)

  return(entrezinfo)
}

# Shiny resource paths ----------------------------------------------------
.onLoad <- function(libname, pkgname) {
  # Create link to logo
  shiny::addResourcePath("GD2Viz", system.file("www", package = "GD2Viz"))
}

# Dashboard design -------------------
# theme <- create_theme(
#   bs4dash_vars(
#     navbar_light_color = "#7AB2B2",
#     navbar_light_active_color = "#4D869C",
#     navbar_light_hover_color = "#4D869C"
#   ),
#   bs4dash_yiq(
#     contrasted_threshold = 10,
#     text_dark = "#FFF",
#     text_light = "#272c30"
#   ),
#   bs4dash_layout(
#     main_bg = "#EEF7FF"
#   ),
#   bs4dash_sidebar_light(
#     bg = "#7AB2B2",
#     color = "#272c30",
#     hover_color = "#FFF",
#     submenu_bg = "#4D869C",
#     submenu_color = "#4D869C",
#     submenu_hover_color = "#FFF"
#   ),
#   bs4dash_status(
#     primary = "#4D869C", danger = "#BF616A", light = "#272c30"
#   )
#   # bs4dash_color(
#   #   gray_900 = "#4D869C"
#   # )
# )

# theme <- create_theme(
#   bs4dash_status(
#     primary = "#164863", danger = "#ff851b", light = "#272c30", warning = "#ff851b"
#   ),
#   bs4dash_vars(
#     navbar_light_color = "#164863",
#     navbar_light_active_color = "#ff851b",
#     navbar_light_hover_color = "#ff851b"
#   ),
#   bs4dash_yiq(
#     contrasted_threshold = 10,
#     text_dark = "#FFF",
#     text_light = "#272c30"
#   ),
#   # bs4dash_layout(
#   #   main_bg = "#9BBEC8"
#   # ),
#   # bs4dash_sidebar_light(
#   #   bg = "#164863",
#   #   color = "#DDF2FD",
#   #   hover_color = "#FFF",
#   #   submenu_bg = "#427D9D",
#   #   submenu_color = "#427D9D",
#   #   submenu_hover_color = "#FFF"
#   # ),
#   bs4dash_color(
#     blue = "#427D9D",
#     lightblue = NULL,
#     navy = "#164863",
#     cyan = NULL,
#     teal = NULL,
#     olive = NULL,
#     green = NULL,
#     lime = NULL,
#     orange = NULL,
#     yellow = NULL,
#     fuchsia = NULL,
#     purple = NULL,
#     maroon = NULL,
#     red = NULL,
#     black = NULL,
#     gray_x_light = NULL,
#     gray_600 = NULL,
#     gray_800 = NULL,
#     gray_900 = NULL,
#     white = NULL
#   )
# )

add_plot_maximize_observer <- function(input,
                                       box_id,
                                       plot_name,
                                       non_max_height = "400px") {
  observeEvent(input[[box_id]]$maximized, {
    # print(input[[box_id]]$maximized)
    # plot_height <- if (input[[box_id]]$maximized) {
    #   "100%"
    # } else {
    #   non_max_height
    # }

    js_call <- sprintf(
      "
      $('#%s').trigger('resize');
      ",
      plot_name
    )
    # js_call <- sprintf(
    #   "document.getElementById('%s').style.setProperty('height', '%s', 'important');
    #    document.getElementById('%s').style.setProperty('height', '%s', 'important');",
    #   box_id, plot_height, plot_name, plot_height
    # )

    # js_call <- sprintf(
    #   "document.getElementById('%s').style.height = '%s';
    #    document.getElementById('%s').style.height = '%s';",
    #   box_id, plot_height, plot_name, plot_height
    # )
    # js_call <- sprintf(
    #   "
    #   setTimeout(() => {
    #     $('#%s').css('height', '%s');
    #   }, 300)
    #   $('#%s').trigger('resize');
    #   ",
    #   plot_name,
    #   plot_height,
    #   plot_name
    # )
    shinyjs::runjs(js_call)
  }, ignoreInit = TRUE)
}



# Compounds of the KEGG ganglio series map (hsa00604; glycan IDs without the
# "G" prefix as used in the substrate graph, G00092 replaced by
# lactosylceramide C01290) plus glucosylceramide (C01190). Retrieved once with
# KEGGREST::keggGet("hsa00604")[[1]]$COMPOUND to avoid a KEGG API call each
# time the group comparison plot is drawn.
ganglio_series_compounds <- c(
  "C01290", "00108", "00109", "00110", "00111", "00112", "00113", "00114",
  "00115", "00116", "00117", "00118", "00119", "00120", "00121", "00122",
  "00123", "00124", "00125", "00126", "00127", "00128", "00129", "00130",
  "00131", "00132", "00166", "00167", "00168", "00169", "00170", "C01190"
)
