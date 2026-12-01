# Interactive definition of the GD2 model reactions (SVM features) --------------
#
# The user assigns reactions to the GD2-promoting and GD2-diminishing group in
# a modal dialog, either by clicking on the arrows (reactions) of the network or
# with two multi-select inputs. The definition is global: it is used for all
# GD2 models of the app (public datasets, TCGA and the uploaded dataset).

svm_feature_colors <- c(
  promoting   = "#ff851b",
  diminishing = "#2c7fb8",
  none        = "#9e9e9e",
  locked      = "#d9d9d9"
)

svm_pathway_colors <- c(
  hsa00600 = "#e5e5e5",
  hsa00601 = "#f6e3c6",
  hsa00603 = "#d9ead3",
  hsa00604 = "#d4e3f3"
)


#' Load the node layout of the substrate graph
#' @keywords internal
#' @noRd
getSubstrateGraphLayout <- function(file = system.file("extdata", "substrate_graph_layout.tsv",
                                                       package = "GD2Viz")) {
  utils::read.delim(file, colClasses = c(id = "character", label = "character",
                                         x = "numeric", y = "numeric",
                                         pathway_id = "character", pathway = "character"))
}


#' Reaction table of the substrate graph (one row per reaction)
#'
#' @param mgraph Substrate graph (igraph).
#' @param rules GPR rule table (see [getReactionRules()]).
#' @return Data frame with reaction, from/to labels, genes, rule and a label
#'   for select inputs.
#' @keywords internal
#' @noRd
getReactionTable <- function(mgraph, rules = getReactionRules()) {
  e <- igraph::as_data_frame(mgraph, what = "edges")
  v <- igraph::as_data_frame(mgraph, what = "vertices")
  lab <- stats::setNames(as.character(v$label), as.character(v$name))
  e$reaction <- vapply(e$miriam.kegg.reaction, function(x) paste(unlist(x), collapse = ";"), "", USE.NAMES = FALSE)
  e$genes <- vapply(e$symbol, function(x) paste(unique(unlist(x)), collapse = ", "), "")
  e$step <- paste0(lab[as.character(e$from)], " → ", lab[as.character(e$to)])

  tab <- do.call(rbind, lapply(split(e, e$reaction), function(d) data.frame(
    reaction = d$reaction[1],
    step = paste(unique(d$step), collapse = " | "),
    genes = d$genes[1],
    stringsAsFactors = FALSE
  )))
  tab$rule <- rules$rule_symbol[match(tab$reaction, rules$reaction)]
  tab$choice_label <- paste0(tab$reaction, ": ", tab$step, " (", tab$genes, ")")
  rownames(tab) <- NULL
  tab
}


#' Edge attributes (colour, width, label, ...) for the current selection
#' @keywords internal
#' @noRd
svmFeatureEdgeStyle <- function(edge_reactions, promoting, diminishing, selectable,
                                edge_genes = NULL) {
  role <- ifelse(edge_reactions %in% promoting, "promoting",
                 ifelse(edge_reactions %in% diminishing, "diminishing",
                        ifelse(edge_reactions %in% selectable, "none", "locked")))
  selected <- role %in% c("promoting", "diminishing")
  # label of selected arrows: reaction ID and the catalysing genes
  label <- edge_reactions
  if (!is.null(edge_genes)) {
    label <- ifelse(is.na(edge_genes) | !nzchar(edge_genes), edge_reactions,
                    paste0(edge_reactions, "\n", shortGeneList(edge_genes)))
  }
  data.frame(
    color = unname(svm_feature_colors[role]),
    width = ifelse(selected, 5, 1.5),
    dashes = role == "locked",
    label = ifelse(selected, label, " "),
    role = role,
    stringsAsFactors = FALSE
  )
}

#' Shorten comma-separated gene lists for edge labels ("A, B, C +2")
#' @keywords internal
#' @noRd
shortGeneList <- function(genes, max_genes = 3) {
  vapply(strsplit(genes, ",[[:space:]]*"), function(g) {
    if (length(g) <= max_genes) paste(g, collapse = ", ")
    else paste0(paste(g[seq_len(max_genes)], collapse = ", "), " +", length(g) - max_genes)
  }, "", USE.NAMES = FALSE)
}

#' Edges with a reverse edge (u -> v and v -> u), e.g. synthesis and
#' degradation (ceramide -> UGCG -> glucosylceramide, glucosylceramide ->
#' GBA/GBA2 -> ceramide). They are drawn as two separate curves.
#' @keywords internal
#' @noRd
reciprocalEdges <- function(from, to) {
  paste(from, to, sep = "\r") %in% paste(to, from, sep = "\r")
}


#' visNetwork widget for the selection of the GD2 model reactions
#'
#' @param mgraph Substrate graph (igraph).
#' @param promoting,diminishing Currently selected reactions.
#' @param selectable Reactions that can be selected.
#' @param layout Node layout (see `getSubstrateGraphLayout()`).
#' @param reaction_table Reaction table (see `getReactionTable()`).
#' @param click_input Shiny input id that receives the clicked reaction.
#' @keywords internal
#' @noRd
svmFeatureNetwork <- function(mgraph, promoting, diminishing, selectable,
                              layout = getSubstrateGraphLayout(),
                              reaction_table = getReactionTable(mgraph),
                              click_input = "svmFeatEdgeClick") {
  e <- igraph::as_data_frame(mgraph, what = "edges")
  edge_reactions <- vapply(e$miriam.kegg.reaction, function(x) paste(unlist(x), collapse = ";"), "", USE.NAMES = FALSE)
  info <- reaction_table[match(edge_reactions, reaction_table$reaction), ]

  edges <- data.frame(
    id = paste0("e", seq_len(nrow(e))),
    from = as.character(e$from),
    to = as.character(e$to),
    reaction = edge_reactions,
    stringsAsFactors = FALSE
  )
  edges <- cbind(edges, svmFeatureEdgeStyle(edge_reactions, promoting, diminishing, selectable,
                                            edge_genes = info$genes))
  # reaction and reverse reaction: two arcs bending to opposite sides
  # (curvedCW is relative to the edge direction) instead of overlapping
  recip <- reciprocalEdges(edges$from, edges$to)
  edges$smooth.enabled <- TRUE
  edges$smooth.type <- ifelse(recip, "curvedCW", "cubicBezier")
  edges$smooth.roundness <- ifelse(recip, 0.3, 0.4)
  edges$smooth.forceDirection <- ifelse(recip, "none", "horizontal")
  edges$title <- paste0(
    "<b>", edge_reactions, "</b><br>", info$step,
    "<br>Genes: ", info$genes,
    "<br>Rule: ", ifelse(is.na(info$rule), info$genes, info$rule),
    ifelse(edges$role == "locked", "<br><i>Not selectable</i>", "")
  )
  edges$role <- NULL

  nodes <- data.frame(id = layout$id, label = layout$label, x = layout$x, y = layout$y,
                      group = layout$pathway_id, title = paste0(layout$label, " (", layout$id, ")<br>",
                                                                layout$pathway),
                      stringsAsFactors = FALSE)
  nodes$color.background <- unname(svm_pathway_colors[nodes$group])
  nodes$color.border <- "#7a7a7a"
  nodes$label <- ifelse(nchar(nodes$label) > 28, paste0(substr(nodes$label, 1, 26), "…"), nodes$label)

  # initial view: ganglio series (contains the default reactions) and
  # lactosylceramide; the whole network is reachable by zooming/panning
  focus <- c("C01290", layout$id[layout$pathway_id == "hsa00604"])
  # (delayed: the widget is resized while the modal dialog fades in)
  js_fit <- sprintf(
    "function() { var net = this; setTimeout(function() { net.fit({nodes: [%s], animation: false}); }, 600); }",
    paste0("'", focus, "'", collapse = ","))

  js_click <- sprintf(
    "function(params) {
       if (params.nodes.length === 0 && params.edges.length > 0) {
         var edge = this.body.data.edges.get(params.edges[0]);
         Shiny.setInputValue('%s', {reaction: edge.reaction, nonce: Math.random()});
       }
     }", click_input)

  visNetwork::visNetwork(nodes, edges, width = "100%", height = "100%") %>%
    visNetwork::visNodes(shape = "box", font = list(size = 16),
                         margin = 6, physics = FALSE) %>%
    visNetwork::visEdges(arrows = list(to = list(enabled = TRUE, scaleFactor = 0.7)),
                         smooth = list(enabled = TRUE, type = "cubicBezier",
                                       forceDirection = "horizontal", roundness = 0.4),
                         # horizontal labels: labels rotated along the edge
                         # ("middle") are not drawn by vis-network for some
                         # right-to-left edges
                         font = list(size = 18, align = "horizontal", strokeWidth = 4,
                                     background = "white", multi = FALSE),
                         selectionWidth = 2, hoverWidth = 2) %>%
    visNetwork::visPhysics(enabled = FALSE) %>%
    visNetwork::visInteraction(hover = TRUE, selectConnectedEdges = FALSE,
                               navigationButtons = TRUE, tooltipDelay = 150,
                               hoverConnectedEdges = FALSE) %>%
    visNetwork::visEvents(click = js_click) %>%
    visNetwork::visEvents(type = "once", afterDrawing = js_fit) %>%
    visNetwork::visOptions(nodesIdSelection = FALSE)
}


#' Button (and current selection summary) that opens the reaction dialog
#'
#' @param id Input id of the button; the summary is rendered into
#'   `paste0(id, "Summary")`.
#' @keywords internal
#' @noRd
svmFeatureButtonUI <- function(id) {
  tagList(
    div(
      tags$label(
        "GD2 model reactions:",
        tags$span(icon("circle-question")) %>%
          add_prompt(
            message = "Define which reactions are summed as GD2-promoting (x) and GD2-diminishing (y) features of the SVM model. The definition applies to all GD2 scores of the app.",
            position = "right", type = "info", size = "large", rounded = TRUE
          )
      )
    ),
    bs4Dash::actionButton(id, "Define reactions", icon = icon("diagram-project"),
                          status = "secondary", size = "sm"),
    uiOutput(paste0(id, "Summary"))
  )
}


#' Modal dialog for the definition of the GD2 model reactions
#' @keywords internal
#' @noRd
svmFeatureModal <- function(choices) {
  modalDialog(
    title = "Define the reactions of the GD2 score model",
    size = "xl",
    easyClose = FALSE,
    fade = TRUE,
    tags$p(
      "The GD2 score is the decision value of a linear SVM with two features: the sum of the",
      tags$b("GD2-promoting", style = paste0("color:", svm_feature_colors[["promoting"]])),
      "and the sum of the",
      tags$b("GD2-diminishing", style = paste0("color:", svm_feature_colors[["diminishing"]])),
      "reaction activity scores. Click on an arrow to assign the reaction to the group chosen",
      "below, or use the selection fields. Dashed arrows cannot be selected."
    ),
    fluidRow(
      column(
        6,
        radioButtons("svmFeatClickMode", "Clicking an arrow assigns the reaction to:",
                     choices = c("GD2-promoting" = "promoting",
                                 "GD2-diminishing" = "diminishing",
                                 "none (remove)" = "none"),
                     selected = "promoting", inline = TRUE)
      ),
      column(
        6, class = "text-right",
        bs4Dash::actionButton("svmFeatReset", "Reset to default", icon = icon("rotate-left"),
                              status = "secondary", size = "sm"),
        bs4Dash::actionButton("svmFeatClear", "Clear all", icon = icon("eraser"),
                              status = "secondary", size = "sm")
      )
    ),
    div(
      style = "border: 1px solid #dee2e6; border-radius: 4px;",
      visNetwork::visNetworkOutput("svmFeatNetwork", height = "560px")
    ),
    div(
      style = "margin: 6px 0 12px 0; font-size: 0.9em;",
      lapply(names(svm_pathway_colors), function(p) tags$span(
        style = paste0("display:inline-block; padding:1px 8px; margin-right:6px; border:1px solid #7a7a7a; background:",
                       svm_pathway_colors[[p]], ";"),
        title = p,
        c(hsa00600 = "Sphingolipid", hsa00601 = "Lacto/neolacto series",
          hsa00603 = "Globo/isoglobo series", hsa00604 = "Ganglio series")[[p]]
      )),
      tags$span(style = paste0("margin-left:14px; color:", svm_feature_colors[["promoting"]], "; font-weight:bold;"),
                "→ GD2-promoting"),
      tags$span(style = paste0("margin-left:10px; color:", svm_feature_colors[["diminishing"]], "; font-weight:bold;"),
                "→ GD2-diminishing"),
      tags$span(style = "margin-left:10px; color:#9e9e9e;", "→ not used"),
      tags$span(style = "margin-left:10px; color:#bdbdbd;", "⇢ not selectable")
    ),
    fluidRow(
      column(6, selectizeInput("svmFeatPromoting", "GD2-promoting reactions:",
                               choices = choices, multiple = TRUE, width = "100%",
                               options = list(plugins = list("remove_button")))),
      column(6, selectizeInput("svmFeatDiminishing", "GD2-diminishing reactions:",
                               choices = choices, multiple = TRUE, width = "100%",
                               options = list(plugins = list("remove_button"))))
    ),
    uiOutput("svmFeatValidation"),
    footer = tagList(
      shiny::modalButton("Cancel"),
      bs4Dash::actionButton("svmFeatApply", "Apply", icon = icon("check"), status = "primary")
    )
  )
}


#' Server logic of the GD2 model reaction definition
#'
#' @param input,output,session Shiny objects.
#' @param mgraph Substrate graph (igraph).
#' @param available Reactions available in the training data.
#' @param button_ids Ids of the buttons that open the dialog.
#' @return A `reactiveVal` with the applied definition
#'   (`list(promoting = ..., diminishing = ...)`).
#' @keywords internal
#' @noRd
svmFeatureSelectionServer <- function(input, output, session, mgraph, available,
                                      button_ids) {
  config <- getSVMReactionConfig()
  defaults <- getDefaultSVMReactions(config)
  selectable <- getSelectableSVMReactions(available, config)
  layout <- getSubstrateGraphLayout()
  reaction_table <- getReactionTable(mgraph)
  edge_reactions <- vapply(igraph::edge_attr(mgraph, "miriam.kegg.reaction"),
                           function(x) paste(unlist(x), collapse = ";"), "", USE.NAMES = FALSE)
  edge_genes <- reaction_table$genes[match(edge_reactions, reaction_table$reaction)]

  sel_tab <- reaction_table[reaction_table$reaction %in% selectable, ]
  choices <- stats::setNames(sel_tab$reaction, sel_tab$choice_label)

  applied <- reactiveVal(defaults)
  draft <- reactiveVal(defaults)
  modal_opened <- reactiveVal(0)

  set_draft <- function(promoting, diminishing) {
    promoting <- intersect(unique(promoting), selectable)
    diminishing <- setdiff(intersect(unique(diminishing), selectable), promoting)
    cur <- draft()
    if (!identical(cur$promoting, promoting) || !identical(cur$diminishing, diminishing)) {
      draft(list(promoting = promoting, diminishing = diminishing))
    }
  }

  ## open the dialog -----
  lapply(button_ids, function(id) {
    observeEvent(input[[id]], {
      draft(applied())
      modal_opened(modal_opened() + 1)
      showModal(svmFeatureModal(choices))
      updateSelectizeInput(session, "svmFeatPromoting", selected = applied()$promoting)
      updateSelectizeInput(session, "svmFeatDiminishing", selected = applied()$diminishing)
    })
  })

  ## summary below the buttons -----
  lapply(button_ids, function(id) {
    output[[paste0(id, "Summary")]] <- renderUI({
      f <- applied()
      is_default <- identical(f, defaults)
      tags$small(
        style = "display:block; margin-top:4px;",
        tags$span(style = paste0("color:", svm_feature_colors[["promoting"]], "; font-weight:bold;"),
                  "Promoting: "), paste(f$promoting, collapse = ", "), tags$br(),
        tags$span(style = paste0("color:", svm_feature_colors[["diminishing"]], "; font-weight:bold;"),
                  "Diminishing: "), paste(f$diminishing, collapse = ", "),
        if (is_default) tags$span(style = "color:#6c757d;", " (default)")
      )
    })
  })

  ## network -----
  output$svmFeatNetwork <- visNetwork::renderVisNetwork({
    req(modal_opened() > 0)  # re-render each time the dialog is opened
    d <- shiny::isolate(draft())
    svmFeatureNetwork(mgraph, d$promoting, d$diminishing, selectable,
                      layout = layout, reaction_table = reaction_table)
  })

  ## click on an arrow -----
  observeEvent(input$svmFeatEdgeClick, {
    r <- input$svmFeatEdgeClick$reaction
    req(r %in% selectable)
    d <- draft()
    mode <- input$svmFeatClickMode
    if (mode == "promoting") {
      if (r %in% d$promoting) d$promoting <- setdiff(d$promoting, r) else d$promoting <- c(d$promoting, r)
      d$diminishing <- setdiff(d$diminishing, r)
    } else if (mode == "diminishing") {
      if (r %in% d$diminishing) d$diminishing <- setdiff(d$diminishing, r) else d$diminishing <- c(d$diminishing, r)
      d$promoting <- setdiff(d$promoting, r)
    } else {
      d$promoting <- setdiff(d$promoting, r)
      d$diminishing <- setdiff(d$diminishing, r)
    }
    set_draft(d$promoting, d$diminishing)
  })

  ## select inputs -> draft (a reaction moved into one group leaves the other) --
  observeEvent(input$svmFeatPromoting, ignoreNULL = FALSE, ignoreInit = TRUE, {
    p <- as.character(input$svmFeatPromoting)
    d <- draft()
    if (setequal(p, d$promoting)) return()
    set_draft(p, setdiff(d$diminishing, p))
  })
  observeEvent(input$svmFeatDiminishing, ignoreNULL = FALSE, ignoreInit = TRUE, {
    m <- as.character(input$svmFeatDiminishing)
    d <- draft()
    if (setequal(m, d$diminishing)) return()
    set_draft(setdiff(d$promoting, m), m)
  })

  observeEvent(input$svmFeatReset, set_draft(defaults$promoting, defaults$diminishing))
  observeEvent(input$svmFeatClear, set_draft(character(0), character(0)))

  ## draft -> select inputs and network -----
  observeEvent(draft(), {
    d <- draft()
    if (!setequal(as.character(input$svmFeatPromoting), d$promoting)) {
      updateSelectizeInput(session, "svmFeatPromoting", selected = d$promoting)
    }
    if (!setequal(as.character(input$svmFeatDiminishing), d$diminishing)) {
      updateSelectizeInput(session, "svmFeatDiminishing", selected = d$diminishing)
    }
    style <- svmFeatureEdgeStyle(edge_reactions, d$promoting, d$diminishing, selectable,
                                 edge_genes = edge_genes)
    style$role <- NULL
    style$id <- paste0("e", seq_along(edge_reactions))
    visNetwork::visUpdateEdges(visNetwork::visNetworkProxy("svmFeatNetwork", session = session),
                               edges = style)
  })

  output$svmFeatValidation <- renderUI({
    d <- draft()
    msg <- tryCatch({
      checkSVMReactions(d$promoting, d$diminishing, available)
      NULL
    }, error = function(e) conditionMessage(e))
    if (is.null(msg)) return(NULL)
    tags$div(style = "color:#dc3545;", icon("triangle-exclamation"), msg)
  })

  ## apply -----
  observeEvent(input$svmFeatApply, {
    d <- draft()
    ok <- tryCatch({
      checkSVMReactions(d$promoting, d$diminishing, available)
      TRUE
    }, error = function(e) {
      showNotification(conditionMessage(e), type = "error")
      FALSE
    })
    req(ok)
    # keep the canonical default (same order) if the default set is selected
    if (setequal(d$promoting, defaults$promoting) && setequal(d$diminishing, defaults$diminishing)) {
      d <- defaults
    }
    applied(d)
    shiny::removeModal()
    showNotification("GD2 model reactions updated. GD2 scores are recomputed.",
                     type = "message", duration = 4)
  })

  applied
}
