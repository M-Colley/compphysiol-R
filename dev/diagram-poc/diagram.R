# Proof of concept: render a compartment-model-like graph with mermaid and
# Graphviz from R. Not part of the package (dev/ is in .Rbuildignore).
#
# A graph is a list with
#   nodes: data.frame(id, label, cluster, shape)
#          cluster = container the node is drawn in (NA = top level)
#          shape   = "box" (state), "point" (reaction junction), "none" (source/sink)
#   edges: data.frame(from, to, label)
# The renderers know nothing about CompartmentModel.

# ---- toy graphs --------------------------------------------------------------

.graph <- function(nodes, edges) {
  nodes$cluster[is.null(nodes$cluster)] <- NA_character_
  list(nodes = nodes, edges = edges)
}

#' Small model exercising the hard cases: containers, source/sink, parallel
#' edges, and a reaction with two products.
toy_small <- function() {
  nodes <- data.frame(
    id = c("gut_drug", "cen_drug", "cen_M1", "cen_M2", "per_drug",
           "rxn1", "src", "sink"),
    label = c("drug", "drug", "M1", "M2", "drug", "", "dose", "elim"),
    cluster = c("gut", "cen", "cen", "cen", "per", "cen", NA, NA),
    shape = c(rep("box", 5), "point", "none", "none")
  )
  edges <- data.frame(
    from  = c("src", "gut_drug", "cen_drug", "cen_drug", "per_drug",
              "cen_drug", "rxn1", "rxn1", "cen_M1"),
    to    = c("gut_drug", "cen_drug", "per_drug", "per_drug", "cen_drug",
              "rxn1", "cen_M1", "cen_M2", "sink"),
    label = c("", "ka", "Q", "PS", "Q", "CL_met", "", "", "CL_ren")
  )
  .graph(nodes, edges)
}

#' Whole-body PBPK-sized graph: organs between arterial and venous blood,
#' two molecules per organ, portal circulation, hepatic metabolism and renal
#' elimination.
toy_wholebody <- function(molecules = c("drug", "met")) {
  organs <- c("adipose", "bone", "brain", "gut", "heart", "kidney", "liver",
              "muscle", "skin", "spleen", "pancreas", "lung", "art", "ven")
  nodes <- expand.grid(molec = molecules, cmt = organs,
                       stringsAsFactors = FALSE)
  nodes <- data.frame(
    id = paste(nodes$cmt, nodes$molec, sep = "_"),
    label = nodes$molec, cluster = nodes$cmt, shape = "box"
  )
  nodes <- rbind(nodes, data.frame(
    id = c("rxn_liver", "sink"), label = c("", "urine"),
    cluster = c("liver", NA), shape = c("point", "none")
  ))

  tissues <- setdiff(organs, c("lung", "art", "ven"))
  to_ven <- setdiff(tissues, c("gut", "spleen", "pancreas"))
  flows <- rbind(
    data.frame(from = "art", to = tissues),
    data.frame(from = to_ven, to = "ven"),
    data.frame(from = c("gut", "spleen", "pancreas"), to = "liver"),
    data.frame(from = c("ven", "lung"), to = c("lung", "art"))
  )
  edges <- do.call(rbind, lapply(molecules, function(m) data.frame(
    from = paste(flows$from, m, sep = "_"),
    to = paste(flows$to, m, sep = "_"),
    label = ""
  )))
  edges <- rbind(edges, data.frame(
    from = c("liver_drug", "rxn_liver", "kidney_met"),
    to = c("rxn_liver", "liver_met", "sink"),
    label = c("CL_hep", "", "CL_ren")
  ))
  .graph(nodes, edges)
}

# ---- text generation ---------------------------------------------------------

#' Graph -> mermaid flowchart code.
#' Uses only old syntax (`graph`, `subgraph Title`, `-->|label|`) so that the
#' mermaid bundled with DiagrammeR can parse it.
as_mermaid <- function(g, direction = "LR") {
  node_line <- function(i) {
    n <- g$nodes[i, ]
    switch(n$shape,
      box   = sprintf("%s[\"%s\"]", n$id, n$label),
      point = sprintf("%s(( ))", n$id),
      none  = sprintf("%s>\"%s\"]", n$id, n$label)
    )
  }
  lines <- sprintf("graph %s", direction)
  top <- is.na(g$nodes$cluster)
  lines <- c(lines, vapply(which(top), node_line, ""))
  for (cl in unique(g$nodes$cluster[!top])) {
    idx <- which(g$nodes$cluster %in% cl)
    lines <- c(lines, sprintf("subgraph %s", cl),
               paste0("  ", vapply(idx, node_line, "")), "end")
  }
  e <- g$edges
  lines <- c(lines, ifelse(
    nzchar(e$label),
    sprintf("%s -->|%s| %s", e$from, e$label, e$to),
    sprintf("%s --> %s", e$from, e$to)
  ))
  structure(paste(lines, collapse = "\n"), class = "diagram_code")
}

#' Graph -> Graphviz DOT code.
as_dot <- function(g, direction = "LR") {
  node_line <- function(i) {
    n <- g$nodes[i, ]
    attrs <- switch(n$shape,
      box   = sprintf("label=\"%s\", shape=box, style=rounded", n$label),
      point = "label=\"\", shape=point, width=0.1",
      none  = sprintf("label=\"%s\", shape=plaintext", n$label)
    )
    sprintf("%s [%s];", n$id, attrs)
  }
  lines <- c("digraph model {",
             sprintf("  rankdir=%s; compound=true;", direction),
             "  graph [fontname=Helvetica]; node [fontname=Helvetica]; edge [fontname=Helvetica, fontsize=10];")
  top <- is.na(g$nodes$cluster)
  lines <- c(lines, paste0("  ", vapply(which(top), node_line, "")))
  for (cl in unique(g$nodes$cluster[!top])) {
    idx <- which(g$nodes$cluster %in% cl)
    lines <- c(lines,
               sprintf("  subgraph cluster_%s { label=\"%s\"; style=rounded;", cl, cl),
               paste0("    ", vapply(idx, node_line, "")), "  }")
  }
  e <- g$edges
  lines <- c(lines, sprintf("  %s -> %s%s;", e$from, e$to,
                            ifelse(nzchar(e$label),
                                   sprintf(" [label=\"%s\"]", e$label), "")),
             "}")
  structure(paste(lines, collapse = "\n"), class = "diagram_code")
}

print.diagram_code <- function(x, ...) {
  cat(x, "\n")
  invisible(x)
}

# ---- rendering ---------------------------------------------------------------

.in_knitr <- function() isTRUE(getOption("knitr.in.progress"))

#' Render with mermaid.
#' route = "widget": DiagrammeR htmlwidget (console viewer, HTML documents).
#' route = "quarto": emit a native ```{mermaid} block (Quarto documents only);
#'   Quarto renders it with its own, current mermaid.
#' file: write a static image (.png/.pdf) by screenshotting the widget in a
#'   headless Chromium (webshot2); fails without a Chromium-based browser.
plot_as_mermaid <- function(g, route = c("widget", "quarto"), file = NULL) {
  route <- match.arg(route)
  code <- as_mermaid(g)
  if (route == "quarto") {
    stopifnot(.in_knitr())
    return(knitr::asis_output(paste0("\n```{mermaid}\n", code, "\n```\n")))
  }
  widget <- DiagrammeR::mermaid(code)
  if (is.null(file)) return(widget)
  html <- tempfile(fileext = ".html")
  htmlwidgets::saveWidget(widget, html, selfcontained = FALSE)
  webshot2::webshot(html, file, selector = ".mermaid", zoom = 2)
  invisible(file)
}

#' Render with Graphviz.
#' route = "widget": DiagrammeR::grViz htmlwidget (viz.js) for console/HTML.
#'   In a non-HTML knitr document (PDF/Word) it switches to a static image
#'   automatically, without a browser.
#' route = "quarto": emit a native ```{dot} block (Quarto documents only).
#' file: write .svg/.png/.pdf via DiagrammeRsvg (V8) + rsvg, no browser.
plot_as_graphviz <- function(g, route = c("widget", "quarto"), file = NULL) {
  route <- match.arg(route)
  code <- as_dot(g)
  if (route == "quarto") {
    stopifnot(.in_knitr())
    return(knitr::asis_output(paste0("\n```{dot}\n", code, "\n```\n")))
  }
  widget <- DiagrammeR::grViz(code)
  if (is.null(file) && .in_knitr() && !knitr::is_html_output()) {
    file <- knitr::fig_path(".pdf")
    dir.create(dirname(file), showWarnings = FALSE, recursive = TRUE)
    .export_graphviz(widget, file)
    return(knitr::include_graphics(file))
  }
  if (is.null(file)) return(widget)
  .export_graphviz(widget, file)
  invisible(file)
}

.export_graphviz <- function(widget, file) {
  svg <- DiagrammeRsvg::export_svg(widget)
  switch(tolower(tools::file_ext(file)),
    svg = writeLines(svg, file),
    png = rsvg::rsvg_png(charToRaw(svg), file, width = 2000),
    pdf = rsvg::rsvg_pdf(charToRaw(svg), file),
    stop("Unsupported file type: ", file)
  )
}
