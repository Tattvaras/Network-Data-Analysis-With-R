# utils/plots.R  --------------------------------------------------------------
# Helpers for whitespace-free igraph PDFs

suppressPackageStartupMessages(library(igraph))

# Save a graph as a tightly cropped PDF (no margins/box, fills canvas)
# utils/plots.R
save_igraph_pdf <- function(g, file, width=7, height=5, layout=NULL, ...) {
  dir.create(dirname(file), showWarnings = FALSE, recursive = TRUE)
  pdf(file, width=width, height=height, onefile=FALSE, useDingbats=FALSE)
  op <- par(mar=rep(0.1,4), xaxs="i", yaxs="i")
  on.exit({ par(op); dev.off() }, add=TRUE)
  plot(
    g,
    layout = if (is.null(layout)) layout_nicely(g) else layout,
    margin = 0.05, frame = FALSE, asp = 0,
    ...
  )
}