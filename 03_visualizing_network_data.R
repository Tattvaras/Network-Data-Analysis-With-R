# 03_visualizing_network_data.R  --------------------------------------------
suppressPackageStartupMessages(library(igraph))
source("C:/Users/LENOVO/Dropbox/Stats-Up/Network Data Analysis With R/utils/plots.R")

## -------------------------------------------------------------------
## 3.3 Graph Layouts — Example graphs
## -------------------------------------------------------------------

# Lattice: 5 x 5 x 5 (undirected)
g_lattice <- make_lattice(c(5, 5, 5))   # 125 vertices

# Blog network (directed); prefer 'sand' dataset if available
if (requireNamespace("sand", quietly = TRUE)) {
  data("aidsblog", package = "sand")
  g_blog <- sand::aidsblog
} else {
  # Fallback: small synthetic directed "blog-like" graph (clustered + interlinks)
  set.seed(3)
  g_blog <- sample_pa(146, power = 1, directed = TRUE)
  warning("Package 'sand' not found; using a synthetic directed graph as a fallback.")
}

## A small helper for faint edges (less clutter)
fade <- function(col = "grey40", alpha = 0.25) grDevices::adjustcolor(col, alpha.f = alpha)

## -------------------------------------------------------------------
## 3.3.1 Circular layouts (Fig. 3.1 style)
## -------------------------------------------------------------------
lay_circ_lat  <- layout_in_circle(g_lattice)
lay_circ_blog <- layout_in_circle(g_blog)

# Lattice in circle
save_igraph_pdf(
  g_lattice, "Diagrams/3-3-1_circular-lattice.pdf",
  layout = lay_circ_lat,
  vertex.size = 4, vertex.label = NA,
  edge.color = fade("grey40", 0.35)
)

# Blog network in circle
save_igraph_pdf(
  g_blog, "Diagrams/3-3-1_circular-aidsblog.pdf",
  layout = lay_circ_blog,
  vertex.size = 4, vertex.label = NA,
  edge.arrow.size = 0.4,
  edge.color = fade("grey40", 0.35)
)

## -------------------------------------------------------------------
## 3.3.2 Force-directed (Fruchterman–Reingold) layouts (Fig. 3.2 style)
## -------------------------------------------------------------------
set.seed(7)  # deterministic placement
lay_fr_lat  <- layout_with_fr(g_lattice)
lay_fr_blog <- layout_with_fr(g_blog)

# Lattice — FR
save_igraph_pdf(
  g_lattice, "Diagrams/3-3-2_fr-lattice.pdf",
  layout = lay_fr_lat,
  vertex.size = 4, vertex.label = NA,
  edge.color = fade("grey40", 0.35)
)

# Blog network — FR
save_igraph_pdf(
  g_blog, "Diagrams/3-3-2_fr-aidsblog.pdf",
  layout = lay_fr_blog,
  vertex.size = 4, vertex.label = NA,
  edge.arrow.size = 0.4,
  edge.color = fade("grey40", 0.35)
)

## -------------------------------------------------------------------
## 3.4 Decorating Graph Layouts (condensed)
## -------------------------------------------------------------------
setwd("C:/Users/LENOVO/Dropbox/Stats-Up/Network Data Analysis With R")


fade <- function(col = "grey40", alpha = 0.25) grDevices::adjustcolor(col, alpha.f = alpha)

# --- Zachary’s Karate Club (undecorated vs decorated) ----------------
if (requireNamespace("igraphdata", quietly = TRUE)) {
  data("karate", package = "igraphdata")
} else {
  stop("Please install 'igraphdata' for the karate network example.")
}

set.seed(42)
lay_k <- layout_with_kk(karate)  # reproducible layout used for both plots

# (a) Plain (no attributes mapped)
save_igraph_pdf(
  karate, "Diagrams/3-4-1_karate-plain.pdf",
  layout = lay_k, vertex.size = 10,
  vertex.label = V(karate)$name, vertex.color = NA,
  edge.color = fade()
)

# (b) Decorated: leaders as rectangles; factions by color; size by strength; edge width by weight
V(karate)$label <- sub("Actor ", "", V(karate)$name)
V(karate)$shape <- "circle"
V(karate)[c("Mr Hi","John A")]$shape <- "rectangle"

# Faction colors (1=red, 2=blue); handle NA safely
fac <- ifelse(is.na(V(karate)$Faction), 0L, V(karate)$Faction)
V(karate)$color <- c("grey80","red","dodgerblue")[fac + 1L]

# Vertex size by strength (sum of incident weights); fall back to degree if no weights
if (is.null(E(karate)$weight)) E(karate)$weight <- 1
str_k <- strength(karate)
V(karate)$size <- 4 * sqrt(str_k)
E(karate)$width <- E(karate)$weight

# Edge color within/between factions
F1 <- V(karate)[Faction == 1]
F2 <- V(karate)[Faction == 2]
E(karate)[ F1 %--% F1 ]$color <- "pink"
E(karate)[ F2 %--% F2 ]$color <- "lightblue"
E(karate)[ F1 %--% F2 ]$color <- "yellow"

V(karate)$label.dist <- ifelse(V(karate)$size >= 9, 0, 1)

save_igraph_pdf(
  karate, "Diagrams/3-4-1_karate-decorated.pdf",
  layout = lay_k
)

# --- Lazega Lawyers (single decorated view) --------------------------
if (requireNamespace("sand", quietly = TRUE)) {
  data("lazega", package = "sand")
  g.lazega <- sand::lazega
  
  # Colors by office; shapes by practice; size by years; label by seniority
  colbar <- c("red","dodgerblue","goldenrod")
  V(g.lazega)$color <- colbar[ as.integer(as.factor(V(g.lazega)$Office)) ]
  shpbar <- c("circle","square")
  V(g.lazega)$shape <- shpbar[ as.integer(as.factor(V(g.lazega)$Practice)) ]
  V(g.lazega)$size  <- 3.5 * sqrt(pmax(V(g.lazega)$Years, 0))
  V(g.lazega)$label <- V(g.lazega)$Seniority
  
  set.seed(42)
  lay_lz <- layout_with_fr(g.lazega)
  
  save_igraph_pdf(
    g.lazega, "Diagrams/3-4-2_lazega-decorated.pdf",
    layout = lay_lz, vertex.label.cex = 0.7, edge.color = fade()
  )
}

## -------------------------------------------------------------------
## 3.5 Visualizing Large Networks
## -------------------------------------------------------------------

# --- French political blogs (full, colored by party) -----------------
if (requireNamespace("sand", quietly = TRUE)) {
  data("fblog", package = "sand")
  fblog <- sand::fblog
} else {
  stop("Please install 'sand' for the political blogs example (fblog).")
}

# Party factor and colors (need up to 9)
party_f <- as.factor(V(fblog)$PolParty)
party_names <- levels(party_f)
if (requireNamespace("RColorBrewer", quietly = TRUE)) {
  cols <- RColorBrewer::brewer.pal(max(9, length(party_names)), "Set1")[seq_along(party_names)]
} else {
  cols <- grDevices::rainbow(length(party_names))
}
V(fblog)$color <- cols[ as.integer(party_f) ]

# (a) Kamada–Kawai layout
set.seed(42)
lay_kk <- layout_with_kk(fblog)
save_igraph_pdf(
  fblog, "Diagrams/3-5-1_fblog_kk.pdf",
  layout = lay_kk, vertex.size = 3, vertex.label = NA, edge.color = fade()
)

# (b) DrL layout (good for larger graphs)
set.seed(42)
lay_drl <- layout_with_drl(fblog)
save_igraph_pdf(
  fblog, "Diagrams/3-5-1_fblog_drl.pdf",
  layout = lay_drl, vertex.size = 3, vertex.label = NA, edge.color = fade()
)

# (c) Coarsen by party (contract to meta-nodes; edge weights = counts)
party_nums <- as.integer(party_f)
fblog.c <- contract(fblog, party_nums, vertex.attr.comb = "first")
E(fblog.c)$weight <- 1
fblog.c <- simplify(fblog.c, edge.attr.comb = list(weight = "sum", "ignore"))

party_size <- as.vector(table(party_f))
V(fblog.c)$name  <- party_names
V(fblog.c)$color <- cols
V(fblog.c)$size  <- 5 * sqrt(party_size)
ew <- sqrt(E(fblog.c)$weight)

save_igraph_pdf(
  fblog.c, "Diagrams/3-5-2_fblog_coarsened-by-party.pdf",
  layout = layout_with_fr(fblog.c),
  vertex.label = V(fblog.c)$name,
  edge.width = ew, edge.arrow.size = 0, edge.color = fade()
)

# --- Egocentric views (karate: vertices 1 and 34) --------------------
k.nb <- make_ego_graph(karate, order = 1)
k.1  <- k.nb[[1]]
k.34 <- k.nb[[34]]

save_igraph_pdf(
  k.1, "Diagrams/3-5-3_karate_ego-1.pdf",
  layout = layout_with_fr(k.1), vertex.label = NA,
  vertex.color = c("red", rep("lightblue", vcount(k.1) - 1)),
  edge.color = fade()
)

save_igraph_pdf(
  k.34, "Diagrams/3-5-3_karate_ego-34.pdf",
  layout = layout_with_fr(k.34), vertex.label = NA,
  vertex.color = c(rep("lightblue", vcount(k.34) - 1), "red"),
  edge.color = fade()
)
