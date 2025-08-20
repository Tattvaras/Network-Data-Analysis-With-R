# 02_manipulating_network_data.R  -------------------------------------------
suppressPackageStartupMessages(library(igraph))
source("utils/plots.R")

# ---- 2.2.1 Undirected & Directed Graphs -----------------------------------

# Undirected toy graph
g <- graph_from_literal(
  1-2, 1-3, 2-3, 2-4,
  3-5, 4-5, 4-6, 4-7,
  5-6, 6-7
)
# Quick console peeks (optional)
# V(g); E(g); print_all(g)

save_igraph_pdf(g, "Diagrams/2-2-1_undirected.pdf")

# Directed toy graph (minus/plus convention; 2++3 is mutual)
dg <- graph_from_literal(1-+2, 1-+3, 2++3)
save_igraph_pdf(dg, "Diagrams/2-2-1_directed.pdf")

# Labeled vertices (names instead of numbers)
dgl <- graph_from_literal(Sam-+Mary, Sam-+Tom, Mary++Tom)
save_igraph_pdf(dgl, "Diagrams/2-2-1_labeled.pdf")

## 2.2.2 Graph Representations ----------------------------------------------

# Example graph
g <- graph(edges = c(1,2, 1,3, 2,3, 2,4), n = 4, directed = FALSE)
V(g)$name <- c("A", "B", "C", "D")

# Plot and save
save_igraph_pdf(g, "Diagrams/2-2-2_example-graph.pdf", vertex.color="skyblue",
                vertex.size=30, vertex.label.color="black")

# Adjacency List
adj_list <- as_adj_list(g)
adj_list

# Edge List
edge_list <- as_edgelist(g)
edge_list

# Adjacency Matrix
adj_matrix <- as_adj(g, sparse = FALSE)
adj_matrix


# --- Define a small undirected toy graph: V = {A,B,C,D,E}
Vn <- c("A","B","C","D","E")

# Edge list (unordered pairs):
# e1: A-B, e2: A-C, e3: B-C, e4: B-D, e5: C-E, e6: D-E
edges_chr <- matrix(c(
  "A","B",
  "A","C",
  "B","C",
  "B","D",
  "C","E",
  "D","E"
), byrow = TRUE, ncol = 2)

# Optional weights (to show in data frame form)
w <- c(1.0, 1.5, 0.8, 1.2, 1.1, 0.9)

# Data-frame representation
df <- data.frame(from = edges_chr[,1],
                 to   = edges_chr[,2],
                 weight = w,
                 stringsAsFactors = FALSE)

# Build graph from data frame; ensure vertex set includes all Vn
g_rep <- graph_from_data_frame(df, directed = FALSE, vertices = data.frame(name = Vn))

# Fix vertex ordering to A..E for consistent matrices
g_rep <- permute(g_rep, match(Vn, V(g_rep)$name))

# Save a clean diagram (tight margins) --------
save_igraph_pdf(
  g_rep,
  file   = "Diagrams/2-2-2_rep-graph.pdf",
  vertex.label.cex = 1.2,
  vertex.size = 20,
  vertex.color = "white",
  vertex.frame.color = "black",
  edge.width = 2
)

# Derivations to paste into slides (if needed) -
EL <- as_edgelist(g_rep, names = TRUE)                 # 6 x 2 edge list (character)
A  <- as.matrix(as_adj(g_rep, sparse = FALSE))         # 5 x 5 adjacency (A..E order)
Inc <- incidence_matrix(g_rep, sparse = FALSE)         # 5 x 6 incidence (rows=A..E, cols=e1..e6)

# For sanity (not required): set column names for incidence as e1..e6
colnames(Inc) <- paste0("e", seq_len(ncol(Inc)))

# Print to console if you want to verify
# EL; A; Inc

# Edge list & adjacency from g
el <- as_edgelist(g, names = TRUE)    # matrix (char)
A  <- as_adj(g, sparse = FALSE)       # dense adjacency

# Build from a data frame (with an edge attribute)
df <- data.frame(
  from   = c("u","u","v","w"),
  to     = c("v","w","w","x"),
  weight = c(1.2, 0.7, 2.5, 1.0)
)
gdf <- graph_from_data_frame(df, directed = FALSE)
# scale weights to a nice stroke range
w <- E(gdf)$weight
rng <- range(w)
ew <- if (diff(rng) == 0) rep(3, length(w)) else 1 + 4*(w - rng[1]) / diff(rng)
save_igraph_pdf(gdf, "Diagrams/2-2-2_from-data-frame.pdf", edge.width = ew)

# Bipartite example (robust way) -> incidence matrix
left  <- c("a","b","c")
right <- c("1","2","3")
edges <- data.frame(
  from = c("a","a","b","c"),
  to   = c("1","2","2","3")
)
verts <- rbind(
  data.frame(name = left,  type = TRUE),
  data.frame(name = right, type = FALSE)
)
B <- graph_from_data_frame(edges, directed = FALSE, vertices = verts)
I <- as_incidence_matrix(B)  # rows: left; cols: right (because of 'type')
# View(I)  # optional
save_igraph_pdf(B, "Diagrams/2-2-2_bipartite.pdf")

# ---- 2.2.3 Operations on Graphs -------------------------------------------

# Base graph from 2.2.1
g <- graph_from_literal(
  1-2, 1-3, 2-3, 2-4,
  3-5, 4-5, 4-6, 4-7,
  5-6, 6-7
)

# Reproducible, shared layout for comparability
set.seed(1)
L_g <- layout_nicely(g)

# --- Base plot ---
save_igraph_pdf(g, "Diagrams/2-2-3_base.pdf", layout = L_g)

# --- Induced subgraph on vertices {1,2,3,4} ---
S_vids <- c("1","2","3","4")
S <- induced_subgraph(g, vids = S_vids)

# Reuse the positions from L_g for the chosen vertices
idx <- match(S_vids, V(g)$name)
L_S  <- L_g[idx, , drop = FALSE]

# Optional: highlight selected vertices
V_S_col <- rep("gray20", vcount(S))
V_S_col[] <- "gray20"
save_igraph_pdf(
  S, "Diagrams/2-2-3_subgraph.pdf",
  layout = L_S,
  vertex.color = "steelblue", vertex.frame.color = NA
)

# --- Complement graph on the same vertex set ---
Gc <- complementer(graph = g, loops = FALSE)

# Same vertex order -> same layout
save_igraph_pdf(
  Gc, "Diagrams/2-2-3_complement.pdf",
  layout = L_g
)
# Optional: quick summaries for the talk track (console only)
# degree(g)
# components(g)$csize
# shortest_paths(g, from = "1", to = "3")$vpath[[1]]

# 2.3 Decorating Network Graphs --------------------------------------------

# Small directed graph for illustration
dg <- graph_from_literal(Sam-+Mary, Sam-+Tom, Mary++Tom)

# Vertex attributes
V(dg)$gender <- c("M", "F", "M")
V(dg)$color  <- c("lightblue", "pink", "lightblue")  # to visualize gender

# Edge attributes
E(dg)$type   <- c("mentorship", "colleague", "collaboration", "collaboration")
E(dg)$weight <- c(1,            0.5,         0.8,             0.8)


# Save with colors
setwd("C:/Users/LENOVO/Dropbox/Stats-Up/Network Data Analysis With R")
save_igraph_pdf(
  dg, "Diagrams/2-3-vertex-edge-attributes.pdf",
  vertex.color = V(dg)$color, edge.width = 1 + 3 * E(dg)$weight
)

# Weighted graph example
wg <- make_ring(5)
E(wg)$weight <- runif(ecount(wg))
save_igraph_pdf(
  wg, "Diagrams/2-3-weighted-graph.pdf",
  edge.width = 1 + 20 * E(wg)$weight
)

# Graph attribute example
wg$name <- "Toy Weighted Ring"


## -------------------------------------------------------------------
## 2.4 Talking About Graphs
## -------------------------------------------------------------------
suppressPackageStartupMessages(library(igraph))
source("C:/Users/LENOVO/Dropbox/Stats-Up/Network Data Analysis With R/utils/plots.R")


setwd("C:/Users/LENOVO/Dropbox/Stats-Up/Network Data Analysis With R")
## Reuse the base toy graph from 2.2.1 (g), or recreate here for safety:
if (!exists("g")) {
  g <- graph_from_literal(
    1-2, 1-3, 2-3, 2-4,
    3-5, 4-5, 4-6, 4-7,
    5-6, 6-7
  )
}

## Also reuse the small digraph from 2.2.1, or recreate:
if (!exists("dg")) {
  dg <- graph_from_literal(1-+2, 1-+3, 2++3)  # weakly connected, not strongly
}

# Consistent layout for comparability in this section
lay_g  <- layout_with_fr(g)
lay_dg <- layout_with_fr(dg)

# ------------------------- 2.4.1 Basic Graph Concepts ------------------------

## (A) Simple vs Multi-graph; simplify() to weighted
# Start: simple graph
save_igraph_pdf(g, "Diagrams/2-4-1_simple.pdf", layout = lay_g)

# Create a multi-graph by duplicating an existing edge and adding a loop
mg <- g + edge(2, 3) + edge(5, 5)  # 5,5 creates a loop on vertex 5

# Mark all multiplicities as 1 to prepare sum-combination
E(mg)$weight <- 1

# Multi-graph visualization (show parallel edge and loop)
save_igraph_pdf(
  mg, "Diagrams/2-4-1_multigraph.pdf", layout = lay_g,
  edge.curved = 0.25, vertex.frame.color = "grey30"
)

# Collapse multiples/loops into a simple weighted graph (weights = multiplicity)
wg <- simplify(mg, remove.loops = TRUE,
               edge.attr.comb = list(weight = "sum", "ignore"))
# Edge width proportional to weight
ew <- 1 + 2 * (E(wg)$weight - min(E(wg)$weight)) /
  max(1, diff(range(E(wg)$weight)))
save_igraph_pdf(
  wg, "Diagrams/2-4-1_weighted-from-multigraph.pdf", layout = lay_g,
  edge.width = ew
)

## (B) Adjacency & Neighbors (highlight neighbors of vertex 5)
vstar <- 5
nb    <- neighbors(g, vstar)
vcol  <- rep("grey80", vcount(g)); vcol[vstar] <- "gold"; vcol[nb] <- "skyblue"
vsz   <- rep(16, vcount(g));      vsz[vstar]  <- 22

save_igraph_pdf(
  g, "Diagrams/2-4-1_neighbors-v5.pdf", layout = lay_g,
  vertex.color = vcol, vertex.size = vsz, vertex.label.color = "black",
  main = NULL
)

## (C) Degrees in undirected graph (size by degree)
deg <- degree(g)
vsz_deg <- 10 + 10 * (deg - min(deg)) / max(1, diff(range(deg)))
save_igraph_pdf(
  g, "Diagrams/2-4-1_degree-sized.pdf", layout = lay_g,
  vertex.size = vsz_deg, vertex.label.cex = 0.9
)

## (D) Directed in-/out-degree annotation
din  <- degree(dg, mode = "in")
dout <- degree(dg, mode = "out")
labs <- paste0(V(dg)$name, "\n(", din, ",", dout, ")")
save_igraph_pdf(
  dg, "Diagrams/2-4-1_dg-in-out.pdf", layout = lay_dg,
  vertex.label = labs, edge.arrow.size = 0.6
)

## (E) Components & connectivity (build a graph with 2 components)
g2 <- make_graph(~ 1-2, 2-3, 3-1,  4-5, 5-6)  # two components: {1,2,3} and {4,5,6}
cl <- components(g2)
vcol2 <- c("#69b3a2", "#e07a5f")[cl$membership]
save_igraph_pdf(
  g2, "Diagrams/2-4-1_components.pdf",
  layout = layout_with_fr(g2), vertex.color = vcol2, vertex.size = 18
)

## (F) Weak vs Strong connectivity on dg (same plot; text will note results)
save_igraph_pdf(
  dg, "Diagrams/2-4-1_dg-weak-strong.pdf", layout = lay_dg,
  edge.arrow.size = 0.6
)

## (G) Distances & diameter (highlight one diameter path in g)
# If g might be disconnected, work on its largest component
gc <- if (components(g)$no > 1) {
  induced_subgraph(g, which(components(g)$membership == which.max(components(g)$csize)))
} else g

fv <- farthest_vertices(gc, weights = NA)   # endpoints of a diameter
ends <- fv$vertices                          # length-2 vector
sp   <- shortest_paths(gc, ends[1], ends[2], weights = NA)$vpath[[1]]

on_path <- as.integer(sp)

# mark diameter vertices/edges
vcolD <- ifelse(V(gc) %in% on_path, "tomato", "grey80")
E(gc)$onD <- 0
El <- ends(gc, E(gc))
for (e in seq_along(E(gc))) {
  u <- as.integer(El[e,1]); v <- as.integer(El[e,2])
  for (i in seq_along(on_path)[-length(on_path)]) {
    if ((u == on_path[i] && v == on_path[i+1]) ||
        (v == on_path[i] && u == on_path[i+1])) {
      E(gc)$onD[e] <- 1
    }
  }
}
ewD <- ifelse(E(gc)$onD == 1, 4, 1.5)
ecD <- ifelse(E(gc)$onD == 1, "tomato", "grey60")

save_igraph_pdf(
  gc, "Diagrams/2-4-1_diameter.pdf",
  layout = layout_with_fr(gc),
  vertex.color = vcolD, edge.width = ewD, edge.color = ecD
)

## (H) Walk/Path/Cycle illustrations
# A cycle C6
C6 <- make_ring(6)
save_igraph_pdf(C6, "Diagrams/2-4-1_cycle.pdf",
                layout = layout_in_circle(C6), vertex.size = 16)

# A directed acyclic graph (small DAG)
DAG <- graph_from_edgelist(
  rbind(c("A","B"), c("A","C"), c("B","D"), c("C","D"), c("C","E")),
  directed = TRUE
)
save_igraph_pdf(DAG, "Diagrams/2-4-1_acyclic-dag.pdf",
                layout = layout_with_sugiyama(DAG)$layout,
                edge.arrow.size = 0.6, vertex.size = 18)
