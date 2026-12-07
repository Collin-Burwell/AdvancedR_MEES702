install.packages(c(
  "tidyverse",   # Data wrangling and ggplot2
  "igraph",      # Core network analysis engine
  "tidygraph",   # Tidyverse-friendly wrapper for igraph
  "ggraph",      # ggplot2-style static network visualization
  "visNetwork",  # Interactive HTML/JavaScript network graphs
  "lmtest",      # Granger causality testing (grangertest)
  "network",     # Network object class required by statnet/ergm
  "ergm",        # Exponential Random Graph Models
  "snowboot"     # Vertex and patchwork bootstrap for network inference
))

library(dplyr)
library(readr)
library(igraph)
library(tidygraph)
library(ggraph)
library(visNetwork)

# Chesapeake Bay food web data.
# `group.type` codes the trophic category of each node (1-5); `stock` is the biomass.
nodes <- read_csv("C:/Users/jared/Downloads/Ches_Bay_nodes.csv", show_col_types = FALSE) |>
  mutate(
    group.type = factor(group.type,
                        levels = 1:5,
                        labels = c("Primary Producers & Detritus", "Primary Consumers",
                                   "Secondary Consumers", "Tertiary Consumers", "Apex Predator"))
  )

edges <- read_csv("C:/Users/jared/Downloads/Ches_Bay_edges.csv", show_col_types = FALSE) |>
  distinct(from, to, .keep_all = TRUE)

fw_graph <- tbl_graph(nodes = nodes, edges = edges, directed = TRUE)

fw_graph |> activate(nodes) |> as_tibble() |> arrange(desc(stock))



##Manual layout

row_layout <- fw_graph |>
  activate(nodes) |>
  as_tibble() |>
  mutate(y = as.integer(group.type)) |>  # row number = the numeric code behind group.type
  group_by(y) |>
  mutate(x = row_number() - (n() + 1) / 2) |>  # spread nodes within a row around x = 0
  ungroup() |>
  transmute(x, y)

ggraph(fw_graph, layout = "manual", x = row_layout$x, y = row_layout$y) + 
  ggraph::geom_node_point(aes(color = group.type, size = log10(stock+10))) +
  ggraph::geom_edge_diagonal(color = "gray30", alpha = 0.5, arrow = arrow(length = unit(2, "mm"))) +
  geom_node_text(aes(label = group), repel = TRUE, size = 3)
  
#Repel keeps overlap from happening

#geom_node_text(aes(label = group), repel = TRUE, size = 3) ##Repel reduces label overlay

#Try it yourself: Swap the manual row layout for layout = "circle", "kk", "fr", or "sugiyama", and/or recolor nodes with a different palette (e.g., scale_color_brewer(palette = "Set1")). Does the bottom-up, trophic structure become harder or easier to see?


row_layout <- fw_graph |>
  activate(nodes) |>
  as_tibble() |>
  mutate(y = as.integer(group.type)) |>  # row number = the numeric code behind group.type
  group_by(y) |>
  mutate(x = row_number() - (n() + 1) / 2) |>  # spread nodes within a row around x = 0
  ungroup() |>
  transmute(x, y)

ggraph(fw_graph, layout = "circle") + 
  ggraph::geom_node_point(aes(color = group.type, size = log10(stock+10))) +
  ggraph::geom_edge_diagonal(color = "gray30", alpha = 0.5, arrow = arrow(length = unit(2, "mm")))

ggraph(fw_graph, layout = "kk") + 
  ggraph::geom_node_point(aes(color = group.type, size = log10(stock+10))) +
  ggraph::geom_edge_diagonal(color = "gray30", alpha = 0.5, arrow = arrow(length = unit(2, "mm")))

ggraph(fw_graph, layout = "sugiyama") + 
  ggraph::geom_node_point(aes(color = group.type, size = log10(stock+10))) +
  ggraph::geom_edge_diagonal(color = "gray30", alpha = 0.5, arrow = arrow(length = unit(2, "mm")))

ggraph(fw_graph, layout = "fr") + 
  ggraph::geom_node_point(aes(color = group.type, size = log10(stock+10))) +
  ggraph::geom_edge_diagonal(color = "gray30", alpha = 0.5, arrow = arrow(length = unit(2, "mm")))


#Build an interactive visNetwork version of the same graph. Use group.type to set both the node group (for automatic coloring via visGroups()) and the node level (for visHierarchicalLayout()), so the interactive layout also arranges nodes in rows by trophic group. Fill in the blank below:
  
  vis_nodes <- fw_graph |>
  as_tibble() |>
  mutate(
    label = group,
    level = as.integer(group.type),
    group = group.type,
    value = log10(stock + 10),
    title = paste0("<b>", label, "</b><br>Group: ", group, "<br>Stock: ", stock))
  
#b is bold, br is break, paste0 = character

visNetwork(vis_nodes, edges) |>
  visEdges(arrows = "to", color = list(opacity = 0.3)) |>
  visOptions(highlightNearest = TRUE, nodesIdSelection = TRUE) |>
  visGroups(groupname = "Primary Producers & Detritus", color = "darkgreen") |>
  visGroups(groupname = "Primary Consumers", color = "darkblue") |>
  visGroups(groupname = "Secondary Consumers", color = "orange") |>
  visGroups(groupname = "Tertiary Consumers", color = "red") |>
  visGroups(groupname = "Apex Predator", color = "darkred") |>
  visLegend() |>
  visHierarchicalLayout(direction = "DU")


##Exercise 2----

fw_stats <- fw_graph |>
  activate(nodes) |>
  mutate(
    in_degree     = centrality_degree(mode = "in"),
    out_degree    = centrality_degree(mode = "out"),
    total_degree  = centrality_degree(mode = "all"),
    betweenness   = centrality_betweenness(directed = TRUE, normalized = TRUE),
    closeness_in  = centrality_closeness(mode = "in"),
    closeness_out = centrality_closeness(mode = "out"),
    eigen         = centrality_eigen(directed = TRUE, scale = TRUE)
  ) |>
  as_tibble()

#2 compute summary stats 

G = as.igraph(fw_graph)

vcount(G)#Order, or num vertices

#size (num edges)

ecount(G)

#density

igraph::edge_density(G)

transitivity(G)


#3

fw_stats |> slice_max(in_degree, n = 5)##Select highest 5 in_degrees

fw_stats |> slice_max(betweenness, n = 5)

fw_graph <- tbl_graph(nodes = nodes, edges = edges, directed = TRUE)


ggraph(fw_graph, layout = "manual", x = row_layout$x, y = row_layout$y) + 
  ggraph::geom_node_point(aes(color = group.type, size = log10(stock+10))) +
  ggraph::geom_edge_diagonal(color = "gray30", alpha = 0.5, arrow = arrow(length = unit(2, "mm"))) +
  geom_node_text(aes(label = group), repel = TRUE, size = 3)