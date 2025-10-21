#Load libraries
#list.files()
library(igraph)
library(rnaturalearth)
library(dplyr)



#Load all csv and assign variable names
collaboration_matrix <- read.csv("20251016_213612_collaboration_matrix.csv", row.names = 1)
artist_info <- read.csv("20251016_213612_artist_info.csv")
market_info <- read.csv("20251016_213612_market_counts.csv")

#Convert dataframe to an adjacency matrix
collaboration_matrix <- as.matrix(collaboration_matrix)

#Create network
g <- graph_from_adjacency_matrix(collaboration_matrix, weighted=TRUE, mode='undirected')


#Assign the nodes of the igraph object with the attributes from the artist_info file
V(g)$name <- artist_info$name
V(g)$followers <- artist_info$followers
V(g)$popularity <- artist_info$popularity
V(g)$genres <- artist_info$genres

# Clean and split genre strings
V(g)$genres_list <- strsplit(tolower(V(g)$genres), ",\\s*")

# Handle missing values (replace NA or "NA" with empty)
V(g)$genres_list <- lapply(V(g)$genres_list, function(x) {
  if (length(x) == 1 && (is.na(x) || x == "na" || x == "")) return(character(0))
  return(x)
})

#Identify and remove any isoate nodes from igraph object
isolated_nodes <- which(degree(g) == 0)
g <- delete_vertices(g, isolated_nodes)


#####Compute distance measures
#diameter
diameter(g)
#average path length of the network
average.path.length(g, directed=TRUE)
#eccentricity
which.max(eccentricity(g, mode=c('all')))
#radius
radius(g, mode=c('all'))
#Which nodes are the furthest apart
farthest_vertices(g)


#Compute influence measures
#get graph density
edge_density(g)
#Which node has the highest degree
which.max(degree(g, mode=c('all')))
#Calculate the degree centrality of each node
deg_cen <- degree(g, mode=c('all'))/(2*(gorder(g)-1))
deg_cen
drake <- degree(g, v='Drake', mode = c('all'))
drake
head(sort(deg_cen, decreasing = TRUE))
#Calculate the betweenness of each node
bet_cen <- betweenness(g, directed = TRUE, normalized=TRUE)
bet_cen
which.max(betweenness(g, directed = TRUE, normalized = TRUE))
head(sort(bet_cen, decreasing = TRUE))
#Show a histogram of node betweenness
install.packages('ggplot2')
library(ggplot2)
hist(bet_cen, breaks = 3)

#Calculate the closeness of the nodes
library(igraph)
close_cen <- closeness(g, normalized=TRUE)
close_cen
which.max(closeness(g, normalized = TRUE))
head(sort(close_cen, decreasing = TRUE))

#Identify the vertex with the highest prestige
eig_cen <- eigen_centrality(g)$vector
eig_cen
which.max(eig_cen)
head(sort(eig_cen, decreasing = TRUE))

#Create a plot with node size determined by betweenness score
g <- set_vertex_attr(g, 'betweenness', value = bet_cen)
V(g)$color <- ifelse(V(g)$betweenness > 0.5, 'orange', 'dodgerblue')
plot(g, edge.color = 'black', vertex.size = 50*bet_cen+30, edge.arrow.size = 0.5, layout = layout_nicely(g))

edge_type <- sapply(E(g), function(e_idx) {
  nodes <- ends(g, e_idx)             # Get the two nodes of the edge
  n1 <- nodes[1]; n2 <- nodes[2]
  genres1 <- V(g)$genres_list[[which(V(g)$name == n1)]]
  genres2 <- V(g)$genres_list[[which(V(g)$name == n2)]]
  
  # If either node has NA genres, edge type = NA
  if(all(is.na(genres1)) | all(is.na(genres2))) return(NA)
  
  # Check for shared genres
  if(length(intersect(genres1, genres2)) > 0) {
    return("same")  # Nodes share at least one genre
  } else {
    return("cross") # Nodes do not share any genre
  }
})
E(g)$edgetype <- edge_type

#Count nodes and edges 
N <- gorder(g)                          # Total nodes
M <- gsize(g)                            # Total edges
M_same <- sum(E(g)$edgetype == "same", na.rm = TRUE)
M_cross <- sum(E(g)$edgetype == "cross", na.rm = TRUE)
connectance <- M / (N*(N-1))            # Density
connectance

#Dyadicity
# Dyadicity per genre
all_genres <- unique(unlist(V(g)$genres_list))
all_genres <- all_genres[!is.na(all_genres)]

dyadicity <- sapply(all_genres, function(g_name) {
  # Nodes in this genre
  nodes_in_genre <- which(sapply(V(g)$genres_list, function(x) g_name %in% x))
  n_genre <- length(nodes_in_genre)
  if(n_genre < 2) return(NA)  # skip if not enough nodes
  
  # Edges connecting only nodes of this genre
  edges_in_genre <- sum(sapply(E(g), function(e_idx) {
    nodes <- ends(g, e_idx)
    idx1 <- which(V(g)$name == nodes[1])
    idx2 <- which(V(g)$name == nodes[2])
    idx1 %in% nodes_in_genre & idx2 %in% nodes_in_genre
  }), na.rm = TRUE)
  
  # Dyadicity formula
  return(edges_in_genre / (n_genre * (n_genre-1) * connectance))
})
dyadicity


# Count all cross-genre edges
edges_cross <- sum(E(g)$edgetype == "cross", na.rm = TRUE)

# Expected number of cross-genre edges under random mixing
N_total <- gorder(g)
N_nodes_with_genres <- sum(sapply(V(g)$genres_list, length) > 0)
heterophilicity <- edges_cross / (N_nodes_with_genres * (N_nodes_with_genres - 1) * connectance)
heterophilicity

length(V(g))
gsize(g)

#Transitivity, cliques and community detection
#Show the number of triangles in the graph
V(g)
count_triangles(g)
matrix(triangles(g), nrow = 3)


#Calculate the average clustering coefficient for the network
transitivity(g, type = 'average')

#Calculate the transitivity of the network
transitivity(g)

#Identify any cliques of at least three members
cliques(g, min=3)

#Identify the largest cliques in the network
largest_cliques(g)

#What is the size of the largest clique
clique_num(g)

#Determine all maximal cliques in the network and assign to object "clq"
clq <- max_cliques(g)

#Calculate the size of each maximal clique
table(unlist(lapply(clq, length)))

#Assign largest cliques output to object 'lc'
lc <- largest_cliques(g)

#Perform fast_greedy community detection on network graph
fg <- fastgreedy.community(g)

#Determine the sizes of each community
sizes(fg)

#Determine which individuals belong to which community
membership(fg)

#Plot the community structure of the network
plot(fg, g)

#Perform edge-betweeness community detection on network graph
eb = cluster_edge_betweenness(g)

#Determine sizes of each community
sizes(eb)
membership(eb)

#Plot the community networks determined by fast-greedy and edge-betweeness methods side-by-side
dev.off()
par(mfrow=c(1, 2), mar=c(1,1,2,1))
plot(fg, g)
plot(eb, g)

#World data
world <- ne_countries(scale = 'medium', returnclass = 'sf')


world_data <- left_join(world, market_info, by = c('iso_a2' = 'market'))

#Set the uppebound and the lower bound colours
#Provide labels for the map heading and legend
install.packages('ggplot2')
library(ggplot2)
ggplot(data = world_data) + 
  geom_sf(aes(fill = frequency)) +
  #
  scale_fill_gradient(low = 'blue', high = 'red')#Lower and upperbound colours
theme_minimal() +
  labs(title = "Playlist market reach", fill = "frequency")#Map heading and legend

install.packages('ggraph')
library(ggraph)
set.seed(123)
#figure 1
ggraph(g, layout = "fr") +
  geom_edge_link(aes(alpha = weight), colour = "grey70") +
  geom_node_point(aes(size = betweenness(g), colour = degree(g))) +
  scale_colour_gradient(low = "lightblue", high = "darkred") +
  theme_void() +
  ggtitle("Figure 1: Spotify Collaboration Network by Centrality")+
  theme(plot.title = element_text(size = 7)) 

#Figure 2
library(RColorBrewer)
n_genres <- length(unique(unlist(V(g)$genres_list)))
genre_colors <- colorRampPalette(brewer.pal(11, "RdGy"))(n_genres)
ggraph(g, layout = "fr") +
  geom_edge_link(aes(colour = edgetype), alpha = 0.6) +
  geom_node_point(aes(fill = sapply(V(g)$genres_list, `[`, 1)),
                  shape = 21, size = 2, colour = "black") +
  scale_fill_manual(values = genre_colors) +
  theme_void() +
  ggtitle("Figure 2: Homophily and Cross-Genre Collaboration")+
  theme(plot.title = element_text(size = 7)) 




#Figure 3
ggraph(g, layout = "fr") +
  geom_edge_link(alpha = 0.5, colour = "grey70") +
  geom_node_point(aes(colour = factor(membership(fg))), size = 5) +
  theme_void() +
  scale_color_brewer(palette = "RdGy") +
  ggtitle("Figure 3: Community Structure of the Collaboration Network using Fast Greedy")
#Figure 4
ggraph(g, layout = "fr") +
  geom_edge_link(alpha = 0.5, colour = "grey70") +
  geom_node_point(aes(colour = factor(membership(eb))), size = 5) +
  theme_void() + 
  scale_color_brewer(palette = "RdGy") +
  ggtitle("Figure 4: Community Structure of the Collaboration Network using Edge Betweeness")
