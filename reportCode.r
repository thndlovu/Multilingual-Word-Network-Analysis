#---
# title: "Quantifying the Intersection of Common Root Languages and the Influence on Modern Day Linguistics"
# author: "Adam Badry: 92262062"
# date: "2025-11-1"
# output: html_document
#---
options(repos = c(CRAN = "https://cloud.r-project.org"))


# Install igraph package (if not already installed)
if (!requireNamespace("igraph", quietly = TRUE)) {
    install.packages("igraph")
}
# Install SnowballC package (if not already installed)
if (!requireNamespace("SnowballC", quietly = TRUE)) {
    install.packages("SnowballC")
}

library(igraph)
library(SnowballC)

# Quantifying the Intersection of Common Root Languages and the Influence on Modern Day Linguistics

## Data Sources

# English Word Dictionary: https://github.com/lorenbrichter/Words/blob/master/
#
# French Word Dictionary: https://github.com/lorenbrichter/Words/blob/master/
#
# German Word Dictionary: https://github.com/lorenbrichter/Words/blob/master/
#
# Spanish Word Dictionary: https://github.com/lorenbrichter/Words/blob/master/
#
# Italian Word Dictionary: https://github.com/napolux/paroleitaliane

## Data Preprocessing

english_words <- as.character(readLines("data/en.txt"))
french_words <- as.character(readLines("data/fr.txt"))
german_words <- as.character(readLines("data/de.txt"))
spanish_words <- as.character(readLines("data/es.txt"))
italian_words <- as.character(readLines("data/it.txt"))


### Extracting root words


cat("Number of English Words found", length(english_words), "\n")
cat("Number of French Words found", length(french_words), "\n")
cat("Number of German Words found", length(german_words), "\n")
cat("Number of Spanish Words found", length(spanish_words), "\n")
cat("Number of Italian Words found", length(italian_words), "\n")

# Helper function to expand words with multiple roots
expand_word_roots <- function(words, roots) {
    df_list <- lapply(seq_along(words), function(i) {
        word <- words[i]
        root <- roots[[i]]
        # If root is a vector, create a row for each root
        data.frame(Word = word, Root = root, stringsAsFactors = FALSE)
    })
    do.call(rbind, df_list)
}

# Use wordStem and expand for each language
english_roots_list <- wordStem(english_words, language = "en")
english_data <- expand_word_roots(english_words, english_roots_list)
english_data$Language <- "English"

french_roots_list <- wordStem(french_words, language = "fr")
french_data <- expand_word_roots(french_words, french_roots_list)
french_data$Language <- "French"

german_roots_list <- wordStem(german_words, language = "de")
german_data <- expand_word_roots(german_words, german_roots_list)
german_data$Language <- "German"

spanish_roots_list <- wordStem(spanish_words, language = "es")
spanish_data <- expand_word_roots(spanish_words, spanish_roots_list)
spanish_data$Language <- "Spanish"

italian_roots_list <- wordStem(italian_words, language = "it")
italian_data <- expand_word_roots(italian_words, italian_roots_list)
italian_data$Language <- "Italian"

# Write English roots to a CSV file
write.csv(english_roots_list, "outputs/english_roots.csv", row.names = FALSE, quote = FALSE)

# Write French roots to a CSV file
write.csv(french_roots_list, "outputs/french_roots.csv", row.names = FALSE, quote = FALSE)

# Write German roots to a CSV file
write.csv(german_roots_list, "outputs/german_roots.csv", row.names = FALSE, quote = FALSE)

# Write Spanish roots to a CSV file
write.csv(spanish_roots_list, "outputs/spanish_roots.csv", row.names = FALSE, quote = FALSE)

# Write Italian roots to a CSV file
write.csv(italian_roots_list, "outputs/italian_roots.csv", row.names = FALSE, quote = FALSE)


# Create data frames, edges, and graphs for each language

# English
english_edges <- merge(english_data, english_data, by = "Root")
english_edges <- english_edges[english_edges$Word.x != english_edges$Word.y, ] # Remove self-loops
english_graph <- graph_from_data_frame(english_edges[, c("Word.x", "Word.y")], directed = FALSE)
# Plots arent really possible with graphs this large
# plot(english_graph, vertex.size = 2, vertex.label.cex = 0.7)

# French
french_edges <- merge(french_data, french_data, by = "Root")
french_edges <- french_edges[french_edges$Word.x != french_edges$Word.y, ] # Remove self-loops
french_graph <- graph_from_data_frame(french_edges[, c("Word.x", "Word.y")], directed = FALSE)

# German
german_edges <- merge(german_data, german_data, by = "Root")
german_edges <- german_edges[german_edges$Word.x != german_edges$Word.y, ] # Remove self-loops
german_graph <- graph_from_data_frame(german_edges[, c("Word.x", "Word.y")], directed = FALSE)

# Spanish
spanish_edges <- merge(spanish_data, spanish_data, by = "Root")
spanish_edges <- spanish_edges[spanish_edges$Word.x != spanish_edges$Word.y, ] # Remove self-loops
spanish_graph <- graph_from_data_frame(spanish_edges[, c("Word.x", "Word.y")], directed = FALSE)

# Italian
italian_edges <- merge(italian_data, italian_data, by = "Root")
italian_edges <- italian_edges[italian_edges$Word.x != italian_edges$Word.y, ] # Remove self-loops
italian_graph <- graph_from_data_frame(italian_edges[, c("Word.x", "Word.y")], directed = FALSE)


### Extracting Prefixes and Suffixes
## Function to extract all affixes for a word with multiple roots and remove roots and everything in between
# extract_all_affixes <- function(word, roots) {
#  affixes <- lapply(roots, function(root) {
#    root_start <- regexpr(root, word)[1]
#    if (root_start == -1) {
#      return(list(prefix = NA, suffix = NA))
#    }
#    prefix <- substr(word, 1, root_start - 1)
#    suffix <- substr(word, root_start + nchar(root), nchar(word))
#    return(list(prefix = prefix, suffix = suffix))
#  })
#
#  # Remove all roots and everything in between
#  positions <- unlist(lapply(roots, function(root) regexpr(root, word)[1]))
#  valid <- positions != -1
#  if (!any(valid)) {
#    removed <- word
#  } else {
#    root_starts <- positions[valid]
#    root_ends <- root_starts + nchar(roots[valid]) - 1
#    prefix <- if (min(root_starts) > 1) substr(word, 1, min(root_starts) - 1) else ""
#    suffix <- if (max(root_ends) < nchar(word)) substr(word, max(root_ends) + 1, nchar(word)) else ""
#    removed <- paste0(prefix, suffix)
#  }
#
#  return(list(affixes = affixes, removed = removed))
# }
#
## Does not currently work, takes too much memory lol
## Calculate affixes once per word per language and use for both graph attributes and summary statistics
# english_affixes <- lapply(seq_along(english_words), function(i) extract_all_affixes(english_words[i], english_roots_list[[i]]))
# french_affixes  <- lapply(seq_along(french_words),  function(i) extract_all_affixes(french_words[i],  french_roots_list[[i]]))
# german_affixes  <- lapply(seq_along(german_words),  function(i) extract_all_affixes(german_words[i],  german_roots_list[[i]]))
# spanish_affixes <- lapply(seq_along(spanish_words), function(i) extract_all_affixes(spanish_words[i], spanish_roots_list[[i]]))
# italian_affixes <- lapply(seq_along(italian_words), function(i) extract_all_affixes(italian_words[i], italian_roots_list[[i]]))

# add_affixes_to_graph_from_list <- function(graph, words, affix_list) {
#  present <- V(graph)$name
#  for (i in seq_along(words)) {
#    if (words[i] %in% present) {
#      V(graph)[words[i]]$affixes <- affix_list[[i]]$affixes
#      V(graph)[words[i]]$removed <- affix_list[[i]]$removed
#    } else {
#      # Optional: print missing words for debugging
#      # cat("Word not in graph:", words[i], "\n")
#    }
#  }
#  return(graph)
# }
#
# english_graph <- add_affixes_to_graph_from_list(english_graph, english_words, english_affixes)
# french_graph  <- add_affixes_to_graph_from_list(french_graph,  french_words,  french_affixes)
# german_graph  <- add_affixes_to_graph_from_list(german_graph,  german_words,  german_affixes)
# spanish_graph <- add_affixes_to_graph_from_list(spanish_graph, spanish_words, spanish_affixes)
# italian_graph <- add_affixes_to_graph_from_list(italian_graph, italian_words, italian_affixes)

# Print out the count of prefixes and suffixes for each language's affix list
# cat("English prefix count:", sum(!is.na(sapply(english_affixes, function(x) x["prefix"]))), "\n")
# cat("English suffix count:", sum(!is.na(sapply(english_affixes, function(x) x["suffix"]))), "\n")
#
# cat("French prefix count:", sum(!is.na(sapply(french_affixes, function(x) x["prefix"]))), "\n")
# cat("French suffix count:", sum(!is.na(sapply(french_affixes, function(x) x["suffix"]))), "\n")
#
# cat("German prefix count:", sum(!is.na(sapply(german_affixes, function(x) x["prefix"]))), "\n")
# cat("German suffix count:", sum(!is.na(sapply(german_affixes, function(x) x["suffix"]))), "\n")
#
# cat("Spanish prefix count:", sum(!is.na(sapply(spanish_affixes, function(x) x["prefix"]))), "\n")
# cat("Spanish suffix count:", sum(!is.na(sapply(spanish_affixes, function(x) x["suffix"]))), "\n")
#
# cat("Italian prefix count:", sum(!is.na(sapply(italian_affixes, function(x) x["prefix"]))), "\n")
# cat("Italian suffix count:", sum(!is.na(sapply(italian_affixes, function(x) x["suffix"]))), "\n")

### Consolidate Data

english_roots_list <- unique(english_roots_list)
french_roots_list <- unique(french_roots_list)
german_roots_list <- unique(german_roots_list)
spanish_roots_list <- unique(spanish_roots_list)
italian_roots_list <- unique(italian_roots_list)

cat("Number of Unique English Roots found", length(english_roots_list), "\n")
cat("Number of Unique French Roots found", length(french_roots_list), "\n")
cat("Number of Unique German Roots found", length(german_roots_list), "\n")
cat("Number of Unique Spanish Roots found", length(spanish_roots_list), "\n")
cat("Number of Unique Italian Roots found", length(italian_roots_list), "\n")


## Bipartite Graphing
# Each edge connects a word (from any language) to its root
# roots are shared nodes

# Combine all words and roots into a single data frame

all_words <- rbind(
    english_data,
    french_data,
    german_data,
    spanish_data,
    italian_data
)

# Create edge list: each word connects to each of its roots
bipartite_edges <- data.frame(
    from = all_words$Word,
    to = all_words$Root
)

# Create an edge list: each word connects to its root

# Create a bipartite graph
bipartite_graph <- graph_from_data_frame(bipartite_edges, directed = FALSE)

# Set bipartite type: TRUE for roots, FALSE for words
roots_set <- unique(all_words$Root)
words_set <- unique(all_words$Word)
V(bipartite_graph)$type <- ifelse(V(bipartite_graph)$name %in% roots_set, TRUE, FALSE)

cat("Total Number of Nodes in bipartite graph: ", vcount(bipartite_graph))
cat("Total Number of edges in bipartite graph: ", ecount(bipartite_graph))

# Example: plot bipartite graph (roots and words)
# plots are far too large to be processed by R
# plot(bipartite_graph, vertex.color = V(bipartite_graph)$type + 1, vertex.size = 3, vertex.label.cex = 0.5)

## Map Communities

# Find communities in the bipartite graph
# Project the bipartite graph onto the words (one-mode projection)
word_vertices <- V(bipartite_graph)[V(bipartite_graph)$type == FALSE] # FALSE = words
word_proj <- bipartite_projection(bipartite_graph, which = "false")

cat("Number of nodes in bipartite projection: ", vcount(word_proj))
cat("Number of edges in bipartite projection: ", ecount(word_proj))
# Run community detection (e.g., Louvain method) on the word projection
# betweenness does not work on this large a graph, takes far too long
word_communities <- cluster_louvain(word_proj)

# Print community summary
cat("Number of communities:", length(word_communities), "\n")
cat("Average size of communities:", mean(sizes(word_communities)), "\n")
mod_val <- modularity(word_communities)
cat("Modularity of the communities:", mod_val, "\n")
# cat("Top 10 communities: ", head(word_communities, 10))
# Optionally, plot the communities
# plot(word_proj, vertex.color = membership(word_communities), vertex.size = 3, vertex.label = NA)

## Calculating Measures of centrality

total_eigen_centrality <- eigen_centrality(bipartite_graph)$vector
total_eigen_centrality <- sort(total_eigen_centrality, decreasing = TRUE)

community_sizes <- sizes(word_communities)

sorted_ids <- order(community_sizes, decreasing = TRUE)
sorted_sizes <- sort(community_sizes[sorted_ids], decreasing = TRUE)

membership <- membership(word_communities)
sorted_sizes <- sort(sizes(word_communities), decreasing = TRUE)
sorted_community_ids <- as.numeric(names(sorted_sizes))

community_map <- setNames(seq_along(sorted_community_ids), sorted_community_ids)
all_words$community_id <- community_map[as.character(membership[all_words$Word])]

# Print sorted community sizes
print(head(sorted_sizes, 10))

clustering_coeff <- transitivity(word_proj, type = "average")
cat("Clustering coefficient of the one mode projection graph:", clustering_coeff, "\n")

# Plot the top 10 communities by size
top10_ids <- as.numeric(names(head(sorted_sizes, 10)))
print(top10_ids)
for (cid in top10_ids) {
    nodes_in_comm <- names(membership(word_communities))[membership(word_communities) == cid]
    subg <- induced_subgraph(word_proj, vids = nodes_in_comm)
    png(filename = paste0("outputs/community_", cid, ".png"), width = 1200, height = 900)
    plot(subg,
        main = paste("Community", cid),
        vertex.size = 3,
        vertex.label = V(subg)$name,
        layout = layout_with_fr(subg)
    )
    dev.off()
}
extract_words_in_communities <- function(cid) {
    nodes_in_comm <- names(membership(word_communities))[membership(word_communities) == 1]
    return(head(nodes_in_comm, 100))
}

extract_root_nests <- function(cid) {
    nodes_in_comm <- names(membership(word_communities))[membership(word_communities) == cid]
    roots_in_comm <- all_words$Root[all_words$Word %in% nodes_in_comm]
    root_counts <- sort(table(roots_in_comm), decreasing = TRUE)
    return(root_counts)
}

get_community_betweenness <- function(cid) {
    nodes_in_comm <- names(membership(word_communities))[membership(word_communities) == cid]
    subg <- induced_subgraph(word_proj, vids = nodes_in_comm)
    bet <- betweenness(subg)
    return(bet)
}

get_highest_betweenness <- function(cid) {
    bet <- get_community_betweenness(cid)
    max_node <- names(bet)[which.max(bet)]
    max_value <- max(bet)
    return(list(node = max_node, value = max_value))
}

get_language_counts_in_community <- function(cid) {
    nodes_in_comm <- names(membership(word_communities))[membership(word_communities) == cid]
    # Get all rows in all_words for these nodes
    words_in_comm <- all_words[all_words$Word %in% nodes_in_comm, ]
    # Count occurrences per language
    lang_counts <- table(words_in_comm$Language)
    return(lang_counts)
}

for (cid in top10_ids) {
    if (cid != 1) {
        result_roots <- extract_root_nests(cid)
        cat("Extracted Root Nests from community: ", cid, "\n")
        for (root in names(result_roots)) {
            cat('"', root, '"(', result_roots[[root]], " Words), ", sep = "")
        }
        result_betweenness <- get_highest_betweenness(cid)
        cat("Highest betweenness node: ", result_betweenness$node, " Value: ", result_betweenness$value, "\n")
    }
}

for (cid in top10_ids) {
    cat("Community", cid, "language counts:\n")
    lang_count <- get_language_counts_in_community(cid)
    for (lang in names(lang_count)) {
      cat(lang,":",lang_count[[lang]], "\n")
    }
}
