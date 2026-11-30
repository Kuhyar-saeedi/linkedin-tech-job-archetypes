# =====================================================================
# 04_skill_network.R  -  Skill co-occurrence NETWORK + community detection
# Course project: SMBDM (Iezzi)
# Run: source("R/04_skill_network.R")     (needs outputs/text_clusters.rds from step 3)
#
# Idea: two skills are linked if they are asked together in the same ad more
# often than chance. We then ask
#   - which skills are the hubs (centrality)?
#   - which skills BRIDGE different areas (betweenness)?
#   - do the network communities agree with the text clusters of step 3?
#     (two independent views of the same job market -> a convergence check)
#
# Pipeline
#   1. co-occurrence counts, Jaccard similarity and lift for every skill pair
#   2. keep an edge if n >= NMIN postings, Jaccard >= JMIN and lift > 1
#      (+ sensitivity table: how do density/modularity change with JMIN?)
#   3. centrality: degree, strength, betweenness, eigenvector
#   4. communities: Louvain (modularity) -> compare with the 9 text clusters (ARI)
#   5. plot + save nodes/edges for the dashboard
# =====================================================================

proj <- "C:/Users/kuhya/Desktop/BIG DATA PROJECT"
setwd(proj)
dir.create("outputs", showWarnings = FALSE)

pkgs <- c("data.table", "dplyr", "igraph", "mclust")
new <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(new)) install.packages(new)
suppressPackageStartupMessages({ library(data.table); library(dplyr); library(igraph) })

sink("outputs/network_log.txt", split = TRUE)
set.seed(2026)

# ---- Settings ---------------------------------------------------------
NMIN <- 30      # an edge needs at least 30 postings with both skills
JMIN <- 0.10    # ... and Jaccard similarity >= 0.10 (see sensitivity table)

# ---- 1. Data ------------------------------------------------------------
obj <- readRDS("outputs/text_clusters.rds")
M   <- obj$skills; dict_df <- obj$dict; lab <- obj$labels; K <- obj$K
skills <- dict_df$skill[dict_df$group != "practice_soft" & dict_df$skill %in% colnames(M)]
Mt <- 1L * M[, skills, drop = FALSE]
N  <- nrow(Mt)
cat("Postings:", N, "| skills in the network:", length(skills), "\n")

co   <- crossprod(Mt)                     # co[a,b] = postings with both a and b
prev <- diag(co)                          # postings with skill a
ij   <- which(upper.tri(co), arr.ind = TRUE)
e <- data.frame(a = rownames(co)[ij[, 1]], b = colnames(co)[ij[, 2]], n = co[ij])
e$jaccard <- e$n / (prev[ij[, 1]] + prev[ij[, 2]] - e$n)
e$lift    <- e$n * N / (prev[ij[, 1]] * prev[ij[, 2]])   # observed / expected if independent
cat("Skill pairs:", nrow(e), "| pairs never seen together:", sum(e$n == 0), "\n")

vert <- data.frame(name = skills,
                   group = dict_df$group[match(skills, dict_df$skill)],
                   prevalence = round(prev / N, 4))

make_graph <- function(jmin, nmin = NMIN) {
  ee <- e[e$n >= nmin & e$jaccard >= jmin & e$lift > 1, ]
  ee$weight <- ee$jaccard
  g <- graph_from_data_frame(ee[, c("a", "b", "weight", "n", "lift")],
                             directed = FALSE, vertices = vert)
  delete_vertices(g, degree(g) == 0)       # drop isolated skills
}

# ---- 2. Sensitivity: the threshold is a modelling decision ---------------
sens <- do.call(rbind, lapply(c(0.03, 0.05, 0.08, 0.10, 0.15, 0.20), function(j) {
  g  <- make_graph(j)
  cm <- cluster_louvain(g, weights = E(g)$weight)
  data.frame(JMIN = j, nodes = vcount(g), edges = ecount(g),
             density = round(edge_density(g), 3), components = components(g)$no,
             communities = length(cm), modularity = round(modularity(cm), 3))
}))
cat("\nSensitivity to the Jaccard threshold:\n"); print(sens, row.names = FALSE)
cat("Low threshold = hairball (dense, low modularity); high = fragments into islands.\n")

g <- make_graph(JMIN)
cat("\nFinal network (JMIN =", JMIN, "): ", vcount(g), "nodes,", ecount(g), "edges, density",
    round(edge_density(g), 3), ", components", components(g)$no, "\n")

# ---- 3. Centrality -------------------------------------------------------
# Betweenness needs DISTANCES, so strong ties must be short: distance = 1 / weight.
V(g)$degree      <- degree(g)
V(g)$strength    <- strength(g, weights = E(g)$weight)
V(g)$betweenness <- betweenness(g, weights = 1 / E(g)$weight, normalized = TRUE)
V(g)$eigen       <- eigen_centrality(g, weights = E(g)$weight)$vector
cent <- data.frame(skill = V(g)$name, group = V(g)$group, prevalence = V(g)$prevalence,
                   degree = V(g)$degree, strength = round(V(g)$strength, 3),
                   betweenness = round(V(g)$betweenness, 3), eigen = round(V(g)$eigen, 3))
cat("\nTop 10 by degree (number of partners):\n")
print(head(cent[order(-cent$degree), c("skill", "group", "prevalence", "degree")], 10), row.names = FALSE)
cat("\nTop 10 by betweenness (BRIDGES between areas):\n")
print(head(cent[order(-cent$betweenness), c("skill", "group", "prevalence", "betweenness")], 10), row.names = FALSE)
cat("\nTop 10 by eigenvector centrality (connected to well-connected skills):\n")
print(head(cent[order(-cent$eigen), c("skill", "group", "prevalence", "eigen")], 10), row.names = FALSE)
cat("\nCorrelation of degree with prevalence (are hubs just popular skills?):",
    round(cor(cent$degree, cent$prevalence, method = "spearman"), 2), "(Spearman)\n")

# ---- 4. Communities and comparison with text clusters -------------------
cm <- cluster_louvain(g, weights = E(g)$weight)
V(g)$community <- membership(cm)
cat("\nLouvain communities:", length(cm), "| modularity:", round(modularity(cm), 3), "\n")
for (ci in seq_along(cm))
  cat("Community", ci, "(", length(cm[[ci]]), "skills ):", paste(cm[[ci]], collapse = ", "), "\n")

cat("\nAssortativity by dictionary group (do skills link within their own group?):",
    round(assortativity_nominal(g, as.integer(factor(V(g)$group))), 3), "\n")

# Where is each skill concentrated among the 9 text clusters?
share_in  <- sapply(seq_len(K), function(k) colMeans(Mt[lab == k, , drop = FALSE]))
lift_k    <- share_in / colMeans(Mt)                  # skills x clusters
dom       <- apply(lift_k, 1, which.max)              # cluster where skill is most over-represented
names(dom) <- skills
V(g)$text_cluster <- unname(dom[V(g)$name])
tab <- table(community = V(g)$community, text_cluster = V(g)$text_cluster)
cat("\nNetwork community (rows) vs text cluster where the skill is most over-represented (cols):\n")
print(tab)
cat("ARI(network community, dominant text cluster):",
    round(mclust::adjustedRandIndex(V(g)$community, V(g)$text_cluster), 3), "\n")
cat("(Different units - skills vs postings - so a moderate ARI is expected;\n",
    "the table is the real evidence: do the same skills show up together?)\n")

# ---- 5. Plot + save --------------------------------------------------------
sink()
lay <- layout_with_fr(g, weights = E(g)$weight)
pal <- c("#4E79A7", "#F28E2B", "#59A14F", "#E15759", "#B07AA1", "#76B7B2", "#EDC948", "#9C755F")
png("outputs/fig_skill_network.png", width = 1600, height = 1200, res = 150)
plot(g, layout = lay,
     vertex.size  = 4 + 30 * sqrt(V(g)$prevalence),
     vertex.color = pal[(V(g)$community - 1) %% length(pal) + 1],
     vertex.frame.color = NA, vertex.label.cex = 0.65, vertex.label.color = "black",
     vertex.label.dist = 0.4,
     edge.width = 0.5 + 8 * E(g)$weight, edge.color = adjustcolor("grey50", 0.35),
     main = "Skill co-occurrence network (size = prevalence, colour = community)")
dev.off()

fwrite(cbind(cent, community = V(g)$community, text_cluster = V(g)$text_cluster),
       "outputs/skill_network_nodes.csv")
fwrite(as_data_frame(g, what = "edges"), "outputs/skill_network_edges.csv")
fwrite(sens, "outputs/skill_network_sensitivity.csv")
saveRDS(g, "outputs/skill_network.rds")
cat("\nSaved in outputs/: network_log.txt, skill_network_nodes.csv, skill_network_edges.csv,\n",
    "skill_network_sensitivity.csv, skill_network.rds, fig_skill_network.png\n")

# ---- YOUR TURN (before reading the output) ---------------------------
#  (a) Which skill do you expect to have the highest DEGREE, and which the
#      highest BETWEENNESS? Why can they be different skills?
#  (b) Pairs with high Jaccard are often rare skills (e.g. TensorFlow-PyTorch).
#      Why does the edge filter also ask for lift > 1 and n >= 30?
#  (c) If the communities and the 9 text clusters agree, what does that tell us?
#      If they disagree, which one would you trust and why?
