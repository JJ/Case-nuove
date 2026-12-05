# Modularity of the marriage network against a degree-preserving null model.
#
# For each 75-year window (shifted every 5 years, as in the paper) this script
#   1. builds the binary family-level marriage network (main connected component),
#   2. finds the best Leiden partition under the *modularity* objective
#      (cluster_leiden defaults to CPM, which yields singleton partitions),
#   3. repeats the same search on NULL_REPLICATES degree-preserving rewirings
#      (configuration model via edge swaps), giving a null distribution of Q,
#   4. runs Girvan-Newman (edge betweenness) as an independent cross-check.
#
# Run from the repository root:
#   Rscript script/modularity-null-model.R
# Output: data/modularity-null-model.csv (read by main.Rtex)

suppressMessages({
  library(igraph)
  library(dplyr)
})

set.seed(20260512)

DEPTH_IN_YEARS  <- 75
NULL_REPLICATES <- 50
LEIDEN_RUNS     <- 5   # Leiden is stochastic: keep the best of several runs
window_sequence <- seq(from = 1400, to = 1575, by = 5)

noble_marriages <- read.csv("data/noble-marriages-year.csv", stringsAsFactors = FALSE)

best_leiden_q <- function(g, runs = LEIDEN_RUNS) {
  max(replicate(runs, {
    cl <- cluster_leiden(g, objective_function = "modularity", n_iterations = -1)
    modularity(g, membership(cl))
  }))
}

results <- data.frame()

for (y in window_sequence) {
  marriages_window <- noble_marriages %>%
    filter(year <= y + DEPTH_IN_YEARS & year >= y)

  marriage_graph <- graph_from_data_frame(
    marriages_window,
    directed = FALSE,
    vertices = unique(c(marriages_window$husband_familyname_std,
                        marriages_window$wife_familyname_std))
  )
  E(marriage_graph)$weight <- 1
  marriage_graph <- simplify(marriage_graph, edge.attr.comb = "sum")

  # Same main-component selection as in main.Rtex
  component <- components(marriage_graph)$membership
  marriage_graph_main <- subgraph(marriage_graph, V(marriage_graph)$name[component == 1])

  # Binary graph: the null model preserves the number of partner families
  binary_graph <- delete_edge_attr(marriage_graph_main, "weight")

  q_observed <- best_leiden_q(binary_graph)
  q_null <- replicate(NULL_REPLICATES, {
    rewired <- rewire(binary_graph, keeping_degseq(niter = 10 * ecount(binary_graph)))
    best_leiden_q(rewired)
  })

  girvan_newman <- cluster_edge_betweenness(binary_graph)

  results <- rbind(results, data.frame(
    year              = y + DEPTH_IN_YEARS,
    families          = vcount(binary_graph),
    q_observed        = q_observed,
    q_null_mean       = mean(q_null),
    q_null_low        = unname(quantile(q_null, 0.025)),
    q_null_high       = unname(quantile(q_null, 0.975)),
    z_score           = (q_observed - mean(q_null)) / sd(q_null),
    gn_q              = modularity(binary_graph, membership(girvan_newman)),
    gn_largest_share  = max(table(membership(girvan_newman))) / vcount(binary_graph)
  ))
}

write.csv(results, "data/modularity-null-model.csv", row.names = FALSE)
print(results, digits = 3)
cat("Windows with observed Q above the 97.5% null quantile:",
    sum(results$q_observed > results$q_null_high), "of", nrow(results), "\n")
