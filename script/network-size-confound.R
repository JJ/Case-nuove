# Can the mid-sixteenth-century reversals be attributed to the shrinking number of families?
#
# Figure casenuove.cohesiveness.setup shows that the number of families in the marriage network
# peaks in the window ending in 1555 and declines afterwards (170 -> ~155). The extra-faction
# ASPL gap and the closeness gap (grandi curti - longhi) reverse at roughly the same time.
# This script checks to what extent those reversals are a by-product of the shrinking pool of
# families available for marriage, rather than a change in the position of the factions.
#
# Series (computed exactly as in main.Rtex: 75-year windows every 5 years, labelled by their
# last year, binary distances, main component):
#   extra_aspl: ASPL(grandi curti -> rest) - ASPL(longhi -> rest)        (chunk casenuove.aspl.reversal)
#   intra_aspl: ASPL(within grandi curti) - ASPL(within longhi)
#   closeness:  mean closeness(grandi curti) - mean closeness(longhi)    (chunk casenuove.closeness.reversal)
# Statistic, as in the paper: reversal = mean(gap from split on) - mean(gap before split).
# Null, as in the paper: faction labels shuffled among the 40 faction families, keeping 16 / 24,
# same shuffle in every window (so null series overlap exactly like the observed ones).
#
# Checks:
#   A. Descriptive: number of families, marriages, edges, density, global ASPL per window, and
#      correlation of each gap with the number of families (p-value from the label-shuffle null,
#      which is valid despite the overlap of windows).
#   B. Who leaves? Families present in the peak-size window and absent from the last window
#      (none of the 40 faction families). Share of the ties of each faction that went to them
#      before the split. If the grandi curti depended more on them, losing them would push the
#      grandi curti away from the rest mechanically.
#   C. Constant pool: every window restricted to the families still present in the last window
#      (departing families removed from all windows). If the reversal survives, it is not due
#      to the families that disappeared.
#   D. Equal size: in each window, non-faction families randomly removed until every window has
#      the same number of families (the minimum over windows); repeated DOWNSAMPLES times.
#      If the reversal survives with constant size, size is not the driver.
#   E. Size as covariate: gap ~ after_split + number_of_families over windows; coefficient of
#      after_split against the label-shuffle null fitted the same way.
#   F. Relative gaps: ASPL gaps divided by the global ASPL of the window (scale-free version).
#
# Run from the repository root:
#   Rscript script/network-size-confound.R [replicates] [downsamples] [output_dir]
# Defaults are for a quick first look: 200 label-shuffle replicates, 20 downsamplings, output to data/.
# Final run: Rscript script/network-size-confound.R 1000 200
# No random seed on purpose: results should hold across runs.

library(dplyr)
library(tidyr)
library(igraph)
library(ggplot2)

args <- commandArgs(trailingOnly = TRUE)
REPLICATES <- if (length(args) >= 1) as.integer(args[1]) else 200
DOWNSAMPLES <- if (length(args) >= 2) as.integer(args[2]) else 20
DOWNSAMPLE_REPLICATES <- min(REPLICATES, 200)   # label shuffles per downsampled network set
OUTPUT_DIR <- if (length(args) >= 3) args[3] else "data"
dir.create(OUTPUT_DIR, showWarnings = FALSE, recursive = TRUE)

DEPTH_IN_YEARS <- 75
window_sequence <- seq(from = 1400, to = 1575, by = 5)
window_years <- window_sequence + DEPTH_IN_YEARS
GAP_SERIES <- c("extra_aspl", "intra_aspl", "closeness")

# ---- Data and factions, as in main.Rtex ---------------------------------------------
marriages <- read.csv("data/noble-marriages-year.csv", stringsAsFactors = FALSE)
family_labels <- read.csv("data/family-labels-accession.csv", stringsAsFactors = FALSE)
family_labels[family_labels$Group == "Lunghi", ]$Group <- "Longhi"
longhi <- family_labels[family_labels$Group == "Longhi", ]$Family
ducali <- family_labels[family_labels$Ducale == 1, ]$Family
grandi_curti <- ducali[!(ducali %in% c("Steno", "Ponte", "Cicogna"))]
faction_families <- c(grandi_curti, longhi)

marriages_in_window <- lapply(window_sequence, function(first_year)
  marriages %>% filter(year >= first_year & year <= first_year + DEPTH_IN_YEARS))

# Weighted, simplified graph of a set of marriages, as in main.Rtex
build_graph <- function(window_marriages) {
  window_graph <- graph_from_data_frame(window_marriages[, c("husband_familyname_std", "wife_familyname_std")],
                                        directed = FALSE,
                                        vertices = unique(c(window_marriages$husband_familyname_std,
                                                            window_marriages$wife_familyname_std)))
  E(window_graph)$weight <- 1
  simplify(window_graph, edge.attr.comb = "sum")
}

# Binary distance matrix of the main component (as in main.Rtex: component number 1)
main_component_distances <- function(window_graph) {
  main_component <- subgraph(window_graph,
                             V(window_graph)$name[components(window_graph)$membership == 1])
  distance_matrix <- distances(main_component, weights = rep(1, ecount(main_component)))
  attr(distance_matrix, "row_sums") <- rowSums(distance_matrix)   # reused by every shuffle
  distance_matrix
}

# The three gaps, plus the global ASPL (for relative gaps), for one window
window_gaps <- function(distance_matrix, grandi_curti_set, longhi_set) {
  families <- rownames(distance_matrix)
  number_of_families <- length(families)
  row_sums <- attr(distance_matrix, "row_sums")
  if (is.null(row_sums)) row_sums <- setNames(rowSums(distance_matrix), families)
  grandi_curti_present <- intersect(grandi_curti_set, families)
  longhi_present <- intersect(longhi_set, families)
  # mean(d[S, not S]) = (sum of the row sums of S - sum(d[S, S])) / (|S| (n - |S|)); exact, faster
  extra_mean <- function(present) {
    (sum(row_sums[present]) - sum(distance_matrix[present, present])) /
      (length(present) * (number_of_families - length(present)))
  }
  # normalized closeness as igraph computes it: (n - 1) / sum of distances to the others
  closeness_of <- function(present) mean((number_of_families - 1) / row_sums[present])
  c(extra_aspl = extra_mean(grandi_curti_present) - extra_mean(longhi_present),
    intra_aspl = mean(distance_matrix[grandi_curti_present, grandi_curti_present]) -
      mean(distance_matrix[longhi_present, longhi_present]),
    closeness = closeness_of(grandi_curti_present) - closeness_of(longhi_present))
}

gap_matrix <- function(distance_matrices, grandi_curti_set, longhi_set) {
  sapply(distance_matrices, window_gaps, grandi_curti_set, longhi_set)   # series x window
}

# Same shuffle in every window; returns series x window x replicate
label_shuffle_null <- function(distance_matrices, replicates) {
  number_of_grandi_curti <- length(grandi_curti)
  replicate(replicates, {
    shuffled_families <- sample(faction_families)
    gap_matrix(distance_matrices,
               shuffled_families[seq_len(number_of_grandi_curti)],
               shuffled_families[-seq_len(number_of_grandi_curti)])
  })
}

reversal <- function(gap, split_year) mean(gap[window_years >= split_year]) - mean(gap[window_years < split_year])

# ---- Full networks --------------------------------------------------------------------
message("Building ", length(window_sequence), " windows...")
window_graphs <- lapply(marriages_in_window, build_graph)
full_distances <- lapply(window_graphs, main_component_distances)
observed_gaps <- gap_matrix(full_distances, grandi_curti, longhi)

# Split years, same rule as in main.Rtex: first window of the final run in which the
# longhi are ahead (extra/intra ASPL gap > 0, closeness gap < 0)
final_run_start_year <- function(longhi_ahead) {
  longhi_ahead[is.na(longhi_ahead)] <- FALSE
  runs <- rle(longhi_ahead)
  if (!tail(runs$values, 1)) return(NA)
  window_years[length(longhi_ahead) - tail(runs$lengths, 1) + 1]
}
split_years <- c(extra_aspl = final_run_start_year(observed_gaps["extra_aspl", ] > 0),
                 intra_aspl = final_run_start_year(observed_gaps["intra_aspl", ] > 0),
                 closeness = final_run_start_year(observed_gaps["closeness", ] < 0))
# Direction of the hypothesis: grandi curti lose ground -> ASPL gaps grow, closeness gap falls
hypothesis_sign <- c(extra_aspl = 1, intra_aspl = 1, closeness = -1)
message("Split years: ", paste(names(split_years), split_years, sep = " = ", collapse = ", "))

network_size <- data.frame(
  year = window_years,
  number_of_families = sapply(window_graphs, vcount),
  families_in_main_component = sapply(full_distances, nrow),
  number_of_marriages = sapply(marriages_in_window, nrow),
  number_of_edges = sapply(window_graphs, ecount),
  density = sapply(window_graphs, edge_density),
  mean_degree = sapply(window_graphs, function(g) mean(degree(g))),
  global_aspl = sapply(full_distances, mean),
  t(observed_gaps))

# Reversal test on a set of distance matrices; one-sided p in the direction of the hypothesis
reversal_tests <- function(gaps, null_gaps, condition) {
  bind_rows(lapply(GAP_SERIES, function(series) {
    split_year <- split_years[[series]]
    observed_reversal <- reversal(gaps[series, ], split_year)
    null_reversal <- apply(null_gaps[series, , ], 2, reversal, split_year)
    data.frame(condition = condition, series = series, split = split_year,
               observed = observed_reversal,
               null_mean = mean(null_reversal), null_sd = sd(null_reversal),
               z = (observed_reversal - mean(null_reversal)) / sd(null_reversal),
               p_one_sided = mean(hypothesis_sign[[series]] * null_reversal >=
                                    hypothesis_sign[[series]] * observed_reversal))
  }))
}

message("Label-shuffle null on the full networks (", REPLICATES, " replicates)...")
full_null <- label_shuffle_null(full_distances, REPLICATES)
all_tests <- reversal_tests(observed_gaps, full_null, "full networks")

# ---- A. Correlation of each gap with the number of families -------------------------
size_correlations <- bind_rows(lapply(GAP_SERIES, function(series) {
  observed_correlation <- cor(observed_gaps[series, ], network_size$number_of_families)
  null_correlation <- apply(full_null[series, , ], 2, cor, network_size$number_of_families)
  data.frame(series = series, observed = observed_correlation,
             null_mean = mean(null_correlation),
             null_low = quantile(null_correlation, 0.025),
             null_high = quantile(null_correlation, 0.975),
             p_two_sided = mean(abs(null_correlation - mean(null_correlation)) >=
                                  abs(observed_correlation - mean(null_correlation))))
}))

# ---- B. Who leaves? -------------------------------------------------------------------
peak_window <- which.max(network_size$number_of_families)
departing_families <- setdiff(V(window_graphs[[peak_window]])$name,
                              V(window_graphs[[length(window_graphs)]])$name)
message(length(departing_families), " families in the ", window_years[peak_window],
        " window are absent from the last one; faction families among them: ",
        length(intersect(departing_families, faction_families)))

# Share of a set's marriages (edge weights) that went to departing families, per window
# Per family and window (label-independent, computed once): total marriages (strength) and
# marriages with departing families; shares of any set are then just ratios of sums
window_departing_ties <- lapply(window_graphs, function(window_graph) {
  adjacency <- as_adjacency_matrix(window_graph, attr = "weight", sparse = FALSE)
  departing_columns <- colnames(adjacency) %in% departing_families
  list(total = rowSums(adjacency),
       to_departing = rowSums(adjacency[, departing_columns, drop = FALSE]))
})
share_to_departing <- function(ties, family_set) {
  present <- intersect(family_set, names(ties$total))
  sum(ties$to_departing[present]) / sum(ties$total[present])
}
departing_share_gap <- function(grandi_curti_set, longhi_set) {
  sapply(window_departing_ties, function(ties)
    share_to_departing(ties, grandi_curti_set) - share_to_departing(ties, longhi_set))
}
departing_share <- data.frame(
  year = window_years,
  grandi_curti = sapply(window_departing_ties, share_to_departing, grandi_curti),
  longhi = sapply(window_departing_ties, share_to_departing, longhi))
departing_share$gap <- departing_share$grandi_curti - departing_share$longhi

before_extra_split <- window_years < split_years[["extra_aspl"]]
observed_departing_gap <- mean(departing_share$gap[before_extra_split])
null_departing_gap <- replicate(REPLICATES, {
  shuffled_families <- sample(faction_families)
  mean(departing_share_gap(shuffled_families[seq_along(grandi_curti)],
                           shuffled_families[-seq_along(grandi_curti)])[before_extra_split])
})
departing_test <- data.frame(
  departing_families = length(departing_families),
  observed_share_gap_before_split = observed_departing_gap,
  null_mean = mean(null_departing_gap), null_sd = sd(null_departing_gap),
  p_upper = mean(null_departing_gap >= observed_departing_gap))   # grandi curti more dependent?

# ---- C. Constant pool: departing families removed from every window ------------------
message("Constant pool...")
constant_pool_distances <- lapply(marriages_in_window, function(window_marriages) {
  kept_marriages <- window_marriages %>%
    filter(!(husband_familyname_std %in% departing_families) &
           !(wife_familyname_std %in% departing_families))
  main_component_distances(build_graph(kept_marriages))
})
constant_pool_gaps <- gap_matrix(constant_pool_distances, grandi_curti, longhi)
constant_pool_null <- label_shuffle_null(constant_pool_distances, REPLICATES)
all_tests <- bind_rows(all_tests,
                       reversal_tests(constant_pool_gaps, constant_pool_null, "constant pool"))

# ---- D. Equal size: random non-faction families removed down to the minimum size -----
target_size <- min(network_size$number_of_families)
message("Equal size (", target_size, " families per window), ", DOWNSAMPLES, " downsamplings...")
downsample_distances <- function() {
  lapply(seq_along(window_graphs), function(window_index) {
    families <- V(window_graphs[[window_index]])$name
    others <- setdiff(families, faction_families)
    to_remove <- length(families) - target_size
    removed <- if (to_remove > 0) others[sample.int(length(others), to_remove)] else character(0)
    kept_marriages <- marriages_in_window[[window_index]] %>%
      filter(!(husband_familyname_std %in% removed) & !(wife_familyname_std %in% removed))
    main_component_distances(build_graph(kept_marriages))
  })
}
equal_size_runs <- bind_rows(lapply(seq_len(DOWNSAMPLES), function(run) {
  if (run %% 5 == 0) message("  downsampling ", run, " of ", DOWNSAMPLES)
  downsampled_distances <- downsample_distances()
  downsampled_gaps <- gap_matrix(downsampled_distances, grandi_curti, longhi)
  downsampled_null <- label_shuffle_null(downsampled_distances, DOWNSAMPLE_REPLICATES)
  cbind(run = run, reversal_tests(downsampled_gaps, downsampled_null, "equal size"))
}))
equal_size_summary <- equal_size_runs %>%
  group_by(condition, series, split) %>%
  summarise(observed_low = quantile(observed, 0.025),
            observed_high = quantile(observed, 0.975),
            observed = median(observed),
            z = median(z), p_one_sided = median(p_one_sided),
            share_runs_p_below_0.05 = mean(p_one_sided < 0.05),
            .groups = "drop")
all_tests <- bind_rows(all_tests,
                       equal_size_summary %>%
                         select(condition, series, split, observed, z, p_one_sided))

# ---- E. Number of families as covariate ----------------------------------------------
after_split_coefficient <- function(gap, split_year) {
  after_split <- as.numeric(window_years >= split_year)
  coef(lm(gap ~ after_split + network_size$number_of_families))[["after_split"]]
}
covariate_tests <- bind_rows(lapply(GAP_SERIES, function(series) {
  split_year <- split_years[[series]]
  observed_coefficient <- after_split_coefficient(observed_gaps[series, ], split_year)
  null_coefficient <- apply(full_null[series, , ], 2, after_split_coefficient, split_year)
  data.frame(condition = "number of families as covariate", series = series, split = split_year,
             observed = observed_coefficient,
             null_mean = mean(null_coefficient), null_sd = sd(null_coefficient),
             z = (observed_coefficient - mean(null_coefficient)) / sd(null_coefficient),
             p_one_sided = mean(hypothesis_sign[[series]] * null_coefficient >=
                                  hypothesis_sign[[series]] * observed_coefficient))
}))
all_tests <- bind_rows(all_tests, covariate_tests)

# ---- F. Relative ASPL gaps (divided by the global ASPL of the window) ----------------
relative_tests <- bind_rows(lapply(c("extra_aspl", "intra_aspl"), function(series) {
  split_year <- split_years[[series]]
  observed_relative <- reversal(observed_gaps[series, ] / network_size$global_aspl, split_year)
  null_relative <- apply(full_null[series, , ], 2, function(gap)
    reversal(gap / network_size$global_aspl, split_year))
  data.frame(condition = "relative to global ASPL", series = series, split = split_year,
             observed = observed_relative,
             null_mean = mean(null_relative), null_sd = sd(null_relative),
             z = (observed_relative - mean(null_relative)) / sd(null_relative),
             p_one_sided = mean(null_relative >= observed_relative))
}))
all_tests <- bind_rows(all_tests, relative_tests)

# ---- Plots ----------------------------------------------------------------------------
series_labels <- c(extra_aspl = "Extra-faction ASPL gap", intra_aspl = "Intra-faction ASPL gap",
                   closeness = "Closeness gap")

# 1. Network size and the three gaps, standardized, on the same time axis
size_and_gaps <- network_size %>%
  select(year, number_of_families, all_of(GAP_SERIES)) %>%
  pivot_longer(-year, names_to = "series", values_to = "value") %>%
  group_by(series) %>% mutate(standardized = as.numeric(scale(value))) %>% ungroup() %>%
  mutate(series = recode(series, !!!series_labels, number_of_families = "Number of families"))
print(
  ggplot(size_and_gaps, aes(x = year, y = standardized, color = series)) +
    geom_hline(yintercept = 0, color = "gray70") +
    geom_vline(xintercept = window_years[peak_window], linetype = "dotted") +
    geom_line(linewidth = 0.8) +
    labs(x = "Year", y = "Standardized value", color = NULL,
         title = "Number of families and faction gaps (dotted: largest network)") +
    theme_minimal() + theme(legend.position = "bottom")
)

# 2. Share of each faction's marriages going to the families that later disappear
print(
  ggplot(departing_share %>% pivot_longer(c(grandi_curti, longhi), names_to = "faction"),
         aes(x = year, y = value, color = faction)) +
    geom_vline(xintercept = split_years[["extra_aspl"]], linetype = "dotted") +
    geom_line(linewidth = 0.8) +
    scale_color_manual(values = c(grandi_curti = "red", longhi = "gold3"),
                       labels = c("Grandi curti", "Longhi")) +
    labs(x = "Year", y = "Share of marriages with departing families", color = NULL,
         title = sprintf("Ties to the %d families absent from the last window (p = %.3f)",
                         length(departing_families), departing_test$p_upper)) +
    theme_minimal() + theme(legend.position = "bottom")
)

# 3. Gaps under full, constant-pool and equal-size networks
gaps_by_condition <- bind_rows(
  data.frame(condition = "full networks", year = window_years, t(observed_gaps)),
  data.frame(condition = "constant pool", year = window_years, t(constant_pool_gaps))) %>%
  pivot_longer(all_of(GAP_SERIES), names_to = "series") %>%
  mutate(series = recode(series, !!!series_labels))
print(
  ggplot(gaps_by_condition, aes(x = year, y = value, linetype = condition)) +
    geom_hline(yintercept = 0, color = "gray60") +
    geom_line() +
    facet_wrap(~series, ncol = 1, scales = "free_y") +
    scale_y_continuous(n.breaks = 3) +
    labs(x = "Year", y = "Grandi curti - longhi", linetype = NULL,
         title = "Faction gaps with and without the departing families") +
    theme_minimal() + theme(legend.position = "bottom")
)

# 4. Distribution of the reversal over equal-size downsamplings, against the full-network value
print(
  ggplot(equal_size_runs %>% mutate(series = recode(series, !!!series_labels)),
         aes(x = observed)) +
    geom_histogram(bins = 40, fill = "gray70", color = "white") +
    geom_vline(data = all_tests %>% filter(condition == "full networks") %>%
                 mutate(series = recode(series, !!!series_labels)),
               aes(xintercept = observed), color = "darkred", linewidth = 1) +
    geom_vline(xintercept = 0, linetype = "dashed") +
    facet_wrap(~series, scales = "free") +
    labs(x = "Reversal (mean gap after split - before)", y = "Downsamplings",
         title = sprintf("Reversal with %d families in every window (red: full networks)", target_size)) +
    theme_minimal()
)

# 5. Summary: z-score of the reversal under every condition
print(
  ggplot(all_tests %>% mutate(series = recode(series, !!!series_labels)),
         aes(x = z, y = condition, color = p_one_sided < 0.05)) +
    geom_vline(xintercept = 0, color = "gray60") +
    geom_point(size = 3) +
    scale_color_manual(values = c(`TRUE` = "darkred", `FALSE` = "gray50"),
                       labels = c(`TRUE` = "p < 0.05", `FALSE` = "p >= 0.05")) +
    facet_wrap(~series, ncol = 1) +
    labs(x = "z against label shuffling (median over runs for equal size)", y = NULL, color = NULL,
         title = "Reversal under size controls") +
    theme_minimal() + theme(legend.position = "bottom")
)

# ---- Output -----------------------------------------------------------------------------
write.csv(network_size, file.path(OUTPUT_DIR, "network-size-windows.csv"), row.names = FALSE)
write.csv(size_correlations, file.path(OUTPUT_DIR, "network-size-gap-correlations.csv"), row.names = FALSE)
write.csv(cbind(departing_share, departing_families = length(departing_families)),
          file.path(OUTPUT_DIR, "network-size-departing-share.csv"), row.names = FALSE)
write.csv(departing_test, file.path(OUTPUT_DIR, "network-size-departing-test.csv"), row.names = FALSE)
write.csv(equal_size_runs, file.path(OUTPUT_DIR, "network-size-equal-size-runs.csv"), row.names = FALSE)
write.csv(all_tests, file.path(OUTPUT_DIR, "network-size-reversal-tests.csv"), row.names = FALSE)
writeLines(sort(departing_families), file.path(OUTPUT_DIR, "network-size-departing-families.txt"))

print(size_correlations, digits = 3)
print(departing_test, digits = 3)
print(equal_size_summary, digits = 3)
print(all_tests, digits = 3)
