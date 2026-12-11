# Cohesion of the grandi curti and the longhi in the ORIGINAL sliding windows of main.Rtex
# (75 years, every 5 years; labelled by their last year).
#
# Same measures and tests as script/cohesion-25-year-windows.R, on the windows of the paper:
#   intra:  mean shortest path between two distinct members (lower = more cohesive)
#   extra:  mean shortest path from a member to a family outside the faction (the other
#           faction included); lower = closer to the rest of the patriciate (reach)
#   clique: extra - intra (higher = more inward-looking)
# Binary distances and largest connected component, as in main.Rtex. Difference from
# main.Rtex: intra excludes each family's zero distance to itself.
#
# Tests, conditional on the observed networks:
#   1. Each faction vs random groups with the same number of families, drawn from all the
#      families of the period (members absent from a window are dropped, as for the factions).
#   2. Grandi curti vs longhi: the two labels are shuffled among the 40 faction families,
#      keeping 16 / 24.
# Windows overlap, so per-window p-values are NOT independent and cannot be combined with
# Fisher's method. Instead, each replicate uses the SAME random groups / the SAME shuffle in
# every window, so the null series have exactly the overlap of the observed ones; averages
# over windows (before SPLIT, from SPLIT on, all) are then tested against the averages of the
# null series. Those pooled p-values are the ones to report.
#
# Run from the repository root:
#   Rscript script/cohesion-75-year-windows.R [replicates] [output_dir]
# Defaults: 1000 replicates, output to data/. No random seed on purpose.

library(dplyr)
library(igraph)
library(ggplot2)

args <- commandArgs(trailingOnly = TRUE)
REPLICATES <- if (length(args) >= 1) as.integer(args[1]) else 1000
OUTPUT_DIR <- if (length(args) >= 2) args[2] else "data"
dir.create(OUTPUT_DIR, showWarnings = FALSE, recursive = TRUE)

DEPTH_IN_YEARS <- 75
window_sequence <- seq(from = 1400, to = 1575, by = 5)
years <- window_sequence + DEPTH_IN_YEARS
SPLIT <- 1550              # on the window's last year, as CLOSENESS_SPLIT in main.Rtex
MEASURES <- c("intra", "extra", "clique")

# ---- Data and factions, as in main.Rtex ---------------------------------------------
marriages <- read.csv("data/noble-marriages-year.csv", stringsAsFactors = FALSE)
family_labels <- read.csv("data/family-labels-accession.csv", stringsAsFactors = FALSE)
family_labels[family_labels$Group == "Lunghi", ]$Group <- "Longhi"
longhi <- family_labels[family_labels$Group == "Longhi", ]$Family
ducali <- family_labels[family_labels$Ducale == 1, ]$Family
grandi_curti <- ducali[!(ducali %in% c("Steno", "Ponte", "Cicogna"))]

# ---- Distance matrix of the main component in each window ----------------------------
message("Building ", length(window_sequence), " windows...")
windows <- lapply(window_sequence, function(y) {
  mw <- marriages %>% filter(year >= y & year <= y + DEPTH_IN_YEARS)
  g <- graph_from_data_frame(mw[, c("husband_familyname_std", "wife_familyname_std")],
                             directed = FALSE)
  E(g)$weight <- 1
  g <- simplify(g, edge.attr.comb = "sum")
  E(g)$distances <- 1                                  # binary, as in main.Rtex
  comp <- components(g)
  main <- induced_subgraph(g, which(comp$membership == which.max(comp$csize)))
  distances(main, weights = E(main)$distances)
})
all_families <- unique(unlist(lapply(windows, rownames)))

# ---- Cohesion of a set in one window, and series over all windows --------------------
cohesion <- function(D, set) {
  members <- intersect(set, rownames(D))
  if (length(members) < 2) return(c(intra = NA, extra = NA, clique = NA))
  outside <- setdiff(rownames(D), members)
  inner <- D[members, members, drop = FALSE]
  intra <- mean(inner[upper.tri(inner)])              # pairs of distinct members only
  extra <- mean(D[members, outside, drop = FALSE])
  c(intra = intra, extra = extra, clique = extra - intra)
}

# Matrix: one row per window; columns gc_*, l_*, diff_* (grandi curti - longhi)
series <- function(set_gc, set_l) {
  m <- t(sapply(windows, function(D) {
    gc <- cohesion(D, set_gc)
    l <- cohesion(D, set_l)
    c(setNames(gc, paste0("gc_", MEASURES)),
      setNames(l, paste0("l_", MEASURES)),
      setNames(gc - l, paste0("diff_", MEASURES)))
  }))
  rownames(m) <- years
  m
}

observed <- series(grandi_curti, longhi)

# ---- Null series (arrays: window x column x replicate) --------------------------------
n_gc <- length(grandi_curti)
n_l <- length(longhi)
pool <- c(grandi_curti, longhi)

message("Running ", REPLICATES, " replicates of each test...")
null_random <- replicate(REPLICATES, {
  random_gc <- sample(all_families, n_gc)
  random_l <- sample(setdiff(all_families, random_gc), n_l)
  series(random_gc, random_l)
}, simplify = "array")
null_shuffle <- replicate(REPLICATES, {
  s <- sample(pool)
  series(s[seq_len(n_gc)], s[-seq_len(n_gc)])
}, simplify = "array")

# ---- Tests ------------------------------------------------------------------------------
# direction "lower": the hypothesis predicts a value below the null; "upper": above it
tests <- data.frame(
  test = c("Grandi Curti more cohesive than random (intra)",
           "Grandi Curti more inward than random (clique)",
           "Longhi more cohesive than random (intra)",
           "Longhi more inward than random (clique)",
           "Grandi Curti more cohesive than Longhi (intra)",
           "Longhi more cohesive than Grandi Curti (intra)",
           "Grandi Curti closer to the rest than Longhi (extra)",
           "Longhi closer to the rest than Grandi Curti (extra)",
           "Grandi Curti more inward than Longhi (clique)",
           "Longhi more inward than Grandi Curti (clique)"),
  null = c(rep("random", 4), rep("shuffle", 6)),
  column = c("gc_intra", "gc_clique", "l_intra", "l_clique",
             "diff_intra", "diff_intra", "diff_extra", "diff_extra", "diff_clique", "diff_clique"),
  direction = c("lower", "upper", "lower", "upper",
                "lower", "upper", "lower", "upper", "upper", "lower"),
  stringsAsFactors = FALSE
)
null_of <- function(name) if (name == "random") null_random else null_shuffle

one_sided_p <- function(obs, null, direction) {
  null <- null[!is.na(null)]
  if (direction == "lower") mean(null <= obs) else mean(null >= obs)
}

# Per window (not independent across windows: descriptive)
per_window_p <- bind_rows(lapply(seq_len(nrow(tests)), function(k) {
  arr <- null_of(tests$null[k])
  col <- tests$column[k]
  data.frame(year = years, test = tests$test[k],
             p = sapply(seq_along(years), function(i)
               one_sided_p(observed[i, col], arr[i, col, ], tests$direction[k])))
}))

# Pooled over windows, against null series with the same overlap (the ones to report)
periods <- list(before_split = years < SPLIT, from_split = years >= SPLIT,
                all = rep(TRUE, length(years)))
pooled <- bind_rows(lapply(seq_len(nrow(tests)), function(k) {
  arr <- null_of(tests$null[k])
  col <- tests$column[k]
  bind_rows(lapply(names(periods), function(per) {
    idx <- periods[[per]]
    obs <- mean(observed[idx, col], na.rm = TRUE)
    null <- apply(arr[idx, col, , drop = FALSE], 3, mean, na.rm = TRUE)
    data.frame(test = tests$test[k], period = per, observed = obs,
               null_mean = mean(null, na.rm = TRUE),
               p = one_sided_p(obs, null, tests$direction[k]))
  }))
}))

# ---- Reversal: change in the grandi curti - longhi difference between the two periods ----
# reversal = mean(diff after SPLIT) - mean(diff before SPLIT), tested against the same
# statistic on the label-shuffled series (same shuffle in every window, so the overlap is
# kept). A shuffle that favours one group tends to favour it in every window; that persistent
# part cancels in the difference, so this test has more power than the per-period ones.
# Reading, for intra and extra (lower ASPL = ahead): reversal > 0 means the grandi curti were
# ahead before SPLIT and the longhi after it -> p_upper is the directional test.
# For clique: reversal > 0 means the grandi curti became relatively more inward-looking.
# Caveat: SPLIT (1550) was chosen from the closeness crossover in main.Rtex.
before <- years < SPLIT
reversal_stat <- function(x) mean(x[!before], na.rm = TRUE) - mean(x[before], na.rm = TRUE)
reversal <- bind_rows(lapply(MEASURES, function(m) {
  col <- paste0("diff_", m)
  obs <- reversal_stat(observed[, col])
  null <- apply(null_shuffle[, col, ], 2, reversal_stat)    # one value per replicate
  data.frame(measure = m, observed = obs, null_mean = mean(null), null_sd = sd(null),
             p_upper = mean(null >= obs), p_lower = mean(null <= obs),
             p_two_sided = mean(abs(null - mean(null)) >= abs(obs - mean(null))))
}))

# ---- Plots ----------------------------------------------------------------------------
FACTION_COLORS <- c("Grandi Curti" = "red", "Longhi" = "gold3")
band <- function(arr, col, q) apply(arr[, col, , drop = FALSE], 1, quantile, q, na.rm = TRUE)

# 1. Clique index per faction against random groups of the same size
clique_long <- bind_rows(
  data.frame(year = years, faction = "Grandi Curti", observed = observed[, "gc_clique"],
             null_mean = apply(null_random[, "gc_clique", ], 1, mean, na.rm = TRUE),
             null_low = band(null_random, "gc_clique", 0.025),
             null_high = band(null_random, "gc_clique", 0.975)),
  data.frame(year = years, faction = "Longhi", observed = observed[, "l_clique"],
             null_mean = apply(null_random[, "l_clique", ], 1, mean, na.rm = TRUE),
             null_low = band(null_random, "l_clique", 0.025),
             null_high = band(null_random, "l_clique", 0.975))
)
print(
  ggplot(clique_long, aes(x = year, color = faction, fill = faction)) +
    geom_hline(yintercept = 0, color = "gray50") +
    geom_ribbon(aes(ymin = null_low, ymax = null_high), alpha = 0.15, color = NA) +
    geom_line(aes(y = null_mean, linetype = faction), linewidth = 0.4) +
    geom_line(aes(y = observed), linewidth = 0.9) +
    scale_color_manual(name = NULL, values = FACTION_COLORS) +
    scale_fill_manual(name = NULL, values = FACTION_COLORS) +
    scale_linetype_manual(name = NULL, values = c("Grandi Curti" = "dashed", "Longhi" = "dotted")) +
    labs(x = "Year", y = "Clique index (extra - intra ASPL)",
         title = "Clique index, 75-year windows, vs random groups of the same size (95% band)") +
    theme_minimal() + theme(legend.position = "bottom")
)

# 2. The two components, observed, both factions
components_long <- bind_rows(lapply(c("intra", "extra"), function(m) {
  bind_rows(
    data.frame(year = years, faction = "Grandi Curti", value = observed[, paste0("gc_", m)],
               measure = ifelse(m == "intra", "Intra ASPL (cohesion)", "Extra ASPL (reach)")),
    data.frame(year = years, faction = "Longhi", value = observed[, paste0("l_", m)],
               measure = ifelse(m == "intra", "Intra ASPL (cohesion)", "Extra ASPL (reach)"))
  )
}))
components_long$measure <- factor(components_long$measure,
                                  levels = c("Intra ASPL (cohesion)", "Extra ASPL (reach)"))
print(
  ggplot(components_long, aes(x = year, y = value, color = faction)) +
    geom_line(linewidth = 0.9) +
    facet_wrap(~ measure, ncol = 1, scales = "free_y") +
    scale_color_manual(name = NULL, values = FACTION_COLORS) +
    labs(x = "Year", y = "ASPL (lower = closer)",
         title = "Components of the clique index, 75-year windows") +
    theme_minimal() + theme(legend.position = "bottom")
)

# 3. Per-window p-values, grandi curti vs longhi (label shuffling). Descriptive only:
#    consecutive windows share most of their marriages.
shuffle_p <- per_window_p %>%
  filter(test %in% tests$test[tests$null == "shuffle"]) %>%
  mutate(measure = factor(sub(".*\\((.*)\\)$", "\\1", test), levels = MEASURES),
         ahead = ifelse(startsWith(test, "Grandi Curti"), "Grandi Curti", "Longhi"),
         p = pmax(p, 1 / (REPLICATES + 1)))
print(
  ggplot(shuffle_p, aes(x = year, y = p, color = ahead)) +
    geom_hline(yintercept = 0.05, linetype = "dashed") +
    geom_hline(yintercept = 0.10, linetype = "dotted") +
    geom_line() + geom_point(size = 1.2) +
    scale_y_log10() +
    facet_wrap(~ measure, ncol = 1,
               labeller = as_labeller(c(intra = "Intra ASPL: more cohesive",
                                        extra = "Extra ASPL: closer to the rest",
                                        clique = "Clique index: more inward-looking"))) +
    scale_color_manual(name = "Faction ahead", values = FACTION_COLORS) +
    labs(x = "Year", y = "One-sided p-value (log scale)",
         title = "Grandi Curti vs Longhi per window, label shuffling (dashed: 0.05, dotted: 0.10)") +
    theme_minimal() + theme(legend.position = "bottom")
)

# ---- Output -----------------------------------------------------------------------------
observed_df <- data.frame(year = years, observed, row.names = NULL)
write.csv(observed_df, file.path(OUTPUT_DIR, "cohesion-75y-observed.csv"), row.names = FALSE)
write.csv(per_window_p, file.path(OUTPUT_DIR, "cohesion-75y-per-window-p.csv"), row.names = FALSE)
write.csv(pooled, file.path(OUTPUT_DIR, "cohesion-75y-pooled.csv"), row.names = FALSE)

write.csv(reversal, file.path(OUTPUT_DIR, "cohesion-75y-reversal.csv"), row.names = FALSE)

print(observed_df, digits = 3)
print(pooled, digits = 3)
print(reversal, digits = 3)

