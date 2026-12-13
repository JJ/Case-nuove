# Reversal of the closeness gap between the grandi curti and the longhi (Figure 7 of main.Rtex).
#
# Closeness as in main.Rtex: 75-year windows every 5 years (labelled by their last year),
# binary distances, normalized closeness in the main component, mean over the faction's
# families. Gap = grandi curti - longhi (higher closeness = closer to the rest).
#
# The gap in any single window is not significant (small factions, 16 / 24). What is tested here
# is its CHANGE:
#   reversal = mean(gap in windows from SPLIT on) - mean(gap in windows before SPLIT)
# against the same statistic when the two labels are shuffled among the 40 faction families,
# keeping 16 / 24. Each replicate applies the same shuffle to every window, so the null series
# have exactly the overlap of the observed ones. A shuffle that favours one group tends to
# favour it in every window; that persistent part cancels in the reversal.
#
# Hypothesis (Figure 7): grandi curti ahead before SPLIT, longhi after -> reversal < 0,
# so p_lower is the directional test; p_two_sided is also reported.
# The levels before and after SPLIT are tested too, for completeness.
#
# SPLIT (1550) was chosen from the observed crossover, so the test is repeated for several
# split years; a result that holds only at 1550 would be fragile.
#
# Run from the repository root:
#   Rscript script/closeness-reversal-75-year-windows.R [replicates] [output_dir]
# Defaults: 10000 replicates, output to data/. No random seed on purpose.

library(dplyr)
library(igraph)
library(ggplot2)

args <- commandArgs(trailingOnly = TRUE)
REPLICATES <- if (length(args) >= 1) as.integer(args[1]) else 10000
OUTPUT_DIR <- if (length(args) >= 2) args[2] else "data"
dir.create(OUTPUT_DIR, showWarnings = FALSE, recursive = TRUE)

DEPTH_IN_YEARS <- 75
window_sequence <- seq(from = 1400, to = 1575, by = 5)
years <- window_sequence + DEPTH_IN_YEARS
SPLIT <- 1550                                   # as CLOSENESS_SPLIT in main.Rtex
SPLITS <- c(1530, 1540, 1545, 1550, 1555, 1560, 1570)   # sensitivity check

# ---- Data and factions, as in main.Rtex ---------------------------------------------
marriages <- read.csv("data/noble-marriages-year.csv", stringsAsFactors = FALSE)
family_labels <- read.csv("data/family-labels-accession.csv", stringsAsFactors = FALSE)
family_labels[family_labels$Group == "Lunghi", ]$Group <- "Longhi"
longhi <- family_labels[family_labels$Group == "Longhi", ]$Family
ducali <- family_labels[family_labels$Ducale == 1, ]$Family
grandi_curti <- ducali[!(ducali %in% c("Steno", "Ponte", "Cicogna"))]

# ---- Closeness of every family in each window (computed once) -----------------------
message("Building ", length(window_sequence), " windows...")
window_closeness <- lapply(window_sequence, function(y) {
  mw <- marriages %>% filter(year >= y & year <= y + DEPTH_IN_YEARS)
  g <- graph_from_data_frame(mw, directed = FALSE,
                             vertices = unique(c(mw$husband_familyname_std, mw$wife_familyname_std)))
  E(g)$weight <- 1
  g <- simplify(g, edge.attr.comb = "sum")
  E(g)$distances <- 1                                  # binary, as in main.Rtex
  main <- subgraph(g, V(g)$name[components(g)$membership == 1])   # as in main.Rtex
  closeness(main, weights = E(main)$distances, normalized = TRUE)
})

# Gap series (one value per window) for a given split of families into two groups
gap_series <- function(set_gc, set_l) {
  sapply(window_closeness, function(cl) {
    mean(cl[intersect(set_gc, names(cl))]) - mean(cl[intersect(set_l, names(cl))])
  })
}

observed_gap <- gap_series(grandi_curti, longhi)
observed_gc <- sapply(window_closeness, function(cl) mean(cl[intersect(grandi_curti, names(cl))]))
observed_l <- sapply(window_closeness, function(cl) mean(cl[intersect(longhi, names(cl))]))

# ---- Null: labels shuffled among the 40 faction families (same shuffle in every window) ---
n_gc <- length(grandi_curti)
pool <- c(grandi_curti, longhi)
message("Running ", REPLICATES, " replicates...")
null_gap <- replicate(REPLICATES, {
  s <- sample(pool)
  gap_series(s[seq_len(n_gc)], s[-seq_len(n_gc)])
})                                                     # window x replicate

  # ---- Tests ----------------------------------------------------------------------------
p_values <- function(obs, null) {
  c(p_lower = mean(null <= obs), p_upper = mean(null >= obs),
    p_two_sided = mean(abs(null - mean(null)) >= abs(obs - mean(null))))
}

tests_for_split <- function(split) {
  before <- years < split
  stats <- list(
    gap_before = function(x) mean(x[before]),          # hypothesis: > 0 (grandi curti ahead)
    gap_after = function(x) mean(x[!before]),          # hypothesis: < 0 (longhi ahead)
    reversal = function(x) mean(x[!before]) - mean(x[before])   # hypothesis: < 0
  )
  bind_rows(lapply(names(stats), function(n) {
    obs <- stats[[n]](observed_gap)
    null <- apply(null_gap, 2, stats[[n]])
    data.frame(split = split, statistic = n,
               windows_before = sum(before), windows_after = sum(!before),
               observed = obs, null_mean = mean(null), null_sd = sd(null),
               z = (obs - mean(null)) / sd(null),
               t(p_values(obs, null)))
  }))
}
results <- bind_rows(lapply(SPLITS, tests_for_split))
main_result <- results %>% filter(split == SPLIT)

# ---- Plots ----------------------------------------------------------------------------
# 1. Observed gap per window against the label-shuffling band (descriptive per window)
gap_df <- data.frame(year = years, observed = observed_gap,
                     null_low = apply(null_gap, 1, quantile, 0.025),
                     null_high = apply(null_gap, 1, quantile, 0.975),
                     null_mean = rowMeans(null_gap))
before_mean <- mean(observed_gap[years < SPLIT])
after_mean <- mean(observed_gap[years >= SPLIT])
print(
  ggplot(gap_df, aes(x = year)) +
    geom_hline(yintercept = 0, color = "gray50") +
    geom_ribbon(aes(ymin = null_low, ymax = null_high), fill = "gray70", alpha = 0.4) +
    geom_line(aes(y = null_mean), linetype = "dashed", color = "gray30") +
    geom_line(aes(y = observed), color = "darkred", linewidth = 0.9) +
    annotate("segment", x = min(years), xend = SPLIT - 2.5, y = before_mean, yend = before_mean,
             color = "red", linetype = "longdash") +
    annotate("segment", x = SPLIT - 2.5, xend = max(years), y = after_mean, yend = after_mean,
             color = "gold3", linetype = "longdash") +
    geom_vline(xintercept = SPLIT - 2.5, linetype = "dotted") +
    labs(x = "Year", y = "Closeness gap (Grandi Curti - Longhi)",
         title = "Closeness gap vs label shuffling (95% band); long dashes: mean before / after split",
         subtitle = sprintf("Reversal = %.4f, z = %.2f, p (one-sided) = %.4f, p (two-sided) = %.4f",
                            main_result$observed[main_result$statistic == "reversal"],
                            main_result$z[main_result$statistic == "reversal"],
                            main_result$p_lower[main_result$statistic == "reversal"],
                            main_result$p_two_sided[main_result$statistic == "reversal"])) +
    theme_minimal()
)

# 2. Null distribution of the reversal at SPLIT, with the observed value
null_reversal <- apply(null_gap, 2, function(x) mean(x[years >= SPLIT]) - mean(x[years < SPLIT]))
print(
  ggplot(data.frame(reversal = null_reversal), aes(x = reversal)) +
    geom_histogram(bins = 60, fill = "gray70", color = "white") +
    geom_vline(xintercept = main_result$observed[main_result$statistic == "reversal"],
               color = "darkred", linewidth = 1) +
    labs(x = "Reversal (mean gap after - mean gap before)", y = "Replicates",
         title = sprintf("Reversal at %d: label-shuffled (gray) vs observed (red)", SPLIT)) +
    theme_minimal()
)

# 3. Sensitivity to the split year
print(
  ggplot(results %>% filter(statistic == "reversal"), aes(x = split, y = p_lower)) +
    geom_hline(yintercept = 0.05, linetype = "dashed") +
    geom_hline(yintercept = 0.10, linetype = "dotted") +
    geom_line() + geom_point(size = 2) +
    scale_y_log10() +
    labs(x = "Split year (last year of the window)", y = "One-sided p-value (log scale)",
         title = "Closeness reversal: sensitivity to the split year (dashed: 0.05, dotted: 0.10)") +
    theme_minimal()
)

# ---- Output -----------------------------------------------------------------------------
write.csv(data.frame(year = years, gc = observed_gc, l = observed_l, gap_df[, -1]),
          file.path(OUTPUT_DIR, "closeness-reversal-75y-gap.csv"), row.names = FALSE)
write.csv(results, file.path(OUTPUT_DIR, "closeness-reversal-75y-tests.csv"), row.names = FALSE)

print(main_result, digits = 3)
print(results %>% filter(statistic == "reversal"), digits = 3)
