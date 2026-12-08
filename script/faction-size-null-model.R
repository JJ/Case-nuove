# Reviewer 2, comment 2 (family size confound) and comment 3 (inference on overlapping windows).
#
# Null model: pseudo-factions of the same size as the grandi curti (16) and the longhi (24),
# each member replaced by a random family in the same family-size decile (family size =
# number of marriages over the whole period). The same pseudo-factions are used in every
# window of a replicate, so the null series have exactly the same window overlap as the
# observed ones; p-values for correlations between series are therefore valid.
#
# Every path-based measure is computed under two distance modes, with the same pseudo-factions:
#   weighted: path length of a tie = 1 / number of marriages between the two families
#   binary:   every pair of intermarried families is at distance 1 (as in main.Rtex, which sets
#             E(marriage_graph)$distances <- 1)
# Assortativity does not depend on distances, so it is the same in both modes.
#
# Run from the repository root:
#   Rscript script/faction-size-null-model.R [replicates] [output_dir]
# Defaults (also when sourced from RStudio): 1000 replicates, output to data/.
# No random seed on purpose: results should hold across runs.

library(dplyr)
library(igraph)
library(zoo)
library(ggplot2)

args <- commandArgs(trailingOnly = TRUE)
REPLICATES <- if (length(args) >= 1) as.integer(args[1]) else 1000
OUTPUT_DIR <- if (length(args) >= 2) args[2] else "data"
dir.create(OUTPUT_DIR, showWarnings = FALSE, recursive = TRUE)

DEPTH_IN_YEARS <- 75
CLOSENESS_SPLIT <- 1550        # as hard-coded in main.Rtex
ROLLING_WINDOW <- 6            # as in main.Rtex (assortativity rolling correlation)
window_sequence <- seq(from = 1400, to = 1575, by = 5)
MODES <- c("weighted", "binary")
DIFF_MEASURES <- c("closeness", "betweenness", "aspl_intra", "clique_index", "assortativity")

marriages <- read.csv("data/noble-marriages-year.csv", stringsAsFactors = FALSE)
family_labels <- read.csv("data/family-labels-accession.csv", stringsAsFactors = FALSE)

family_labels[family_labels$Group == "Lunghi", ]$Group <- "Longhi"
longhi <- family_labels[family_labels$Group == "Longhi", ]$Family
ducali <- family_labels[family_labels$Ducale == 1, ]$Family
grandi_curti <- ducali[!(ducali %in% c("Steno", "Ponte", "Cicogna"))]

# ---- Family size: number of marriages over the whole analysed period ----------------
period <- marriages %>%
  filter(year >= min(window_sequence) & year <= max(window_sequence) + DEPTH_IN_YEARS)
family_size <- table(c(period$husband_familyname_std, period$wife_familyname_std))
family_size <- setNames(as.numeric(family_size), names(family_size))
size_decile <- setNames(dplyr::ntile(family_size, 10), names(family_size))

# ---- Per-window, label-independent quantities (computed once) ----------------------
build_window <- function(y) {
  mw <- marriages %>% filter(year >= y & year <= y + DEPTH_IN_YEARS)
  g <- graph_from_data_frame(mw[, c("husband_familyname_std", "wife_familyname_std")],
                             directed = FALSE)
  E(g)$weight <- 1
  g <- simplify(g, edge.attr.comb = "sum")
  E(g)$distances <- 1 / E(g)$weight

  comp <- components(g)
  main <- induced_subgraph(g, which(comp$membership == which.max(comp$csize)))

  by_mode <- lapply(setNames(MODES, MODES), function(mode) {
    # NA, not NULL: with NULL igraph would silently use the "weight" attribute as length
    w <- if (mode == "weighted") E(main)$distances else NA
    list(closeness = closeness(main, weights = w, normalized = TRUE),
         betweenness = betweenness(main, weights = w),
         D = distances(main, weights = w))
  })

  list(year = y + DEPTH_IN_YEARS, graph = g, names_main = V(main)$name,
       strength = strength(main), modes = by_mode)
}

message("Building ", length(window_sequence), " windows...")
windows <- lapply(window_sequence, build_window)

# ---- Faction statistics for given sets, in one window ------------------------------
set_stats <- function(win, set, prefix, mode) {
  m <- win$modes[[mode]]
  in_main <- intersect(set, win$names_main)
  rest <- setdiff(win$names_main, in_main)
  aspl_intra <- mean(m$D[in_main, in_main])   # includes the zero diagonal, as in main.Rtex
  aspl_extra <- mean(m$D[in_main, rest])
  types <- ifelse(V(win$graph)$name %in% set, 1, 2)
  out <- c(
    closeness = mean(m$closeness[in_main]),
    betweenness = mean(m$betweenness[in_main]),
    aspl_intra = aspl_intra,
    aspl_extra = aspl_extra,
    clique_index = aspl_extra - aspl_intra,
    assortativity = assortativity_nominal(win$graph, types, directed = FALSE)
  )
  setNames(out, paste(prefix, names(out), sep = "_"))
}

series_for <- function(set_gc, set_l, mode) {
  s <- do.call(rbind, lapply(windows, function(win) {
    data.frame(year = win$year,
               t(set_stats(win, set_gc, "gc", mode)),
               t(set_stats(win, set_l, "l", mode)))
  }))
  # Gap between the two factions: tests the crossover itself, not each faction separately
  for (m in DIFF_MEASURES) s[[paste0("diff_", m)]] <- s[[paste0("gc_", m)]] - s[[paste0("l_", m)]]
  s
}

# ---- Correlation statistics, computed the same way as in main.Rtex -----------------
delta_cor <- function(s, from, to) {
  s <- s %>% filter(year >= from & year < to) %>% arrange(year)
  cor(diff(s$gc_closeness), diff(s$l_closeness))
}

# The assortativity split is chosen from the data (longest positive run of the rolling
# correlation); the same selection is repeated on every null series.
assortativity_split <- function(s) {
  s <- s %>% arrange(year)
  rc <- rollapply(s[, c("gc_assortativity", "l_assortativity")], width = ROLLING_WINDOW,
                  FUN = function(x) cor(x[, 1], x[, 2]), by.column = FALSE,
                  align = "center", fill = NA)
  df <- data.frame(year = s$year, rc = rc) %>% filter(!is.na(rc))
  df$run <- cumsum(sign(df$rc) != lag(sign(df$rc), default = first(sign(df$rc))))
  runs <- df %>% filter(rc > 0) %>% group_by(run) %>%
    summarise(start = min(year), end = max(year), .groups = "drop") %>%
    arrange(desc(end - start))
  if (nrow(runs) == 0) return(c(start = NA, end = NA))
  c(start = runs$start[1], end = runs$end[1])
}

# Closeness advantage pooled over windows, before and after the split, and the crossover
# itself (shift in the gap between factions). Each statistic is computed the same way on every
# null series; since a replicate keeps the same pseudo-factions in all windows, the window
# overlap is preserved and pooling over windows does not inflate significance.
#   *_pre / *_post: is the faction (or the gap) above what its family size gives, on average?
#   closeness_gap_shift_fixed: change in the mean gap at CLOSENESS_SPLIT
#   closeness_gap_shift_max:   largest change over every split leaving >= 3 windows per side,
#                              because CLOSENESS_SPLIT was chosen by looking at the crossover
closeness_gap_stats <- function(s) {
  s <- s %>% arrange(year)
  pre <- s$year < CLOSENESS_SPLIT
  gap <- s$diff_closeness
  splits <- s$year[4:(nrow(s) - 2)]
  shifts <- sapply(splits, function(y) mean(gap[s$year >= y]) - mean(gap[s$year < y]))
  c(gc_closeness_pre = mean(s$gc_closeness[pre]),
    gc_closeness_post = mean(s$gc_closeness[!pre]),
    l_closeness_pre = mean(s$l_closeness[pre]),
    l_closeness_post = mean(s$l_closeness[!pre]),
    closeness_gap_pre = mean(gap[pre]),
    closeness_gap_post = mean(gap[!pre]),
    closeness_gap_shift_fixed = mean(gap[!pre]) - mean(gap[pre]),
    closeness_gap_shift_max = shifts[which.max(abs(shifts))])
}

correlation_stats <- function(s) {
  pre_c <- delta_cor(s, -Inf, CLOSENESS_SPLIT)
  post_c <- delta_cor(s, CLOSENESS_SPLIT, Inf)
  split <- assortativity_split(s)
  within <- s %>% filter(year >= split["start"] & year <= split["end"])
  pre <- s %>% filter(year <= split["start"])
  pre_a <- if (nrow(pre) > 2) cor(pre$gc_assortativity, pre$l_assortativity) else NA
  within_a <- if (nrow(within) > 2) cor(within$gc_assortativity, within$l_assortativity) else NA
  c(closeness_delta_pre = pre_c,
    closeness_delta_post = post_c,
    closeness_delta_diff = post_c - pre_c,
    assortativity_pre = pre_a,
    assortativity_within = within_a,
    assortativity_diff = within_a - pre_a,
    closeness_gap_stats(s))
}

# ---- Size-matched pseudo-factions --------------------------------------------------
draw_matched <- function(members, taken) {
  chosen <- character(0)
  for (m in sample(members)) {
    pool <- setdiff(names(size_decile), c(taken, chosen))
    target <- if (m %in% names(size_decile)) size_decile[m] else 1
    gap <- abs(size_decile[pool] - target)
    best <- pool[gap == min(gap)]
    chosen <- c(chosen, best[sample.int(length(best), 1)])
  }
  chosen
}

# ---- Observed ----------------------------------------------------------------------
observed <- lapply(setNames(MODES, MODES), function(mode) series_for(grandi_curti, longhi, mode))
observed_cor <- lapply(observed, correlation_stats)

# ---- Null: same pseudo-factions for both modes ------------------------------------
message("Running ", REPLICATES, " replicates...")
null_series <- setNames(lapply(MODES, function(x) vector("list", REPLICATES)), MODES)
null_cor <- setNames(lapply(MODES, function(x)
  matrix(NA, nrow = REPLICATES, ncol = length(observed_cor[[1]]),
         dimnames = list(NULL, names(observed_cor[[1]])))), MODES)
for (r in seq_len(REPLICATES)) {
  pseudo_gc <- draw_matched(grandi_curti, character(0))
  pseudo_l <- draw_matched(longhi, pseudo_gc)
  for (mode in MODES) {
    s <- series_for(pseudo_gc, pseudo_l, mode)
    null_series[[mode]][[r]] <- s
    null_cor[[mode]][r, ] <- correlation_stats(s)
  }
}

# ---- Per-window bands and z-scores (comment 3c, minor 7) ---------------------------
measures <- setdiff(names(observed[[1]]), "year")
bands <- bind_rows(lapply(MODES, function(mode) {
  b <- bind_rows(null_series[[mode]], .id = "replicate") %>%
    group_by(year) %>%
    summarise(across(all_of(measures),
                     list(null_mean = ~ mean(.x, na.rm = TRUE),
                          null_low = ~ quantile(.x, 0.025, na.rm = TRUE),
                          null_high = ~ quantile(.x, 0.975, na.rm = TRUE),
                          null_sd = ~ sd(.x, na.rm = TRUE))),
              .groups = "drop") %>%
    left_join(observed[[mode]], by = "year")
  for (m in measures) {
    b[[paste0(m, "_z")]] <- (b[[m]] - b[[paste0(m, "_null_mean")]]) / b[[paste0(m, "_null_sd")]]
  }
  b$mode <- mode
  b
}))

# ---- Correlation p-values against the null (comment 3a) ----------------------------
two_sided_p <- function(obs, null) {
  null <- null[!is.na(null)]
  mean(abs(null - mean(null)) >= abs(obs - mean(null)))
}
cor_table <- bind_rows(lapply(MODES, function(mode) {
  obs <- observed_cor[[mode]]
  nc <- null_cor[[mode]]
  data.frame(
    mode = mode,
    statistic = names(obs),
    observed = obs,
    null_mean = colMeans(nc, na.rm = TRUE),
    null_low = apply(nc, 2, quantile, 0.025, na.rm = TRUE),
    null_high = apply(nc, 2, quantile, 0.975, na.rm = TRUE),
    p_value = sapply(names(obs), function(n) two_sided_p(obs[n], nc[, n])),
    # One-sided, for directional hypotheses stated in advance (e.g. grandi curti above their
    # size before the split: p_upper of gc_closeness_pre and closeness_gap_pre)
    p_upper = sapply(names(obs), function(n) mean(nc[, n] >= obs[n], na.rm = TRUE)),
    p_lower = sapply(names(obs), function(n) mean(nc[, n] <= obs[n], na.rm = TRUE))
  )
}))

# ---- Comment 2a: how centrality scales with family size, per window ----------------
group_of <- function(names) {
  factor(ifelse(names %in% grandi_curti, "Grandi Curti",
                ifelse(names %in% longhi, "Longhi", "Curti")),
         levels = c("Curti", "Grandi Curti", "Longhi"))
}
size_scaling <- bind_rows(lapply(MODES, function(mode) {
  bind_rows(lapply(windows, function(win) {
    m <- win$modes[[mode]]
    df <- data.frame(strength = win$strength, closeness = m$closeness,
                     betweenness = m$betweenness, group = group_of(win$names_main))
    fit_c <- summary(lm(closeness ~ log(strength) + group, data = df))$coefficients
    fit_b <- summary(lm(log1p(betweenness) ~ log(strength) + group, data = df))$coefficients
    data.frame(
      mode = mode,
      year = win$year,
      rho_strength_closeness = cor(df$strength, df$closeness, method = "spearman"),
      rho_strength_betweenness = cor(df$strength, df$betweenness, method = "spearman"),
      mean_strength_gc = mean(df$strength[df$group == "Grandi Curti"]),
      mean_strength_l = mean(df$strength[df$group == "Longhi"]),
      mean_strength_other = mean(df$strength[df$group == "Curti"]),
      closeness_gc_coef = fit_c["groupGrandi Curti", "Estimate"],
      closeness_gc_p = fit_c["groupGrandi Curti", "Pr(>|t|)"],
      closeness_l_coef = fit_c["groupLonghi", "Estimate"],
      closeness_l_p = fit_c["groupLonghi", "Pr(>|t|)"],
      betweenness_gc_coef = fit_b["groupGrandi Curti", "Estimate"],
      betweenness_gc_p = fit_b["groupGrandi Curti", "Pr(>|t|)"],
      betweenness_l_coef = fit_b["groupLonghi", "Estimate"],
      betweenness_l_p = fit_b["groupLonghi", "Pr(>|t|)"]
    )
  }))
}))

# ---- Plots: weighted and binary side by side ---------------------------------------
FACTION_COLORS <- c("Grandi Curti" = "red", "Longhi" = "goldenrod", "Curti" = "darkgray")
MEASURE_LABELS <- c(closeness = "Mean closeness", betweenness = "Mean betweenness",
                    aspl_intra = "Intra-faction ASPL", aspl_extra = "Faction-to-rest ASPL",
                    clique_index = "Clique index", assortativity = "Assortativity")
FACTION_PREFIX <- c(gc = "Grandi Curti", l = "Longhi")

# Long format: one row per mode x year x faction x measure
bands_long <- bind_rows(lapply(MODES, function(mode) {
  b <- bands[bands$mode == mode, ]
  bind_rows(lapply(names(FACTION_PREFIX), function(prefix) {
    bind_rows(lapply(names(MEASURE_LABELS), function(m) {
      col <- paste(prefix, m, sep = "_")
      data.frame(mode = mode, year = b$year, faction = FACTION_PREFIX[prefix],
                 measure = MEASURE_LABELS[m],
                 observed = b[[col]],
                 null_mean = b[[paste0(col, "_null_mean")]],
                 null_low = b[[paste0(col, "_null_low")]],
                 null_high = b[[paste0(col, "_null_high")]],
                 z = b[[paste0(col, "_z")]])
    }))
  }))
}))
bands_long$measure <- factor(bands_long$measure, levels = MEASURE_LABELS)
bands_long$mode <- factor(bands_long$mode, levels = MODES)

# 1. Observed faction series against the size-matched null band (comments 2b, 3c)
print(
  ggplot(bands_long, aes(x = year, color = faction, fill = faction)) +
    geom_ribbon(aes(ymin = null_low, ymax = null_high), alpha = 0.15, color = NA) +
    geom_line(aes(y = null_mean), linetype = "dashed", linewidth = 0.4) +
    geom_line(aes(y = observed), linewidth = 0.9) +
    # facet_grid(measure ~ mode, scales = "free_y") +  # shares the y axis across modes in a row
    facet_wrap(measure ~ mode, scales = "free_y", ncol = 2) +
    scale_color_manual(values = FACTION_COLORS) +
    scale_fill_manual(values = FACTION_COLORS) +
    labs(title = "Observed factions (solid) vs size-matched pseudo-factions (dashed, 95% band)",
         x = "Window end year", y = NULL, color = NULL, fill = NULL) +
    theme_minimal() + theme(legend.position = "bottom")
)

# 1b. Gap between factions (grandi curti minus longhi) against the gap between two
#     size-matched pseudo-factions. A crossover is meaningful only where the observed gap
#     leaves the band; zero line marks the crossover itself.
diff_long <- bind_rows(lapply(MODES, function(mode) {
  b <- bands[bands$mode == mode, ]
  bind_rows(lapply(DIFF_MEASURES, function(m) {
    col <- paste0("diff_", m)
    data.frame(mode = mode, year = b$year, measure = MEASURE_LABELS[m],
               observed = b[[col]],
               null_mean = b[[paste0(col, "_null_mean")]],
               null_low = b[[paste0(col, "_null_low")]],
               null_high = b[[paste0(col, "_null_high")]],
               z = b[[paste0(col, "_z")]])
  }))
}))
diff_long$measure <- factor(diff_long$measure, levels = MEASURE_LABELS)
diff_long$mode <- factor(diff_long$mode, levels = MODES)
print(
  ggplot(diff_long, aes(x = year)) +
    geom_hline(yintercept = 0, color = "gray50") +
    geom_ribbon(aes(ymin = null_low, ymax = null_high), alpha = 0.2, fill = "gray50") +
    geom_line(aes(y = null_mean), linetype = "dashed", linewidth = 0.4) +
    geom_line(aes(y = observed), linewidth = 0.9, color = "darkred") +
    geom_point(data = function(d) d[abs(d$z) > 1.96, ], aes(y = observed),
               color = "darkred", size = 1.5) +
    facet_wrap(measure ~ mode, scales = "free_y", ncol = 2) +
    labs(title = "Grandi curti minus longhi vs size-matched null (dots: |z| > 1.96)",
         x = "Window end year", y = "Difference") +
    theme_minimal()
)

# 2. Same, as z-scores: outside the dotted lines = not explained by family size
print(
  ggplot(bands_long, aes(x = year, y = z, color = faction)) +
    annotate("rect", xmin = -Inf, xmax = Inf, ymin = -1.96, ymax = 1.96, alpha = 0.1) +
    geom_hline(yintercept = c(-1.96, 1.96), linetype = "dotted") +
    geom_hline(yintercept = 0, color = "gray50") +
    geom_line(linewidth = 0.8) + geom_point(size = 1) +
    facet_grid(measure ~ mode) +
    scale_color_manual(values = FACTION_COLORS) +
    labs(title = "z-score against size-matched null", x = "Window end year",
         y = "z", color = NULL) +
    theme_minimal() + theme(legend.position = "bottom")
)

# 3. Correlation statistics: null distribution vs observed (comment 3a)
null_cor_long <- bind_rows(lapply(MODES, function(mode) {
  nc <- null_cor[[mode]]
  data.frame(mode = mode, statistic = rep(colnames(nc), each = nrow(nc)), value = as.vector(nc))
}))
null_cor_long$mode <- factor(null_cor_long$mode, levels = MODES)
cor_plot <- cor_table
cor_plot$mode <- factor(cor_plot$mode, levels = MODES)
print(
  ggplot(null_cor_long, aes(x = value)) +
    geom_histogram(bins = 40, fill = "gray70", color = "white", na.rm = TRUE) +
    geom_vline(data = cor_plot, aes(xintercept = observed), color = "red", linewidth = 0.9) +
    geom_text(data = cor_plot, aes(x = observed, y = Inf,
                                   label = sprintf("obs %.2f, p = %.3f", observed, p_value)),
              vjust = 1.5, hjust = -0.05, size = 3, color = "red") +
    facet_grid(statistic ~ mode, scales = "free") +
    labs(title = "Correlations: observed (red) vs size-matched null", x = NULL, y = "Replicates") +
    theme_minimal()
)

# 4. The confound itself: marriages per family, by group (comment 2a; same in both modes)
strength_df <- size_scaling[size_scaling$mode == MODES[1], ]
strength_long <- rbind(
  data.frame(year = strength_df$year, group = "Grandi Curti", strength = strength_df$mean_strength_gc),
  data.frame(year = strength_df$year, group = "Longhi", strength = strength_df$mean_strength_l),
  data.frame(year = strength_df$year, group = "Curti", strength = strength_df$mean_strength_other)
)
print(
  ggplot(strength_long, aes(x = year, y = strength, color = group)) +
    geom_line(linewidth = 0.9) +
    scale_color_manual(values = FACTION_COLORS) +
    labs(title = "Mean marriages per family in each window", x = "Window end year",
         y = "Mean strength", color = NULL) +
    theme_minimal() + theme(legend.position = "bottom")
)

# 5. Centrality vs family size, in three windows
scatter_years <- c(1500, 1575, 1650)
scatter_df <- bind_rows(lapply(MODES, function(mode) {
  bind_rows(lapply(Filter(function(w) w$year %in% scatter_years, windows), function(win) {
    m <- win$modes[[mode]]
    data.frame(mode = mode, year = win$year, family = win$names_main, strength = win$strength,
               closeness = m$closeness, betweenness = m$betweenness,
               group = as.character(group_of(win$names_main)))
  }))
}))
scatter_df$mode <- factor(scatter_df$mode, levels = MODES)
scatter_df <- scatter_df[order(scatter_df$group == "Curti", decreasing = TRUE), ]  # factions on top
print(
  ggplot(scatter_df, aes(x = strength, y = closeness, color = group)) +
    geom_point(alpha = 0.6) +
    geom_smooth(aes(group = 1), method = "loess", se = FALSE, color = "black", linewidth = 0.5) +
    scale_x_log10() + facet_grid(mode ~ year, scales = "free_y") +
    scale_color_manual(values = FACTION_COLORS) +
    labs(title = "Closeness vs family size (black: trend for all families)",
         x = "Marriages in window (log)", y = "Closeness", color = NULL) +
    theme_minimal() + theme(legend.position = "bottom")
)
print(
  ggplot(scatter_df, aes(x = strength, y = betweenness + 1, color = group)) +
    geom_point(alpha = 0.6) +
    geom_smooth(aes(group = 1), method = "loess", se = FALSE, color = "black", linewidth = 0.5) +
    scale_x_log10() + scale_y_log10() + facet_grid(mode ~ year) +
    scale_color_manual(values = FACTION_COLORS) +
    labs(title = "Betweenness vs family size (black: trend for all families)",
         x = "Marriages in window (log)", y = "Betweenness + 1 (log)", color = NULL) +
    theme_minimal() + theme(legend.position = "bottom")
)

# 6. Faction effect after controlling for family size (regression coefficients vs other curti)
coef_long <- bind_rows(lapply(list(
  list("Closeness", "Grandi Curti", "closeness_gc"),
  list("Closeness", "Longhi", "closeness_l"),
  list("log(1 + betweenness)", "Grandi Curti", "betweenness_gc"),
  list("log(1 + betweenness)", "Longhi", "betweenness_l")
), function(spec) {
  data.frame(mode = size_scaling$mode, year = size_scaling$year,
             measure = spec[[1]], group = spec[[2]],
             coef = size_scaling[[paste0(spec[[3]], "_coef")]],
             p = size_scaling[[paste0(spec[[3]], "_p")]])
}))
coef_long$mode <- factor(coef_long$mode, levels = MODES)
print(
  ggplot(coef_long, aes(x = year, y = coef, color = group)) +
    geom_hline(yintercept = 0, color = "gray50") +
    geom_line(linewidth = 0.8) +
    geom_point(aes(shape = p < 0.05), size = 2) +
    scale_shape_manual(values = c(`FALSE` = 1, `TRUE` = 16), labels = c("p >= 0.05", "p < 0.05")) +
    # facet_grid(measure ~ mode, scales = "free_y") +  # shares the y axis across modes in a row
    facet_wrap(measure ~ mode, scales = "free_y", ncol = 2) +
    scale_color_manual(values = FACTION_COLORS) +
    labs(title = "Faction effect controlling for log(marriages), relative to other curti",
         x = "Window end year", y = "Coefficient", color = NULL, shape = NULL) +
    theme_minimal() + theme(legend.position = "bottom")
)

write.csv(bands, file.path(OUTPUT_DIR, "faction-size-null-bands.csv"), row.names = FALSE)
write.csv(cor_table, file.path(OUTPUT_DIR, "faction-size-null-correlations.csv"), row.names = FALSE)
write.csv(size_scaling, file.path(OUTPUT_DIR, "faction-size-scaling.csv"), row.names = FALSE)

print(cor_table, digits = 3)
print(bands %>% select(mode, year, ends_with("_z")), digits = 2)
print(size_scaling, digits = 3)
