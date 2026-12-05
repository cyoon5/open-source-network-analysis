# =============================================================================
# analytics.R - runs every analysis and saves the results.
# Run from the project root:  source("R/analytics.R")
#
# Tables  -> results/   Figures -> figures/   Test results -> also printed
#
# RQ1  What do the networks look like, and who are the most important contributors?
# RQ2  Are contributors whose PRs keep getting rejected connected differently?
# RQ3  Do contributors who get feedback from more people get more PRs merged?
# RQ4  Do unusual contributors show up in fewer layers than regular contributors?
#
# RQ2-4 use contributors with UNUSUAL_MIN_PRS+ finished PRs, because nobody
# with fewer can be "unusual"; this compares like with like.
# =============================================================================

source("R/config.R")
source("R/network_analysis.R")

dir.create("results", showWarnings = FALSE)
dir.create("figures", showWarnings = FALSE)
set.seed(421)   # network layouts are random; this keeps the pictures the same every run

reviews <- load_csv("cleaned_reviews.csv")

# Build the 3 layers for each repo (bots removed)
nets <- build_all_multilayers(
  contributors = load_csv("contributors.csv"),
  reviews      = reviews,
  comments     = load_csv("cleaned_comments.csv"),
  edits        = load_csv("cleaned_edits.csv"),
  drop_groups  = "bot"
)

# --- Test helpers ------------------------------------------------------------

# Unusual vs regular contributors on one metric (RQ2, RQ4).
#   prob_regular_higher: chance that a random regular contributor scores higher
#     than a random unusual one (ties count half). 0.5 = no difference,
#     1 or 0 = the metric alone separates the two groups perfectly (= AUC).
#   p: Wilcoxon rank-sum test. p_adj: Benjamini-Hochberg, set by the caller.
#   p_ctrl, ctrl_direction: unusual contributors open fewer PRs, so this asks
#     "is the difference still there between people with the same number of
#     PRs?" Logistic regression of is_unusual on log(number of PRs), with and
#     without the metric (as a percentile rank, so a few maintainers with huge
#     values don't dominate); p_ctrl is the likelihood-ratio test of adding it.
#   ctrl_separation: TRUE if the metric perfectly splits off part of one group
#     (e.g. no unusual contributor has any betweenness). The p-value is still
#     valid; it just means the effect is too clean for a finite odds ratio.
compare_unusual <- function(d, metric) {
  ok  <- !is.na(d[[metric]])
  d   <- d[ok, ]
  x   <- d[[metric]]
  reg <- x[!d$is_unusual]
  unu <- x[d$is_unusual]
  w   <- wilcox.test(reg, unu, exact = FALSE)

  p_ctrl <- NA_real_; direction <- NA_character_; separated <- NA
  if (length(unique(x)) > 1) {
    d$pct <- rank(x) / length(x)
    separated <- FALSE
    fits <- withCallingHandlers(
      list(glm(is_unusual ~ log(n_prs), family = binomial, data = d),
           glm(is_unusual ~ log(n_prs) + pct, family = binomial, data = d)),
      warning = function(wn) {
        if (grepl("^glm.fit", conditionMessage(wn))) {
          separated <<- TRUE
          invokeRestart("muffleWarning")
        }
      })
    p_ctrl    <- anova(fits[[1]], fits[[2]], test = "LRT")[["Pr(>Chi)"]][2]
    direction <- if (coef(fits[[2]])[["pct"]] < 0) "lower in unusual" else "higher in unusual"
  }

  data.frame(metric,
             median_unusual = median(unu), median_regular = median(reg),
             mean_unusual = mean(unu), mean_regular = mean(reg),
             prob_regular_higher = unname(w$statistic) / (length(reg) * length(unu)),
             p = w$p.value,
             p_ctrl = p_ctrl, ctrl_direction = direction, ctrl_separation = separated)
}

# Which ties a metric is built from. "received" metrics partly record how
# maintainers responded (a PR closed without review gets no reviewer), so a
# difference there is partly the rejection itself. "given" and co-editing
# metrics come from what the contributor did.
tie_kind <- function(metric) {
  if (grepl("_in_degree$|^(review|discussion)_pagerank$", metric)) return("received")
  if (grepl("_out_degree$", metric)) return("given")
  if (grepl("^coedit_", metric)) return("shared files")
  "both directions"
}

# Spearman correlation of x and y after removing the (rank) effect of z (RQ3)
partial_spearman <- function(x, y, z) {
  ok <- complete.cases(x, y, z)
  rz <- rank(z[ok])
  r  <- cor(resid(lm(rank(x[ok]) ~ rz)), resid(lm(rank(y[ok]) ~ rz)))
  df <- sum(ok) - 3
  c(rho = r, p = 2 * pt(-abs(r * sqrt(df / (1 - r^2))), df))
}

# Share of unusual and regular contributors with `present` TRUE, plus
# Fisher's exact test (RQ4)
presence_row <- function(d, layer, type, present) {
  tab <- table(factor(present, c(FALSE, TRUE)), d$is_unusual)
  data.frame(layer, type,
             share_unusual = mean(present[d$is_unusual]),
             share_regular = mean(present[!d$is_unusual]),
             p = fisher.test(tab)$p.value)
}

# Print a table with decimals rounded to 3 significant digits (counts left as is)
show <- function(df) {
  df[] <- lapply(df, function(x) {
    if (is.numeric(x) && any(x != round(x), na.rm = TRUE)) signif(x, 3) else x
  })
  print(df, row.names = FALSE)
}

for (repo in names(nets)) {
  ml   <- nets[[repo]]
  name <- sub(".*/", "", repo)            # "pandas" or "polars"
  out  <- function(what) paste0("results/", name, "_", what, ".csv")
  fig  <- function(what) paste0("figures/", name, "_", what, ".png")
  cat("\n\n==========", repo, "==========\n")

  # ---------------------------------------------------------------------------
  # RQ1: What do the networks look like, and who is most important?
  # ---------------------------------------------------------------------------
  summary <- layer_summary(ml)
  cat("\nRQ1 - layer summary:\n")
  show(as.data.frame(summary))
  write.csv(summary, out("network_summary"), row.names = FALSE)

  m <- as.data.frame(node_metrics(ml))    # one row per contributor
  # Distinct PRs each person reviewed (n_reviews_given counts every review
  # round, so one PR reviewed three times counts three times there)
  reviewed <- unique(reviews[reviews$repo == repo, c("reviewer", "pr_number")])
  m$n_prs_reviewed <- as.numeric(table(reviewed$reviewer)[m$name])
  m$n_prs_reviewed[is.na(m$n_prs_reviewed)] <- 0
  write.csv(m, out("node_metrics"), row.names = FALSE)

  top_reviewers <- head(m[order(-m$n_prs_reviewed),
                          c("name", "n_prs_reviewed", "review_out_degree", "n_prs",
                            "review_betweenness", "review_coreness", "n_active_layers")], 10)
  cat("\nRQ1 - top 10 reviewers (distinct PRs reviewed; review_out_degree = people reviewed):\n")
  show(top_reviewers)
  write.csv(top_reviewers, out("top_reviewers"), row.names = FALSE)

  # Top 10 by each centrality in each layer. In the directed layers out-degree
  # ranks who gives feedback to the most people (usually maintainers), while
  # PageRank flows to PR authors, so it ranks people whose PRs get attention
  # from well-connected people.
  top_central <- do.call(rbind, lapply(names(ml), function(layer) {
    metrics <- c(if (is_directed(ml[[layer]])) "out_degree",
                 "degree", "betweenness", "pagerank", "eigenvector")
    do.call(rbind, lapply(metrics, function(metric) {
      col <- paste0(layer, "_", metric)
      top <- head(m[order(-m[[col]]), ], 10)
      data.frame(layer, metric, rank = seq_len(nrow(top)), name = top$name, value = top[[col]])
    }))
  }))
  write.csv(top_central, out("top_central"), row.names = FALSE)
  for (layer in names(ml)) {
    cat("\nRQ1 - top 10 in the", layer, "layer by each centrality:\n")
    t <- top_central[top_central$layer == layer, ]
    print(as.data.frame(split(t$name, factor(t$metric, unique(t$metric)))))
  }

  # Degree distribution of the review layer (log-log)
  deg  <- m$review_degree[m$review_degree > 0]
  freq <- table(deg)
  png(fig("degree_distribution"), width = 1200, height = 900, res = 210)
  plot(as.numeric(names(freq)), as.numeric(freq), log = "xy", pch = 19,
       xlab = "Degree (people connected to)", ylab = "Number of contributors",
       main = paste(name, "- review network"))
  dev.off()

  # Network picture of the review layer: everyone with at least one review tie
  # (filtering to degree 2+ would hide most unusual contributors)
  g <- induced_subgraph(ml$review, which(degree(ml$review) > 0))
  layout <- norm_coords(layout_with_fr(g, weights = NA))
  hubs   <- order(-degree(g))[1:3]
  png(fig("review_network"), width = 2000, height = 1600, res = 200)
  par(mar = c(0, 0, 0, 0))
  plot(g, layout = layout, rescale = TRUE,
       vertex.size       = 1.4 + sqrt(degree(g)) * 0.55,
       vertex.color      = ifelse(V(g)$is_unusual, "#D1495B", "#B8C4CC"),
       vertex.frame.color = NA,
       vertex.label      = ifelse(seq_len(vcount(g)) %in% hubs, match(seq_len(vcount(g)), hubs), NA),
       vertex.label.color = "black", vertex.label.cex = 0.9, vertex.label.font = 2,
       edge.arrow.mode   = 0,
       edge.color        = adjustcolor("grey55", 0.25))
  legend("topleft", bty = "n", pch = 19, cex = 1.3, col = c("#D1495B", "#B8C4CC"),
         legend = c("Unusual", "Everyone else"))
  legend("bottomleft", bty = "n", cex = 1.3, title = "Largest hubs",
         legend = paste(1:3, V(g)$name[hubs]))
  dev.off()

  eligible <- m[m$n_finished >= UNUSUAL_MIN_PRS, ]
  cat("\nContributors with", UNUSUAL_MIN_PRS, "+ finished PRs:", nrow(eligible),
      "(unusual:", sum(eligible$is_unusual), ")\n")

  # ---------------------------------------------------------------------------
  # RQ2: Are unusual contributors connected differently / on the edge?
  # Every per-layer metric; coreness is the "edge of the network" measure.
  # ---------------------------------------------------------------------------
  metrics <- grep("_(in_degree|out_degree|degree|betweenness|pagerank|eigenvector|coreness)$",
                  names(m), value = TRUE)
  rq2 <- do.call(rbind, lapply(metrics, compare_unusual, d = eligible))
  rq2$ties       <- vapply(rq2$metric, tie_kind, character(1))
  rq2$p_adj      <- p.adjust(rq2$p, "BH")
  rq2$p_ctrl_adj <- p.adjust(rq2$p_ctrl, "BH")
  rq2 <- rq2[, c("metric", "ties", "median_unusual", "median_regular", "mean_unusual",
                 "mean_regular", "prob_regular_higher", "p", "p_adj",
                 "p_ctrl", "p_ctrl_adj", "ctrl_direction", "ctrl_separation")]
  cat("\nRQ2 - unusual vs regular (Wilcoxon; p_adj = BH; _ctrl = controlling for PR count):\n")
  show(rq2)
  write.csv(rq2, out("rq2_unusual_vs_regular"), row.names = FALSE)

  panels <- c(review_in_degree = "People who reviewed their PRs",
              review_coreness  = "Review-layer coreness (low = edge)",
              coedit_degree    = "People they co-edited files with")
  png(fig("rq2_boxplot"), width = 1800, height = 750, res = 150)
  par(mfrow = c(1, 3))
  for (v in names(panels)) {
    boxplot(eligible[[v]] ~ ifelse(eligible$is_unusual, "Unusual", "Regular"),
            xlab = "", ylab = panels[[v]], main = paste(name, "-", v))
  }
  dev.off()

  # ---------------------------------------------------------------------------
  # RQ3: Does feedback from more people go with a higher merge rate?
  # People with more PRs collect more reviewers, so also controlled for PR count.
  # ---------------------------------------------------------------------------
  feedback <- c(n_distinct_feedback_givers = "reviewers or commenters",
                review_in_degree           = "reviewers",
                discussion_in_degree       = "commenters")
  rq3 <- do.call(rbind, lapply(names(feedback), function(v) {
    s  <- cor.test(eligible[[v]], eligible$merge_rate, method = "spearman", exact = FALSE)
    pc <- partial_spearman(eligible[[v]], eligible$merge_rate, eligible$n_prs)
    data.frame(measure = v, feedback_from = feedback[[v]], n = nrow(eligible),
               rho = unname(s$estimate), p = s$p.value,
               rho_ctrl = pc[["rho"]], p_ctrl = pc[["p"]])
  }))
  cat("\nRQ3 - Spearman correlation with merge rate (_ctrl = partial, controlling for PR count):\n")
  show(rq3)
  write.csv(rq3, out("rq3_feedback_merge"), row.names = FALSE)

  png(fig("rq3_scatter"), width = 1500, height = 1000, res = 260)
  plot(eligible$n_distinct_feedback_givers, eligible$merge_rate, pch = 19,
       col = adjustcolor(ifelse(eligible$is_unusual, "#D1495B", "#33536B"), 0.55),
       xlab = "People who reviewed or commented",
       ylab = "Merge rate", main = paste(name, "- feedback vs merge rate"))
  dev.off()

  # ---------------------------------------------------------------------------
  # RQ4: Do unusual contributors appear in fewer layers?
  # Two counts: n_layers (any tie, being reviewed counts) and n_active_layers
  # (they reviewed, commented on someone else's PR, or co-edited themselves).
  # ---------------------------------------------------------------------------
  presence <- do.call(rbind, lapply(names(ml), function(layer) {
    any_tie <- presence_row(eligible, layer, "any tie", eligible[[paste0(layer, "_degree")]] > 0)
    if (!is_directed(ml[[layer]])) return(any_tie)   # co-editing: any tie is active
    rbind(any_tie, presence_row(eligible, layer, "active (gave feedback)",
                                eligible[[paste0(layer, "_out_degree")]] > 0))
  }))
  cat("\nRQ4 - share of each group present in each layer (Fisher's exact test):\n")
  show(presence)
  write.csv(presence, out("rq4_layer_presence"), row.names = FALSE)

  layer_counts <- c("n_layers", "n_active_layers")
  counts <- do.call(rbind, lapply(layer_counts, function(v) {
    shares <- prop.table(table(factor(eligible[[v]], 0:3), eligible$is_unusual), 2)
    data.frame(count = v, layers = 0:3,
               share_unusual = as.numeric(shares[, "TRUE"]),
               share_regular = as.numeric(shares[, "FALSE"]))
  }))
  cat("\nRQ4 - number of layers each contributor appears in (share of each group):\n")
  show(counts)
  write.csv(counts, out("rq4_layer_counts"), row.names = FALSE)

  rq4 <- do.call(rbind, lapply(layer_counts, compare_unusual, d = eligible))
  rq4$chisq_p <- vapply(layer_counts, function(v) {
    chisq.test(table(eligible[[v]], eligible$is_unusual), simulate.p.value = TRUE)$p.value
  }, numeric(1))
  cat("\nRQ4 - tests on the layer counts:\n")
  show(rq4)
  write.csv(rq4, out("rq4_tests"), row.names = FALSE)

  cat("\nRQ4 - cross-layer degree correlation (Spearman):\n")
  corr <- layer_degree_correlation(ml)
  print(round(corr, 2))
  write.csv(corr, out("layer_correlation"))

  labels <- c(n_layers = "Layers with any tie", n_active_layers = "Layers they took part in")
  png(fig("rq4_layers"), width = 1800, height = 800, res = 150)
  par(mfrow = c(1, 2))
  for (v in layer_counts) {
    c4 <- counts[counts$count == v, ]
    barplot(rbind(Regular = c4$share_regular, Unusual = c4$share_unusual), beside = TRUE,
            names.arg = c4$layers, col = c("grey70", "red"), ylim = c(0, 1),
            legend.text = TRUE, args.legend = list(x = "topleft", bty = "n"),
            xlab = labels[[v]], ylab = "Share of contributors",
            main = paste(name, "-", tolower(labels[[v]])))
  }
  dev.off()

  # ---------------------------------------------------------------------------
  # RQ1 (extra): communities, null models, hub removal
  # ---------------------------------------------------------------------------
  active <- lapply(ml, function(g) {
    u <- collapse_layer(g)
    induced_subgraph(u, which(degree(u) > 0))
  })

  # Louvain communities (weighted)
  comms <- lapply(active, cluster_louvain)
  community_summary <- do.call(rbind, lapply(names(active), function(layer) {
    u <- active[[layer]]; cl <- comms[[layer]]
    big <- head(order(-as.numeric(sizes(cl))), 4)
    q   <- modularity(u, membership(cl), weights = E(u)$weight)
    # does the unusual share differ between communities with 10+ eligible people?
    mm   <- as.numeric(membership(cl)[eligible$name])
    keep <- mm %in% as.numeric(names(which(table(mm) >= 10)))
    share_p <- chisq.test(table(mm[keep], eligible$is_unusual[keep]),
                          simulate.p.value = TRUE, B = 10000)$p.value
    do.call(rbind, lapply(big, function(i) {
      who <- V(u)$name[membership(cl) == i]
      d   <- eligible[eligible$name %in% who, ]
      data.frame(layer, communities = length(cl), modularity = q, share_p,
                 size = length(who), hub = who[which.max(degree(u)[who])],
                 eligible = nrow(d), share_unusual = mean(d$is_unusual))
    }))
  }))
  cat("
RQ1 - largest Louvain communities:
")
  show(community_summary)
  write.csv(community_summary, out("communities"), row.names = FALSE)

  # Observed values against three random models with the same size
  stats <- function(g) {
    # compare like with like: random graphs have no weights, so ignore them here
    if ("weight" %in% edge_attr_names(g)) g <- delete_edge_attr(g, "weight")
    comp  <- components(g)
    giant <- induced_subgraph(g, which(comp$membership == which.max(comp$csize)))
    c(clustering = transitivity(g, "global"),
      mean_distance = mean_distance(giant, weights = NA),
      assortativity = assortativity_degree(g, directed = FALSE),
      max_degree = max(degree(g)),
      modularity = modularity(g, membership(cluster_louvain(g))))
  }
  null_models <- do.call(rbind, lapply(names(active), function(layer) {
    u <- active[[layer]]; n <- vcount(u); e <- ecount(u)
    models <- list(
      "Erdos-Renyi"       = function() sample_gnm(n, e),
      "Barabasi-Albert"   = function() sample_pa(n, m = max(1, round(e / n)), directed = FALSE),
      "Degree-preserving" = function() rewire(u, keeping_degseq(niter = 10 * e)))
    random <- lapply(models, function(make) rowMeans(replicate(50, stats(make()))))
    all    <- rbind(Observed = stats(u), do.call(rbind, random))
    data.frame(layer, model = rownames(all), nodes = n, all, row.names = NULL)
  }))
  null_models$power_law_alpha <- ifelse(null_models$model == "Observed",
    vapply(null_models$layer, function(l) fit_power_law(degree(active[[l]]))$alpha, numeric(1)), NA)
  cat("
RQ1 - observed vs random networks (mean of 50):
")
  show(null_models)
  write.csv(null_models, out("null_models"), row.names = FALSE)

  # Remove the top hubs, or the same number of random people, from the review layer
  u <- active$review; n <- vcount(u)
  hub_order  <- order(-degree(u))
  giant_left <- function(drop) {
    g <- if (length(drop)) delete_vertices(u, drop) else u
    max(components(g)$csize) / n
  }
  robustness <- do.call(rbind, lapply(0:10, function(k) {
    data.frame(removed = k,
               hubs_first = giant_left(head(hub_order, k)),
               random = mean(replicate(200, giant_left(sample(n, k)))))
  }))
  cat("
RQ1 - share of review layer left in the giant component:
")
  show(robustness)
  write.csv(robustness, out("robustness"), row.names = FALSE)

  png(fig("communities"), width = 1600, height = 1600, res = 200)
  par(mar = c(0, 0, 0, 0))
  u <- active$review; cl <- comms$review
  top <- head(order(-as.numeric(sizes(cl))), 5)
  palette5 <- c("#2E86AB", "#F18F01", "#6A994E", "#8E5572", "#D1495B")
  colour <- palette5[match(membership(cl), top)]
  colour[is.na(colour)] <- "grey80"
  plot(u, layout = layout, vertex.color = colour, vertex.frame.color = NA,
       vertex.size = 1.4 + sqrt(degree(u)) * 0.55, vertex.label = NA,
       edge.color = adjustcolor("grey55", 0.25))
  dev.off()
}

# --- Configuration model (as in the course) ----------------------------------
# Random networks with the observed degree sequence, made by pairing stubs at
# random, so a few repeated edges and self-loops are expected. Kept after the
# main loop with its own seed so it does not change any other result.
set.seed(421)
for (repo in names(nets)) {
  name <- sub(".*/", "", repo)
  config <- do.call(rbind, lapply(names(nets[[repo]]), function(layer) {
    u <- collapse_layer(nets[[repo]][[layer]])
    u <- induced_subgraph(u, which(degree(u) > 0))
    if ("weight" %in% edge_attr_names(u)) u <- delete_edge_attr(u, "weight")
    one <- function() {
      g     <- sample_degseq(degree(u), method = "configuration")
      comp  <- components(g)
      giant <- induced_subgraph(g, which(comp$membership == which.max(comp$csize)))
      c(clustering    = transitivity(simplify(g), "global"),
        mean_distance = mean_distance(giant, weights = NA),
        max_degree    = max(degree(g)),
        modularity    = modularity(g, membership(cluster_louvain(g))))
    }
    data.frame(layer, model = "Configuration", t(rowMeans(replicate(50, one()))))
  }))
  cat("\n", name, "- configuration model (mean of 50):\n")
  show(config)
  write.csv(config, paste0("results/", name, "_configuration_model.csv"), row.names = FALSE)
}

cat("\nDone. Tables are in results/, figures in figures/.\n")

# --- Checks reported in the final report --------------------------------------
# (1) Do the review-layer gap and the layer gap depend on the 30% threshold?
# (2) How often was a PR closed without merging never reviewed by a person?
contributors <- load_csv("contributors.csv")
prs <- load_csv("cleaned_prs.csv")
for (repo in names(nets)) {
  name <- sub(".*/", "", repo)
  m <- read.csv(paste0("results/", name, "_node_metrics.csv"))
  e <- m[m$n_finished >= UNUSUAL_MIN_PRS, ]
  sens <- do.call(rbind, lapply(c(0.2, 0.3, 0.4, 0.5), function(t) {
    u <- e$merge_rate < t
    data.frame(threshold = t, n_unusual = sum(u), n_regular = sum(!u),
               reviewers_unusual = mean(e$review_in_degree[u]),
               reviewers_regular = mean(e$review_in_degree[!u]),
               any_review_tie_unusual = mean(e$review_degree[u] > 0),
               any_review_tie_regular = mean(e$review_degree[!u] > 0),
               p_wilcox = wilcox.test(e$review_in_degree[u], e$review_in_degree[!u],
                                      exact = FALSE)$p.value)
  }))
  cat("\n", name, "- sensitivity to the merge-rate threshold:\n"); show(sens)
  write.csv(sens, paste0("results/", name, "_threshold_sensitivity.csv"), row.names = FALSE)

  humans <- reviews$repo == repo & reviews$reviewer_group != "bot"
  done <- prs[prs$repo == repo & prs$is_finished & prs$author_group != "bot", ]
  done$reviewed <- done$pr_number %in% reviews$pr_number[humans]
  rev <- aggregate(reviewed ~ is_merged, data = done, FUN = function(x) c(n = length(x), none = mean(!x)))
  out <- data.frame(is_merged = rev$is_merged, n_prs = rev$reviewed[, "n"], share_no_review = rev$reviewed[, "none"])
  cat("\n", name, "- finished PRs with no review:\n"); show(out)
  write.csv(out, paste0("results/", name, "_unreviewed_prs.csv"), row.names = FALSE)
}
