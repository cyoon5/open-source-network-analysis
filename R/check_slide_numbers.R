# =============================================================================
# check_slide_numbers.R - prints the numbers used in the presentation, slide by
# slide, from data/ and results/. Read-only: it changes no files.
# Run from the project root, after R/05_process_data.R and R/analytics.R.
# =============================================================================

read <- function(...) read.csv(file.path(...), stringsAsFactors = FALSE, fileEncoding = "UTF-8")
slide <- function(x) cat("\n\n===== Slide", x, "=====\n")
show <- function(df, digits = 3) {
  num <- vapply(df, is.numeric, logical(1))
  df[num] <- lapply(df[num], round, digits)
  print(df, row.names = FALSE)
}
repos <- c(pandas = "pandas-dev/pandas", polars = "pola-rs/polars")

prs      <- read("data", "cleaned_prs.csv")
contrib  <- read("data", "contributors.csv")
people   <- contrib[contrib$group != "bot", ]
eligible <- people[people$n_finished >= 2, ]

slide("2: share of finished PRs closed without merging")
done <- prs[prs$is_finished, ]
print(round(tapply(!done$is_merged, done$repo, mean), 3))

slide("5: records collected, per repository")
raw <- c("Pull requests" = "raw_prs.csv", "Reviews" = "raw_reviews.csv",
         "Comments" = "raw_comments.csv", "Changed files" = "raw_edits.csv")
counts <- t(sapply(raw, function(f) {
  x <- read("data", f)
  c(pandas = sum(x$repo == repos[1]), polars = sum(x$repo == repos[2]), total = nrow(x))
}))
print(counts)
cat("\nContributors (bots removed):\n"); print(table(people$repo))
cat("Unique people across both repositories:", length(unique(people$login)), "\n")

slide("7: eligible (2+ finished PRs) and unusual; bot vs human comments")
print(table(eligible$repo, ifelse(eligible$is_unusual, "unusual", "regular")))
cm <- read("data", "cleaned_comments.csv")
print(table(cm$repo, cm$commenter_group))

for (r in names(repos)) {
  res <- function(what) read("results", paste0(r, "_", what, ".csv"))

  slide(paste("10: network summary,", r))
  s <- res("network_summary")
  show(s[, c("layer", "nodes", "edges", "avg_degree", "density", "giant_share",
             "mean_distance", "clustering", "degree_assortativity", "reciprocity")])

  slide(paste("12: top reviewers,", r))
  show(head(res("top_reviewers")[, c("name", "n_prs_reviewed", "review_out_degree",
                                     "review_betweenness")], 4))

  slide(paste("11 and 13: random models and power-law exponent,", r))
  show(res("null_models"))

  slide(paste("14: share still connected after removing people,", r))
  show(res("robustness"))

  slide(paste("15: communities,", r))
  show(res("communities"))

  slide(paste("16: RQ2 (prob_regular_higher is the bar height),", r))
  q <- res("rq2_unusual_vs_regular")
  bars <- c("review_in_degree", "review_coreness", "discussion_in_degree",
            "coedit_degree", "review_out_degree")
  show(q[match(bars, q$metric), c("metric", "median_unusual", "median_regular",
                                  "prob_regular_higher", "p_adj", "p_ctrl_adj")], 4)

  slide(paste("17: RQ3 correlations,", r))
  show(res("rq3_feedback_merge")[, c("measure", "rho", "p", "rho_ctrl", "p_ctrl")], 4)

  slide(paste("18: RQ4 layers,", r))
  show(res("rq4_layer_presence"))
  show(res("rq4_layer_counts"))
  show(res("rq4_tests")[, c("metric", "p", "p_ctrl", "chisq_p")], 5)
  cat("Cross-layer degree correlation:\n")
  print(round(read.csv(file.path("results", paste0(r, "_layer_correlation.csv")), row.names = 1), 2))
}
