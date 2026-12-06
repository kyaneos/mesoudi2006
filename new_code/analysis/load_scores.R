# Score loading for the Mesoudi, Whiten, and Dunbar (2006) Experiment 2
# replication. The report runs this code each time it renders, piece by
# piece, using the "## ---- label ----" markers. Run after data_prep.R and
# power_sim.R

## ---- load-scores ----
# each material's mean score, with standard errors across chains, within
# whatever groups the scores already have
summarize_materials <- function(scores) {
  scores |>
    mutate(material = factor(
      material,
      levels = c("gossip", "social", "individual", "physical"),
      labels = c("Gossip", "Everyday social", "Individual", "Physical"))) |>
    group_by(material, .add = TRUE) |>
    summarize(mean = mean(score), se = sd(score) / sqrt(n()),
              .groups = "drop")
}

# p-values for the tables. 5,000 flips can't show a p much below 1 in 5,000,
# so small ones print as < 0.001
format_p <- function(p) if_else(p < 0.001, "< 0.001", sprintf("%.3f", p))

# CI interval for the tables, e.g. [1.30, 2.88]
format_ci <- function(low, high) sprintf("[%.2f, %.2f]", low, high)

# the same, from an interval saved as c(low, high)
format_interval <- function(ci) format_ci(ci[1], ci[2])

# numbers in the text, with a fixed number of decimals, since round() drops
# a final 0 (2.10 would print as 2.1)
format_number <- function(x, digits = 2) {
  sprintf(paste0("%.", digits, "f"), x)
}

# a p-value in the text, e.g. "p = 0.003" or "p < 0.001"
format_p_text <- function(p) {
  if_else(p < 0.001, "p < 0.001", sprintf("p = %.3f", p))
}

# one scorer's scores with each recall's chain and generation, complete
# chains only. The pilot's recall codes (R01, R02, ...) are matched through
# the coding key, and the main study's codes (C03G2) say both
read_scores <- function(path) {
  scores <- read_csv(path, show_col_types = FALSE)
  scores <- if (pilot) {
    key <- read_csv(key_path, show_col_types = FALSE)
    left_join(scores, key, by = "recall")
  } else {
    # C[chain number]G[generation number]
    mutate(scores, chain = as.integer(substr(recall, 2, 3)),
           generation = as.integer(substr(recall, 5, 5)))
  }
  filter(scores, chain %in% complete_chains$chain)
}

# Claude is the primary scorer and Gemma the sensitivity check
scorer_paths <- c(Claude = claude_scores_path, Gemma = gemma_scores_path)
scores_by_model <- map(scorer_paths[file.exists(scorer_paths)], read_scores)

# each chain's social minus nonsocial difference, plus the four pairs
differences_by_model <- map(scores_by_model, chain_differences)

# the figures' panel title, counted so a pilot render shows its own number
# of chains
n_replication_chains <- n_distinct(scores_by_model$Claude$chain)
replication_label <- paste0("Replication (", n_replication_chains,
                            " chains)")
