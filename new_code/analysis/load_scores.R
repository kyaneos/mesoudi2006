# Reads the frozen scorers' scores once, for every test and figure after it,
# and defines the two small tools they share. The report runs this code each time it renders
# using the "## ---- label ----" markers, after data_prep.R and power_sim.R

## ---- load-scores ----
# each material's mean score, with standard errors across chains, at each
# generation unless `by` names another column
summarize_materials <- function(scores, by = "generation") {
  scores |>
    mutate(material = factor(str_to_title(material),
                             levels = c("Gossip", "Social", "Individual", "Physical"))) |>
    summarize(mean = mean(score), se = sd(score) / sqrt(n()),
              .by = c(all_of(by), material))
}

# p-values for the tables. 5,000 flips can't show a p much below 1 in 5,000,
# so small ones print as < 0.001
format_p <- function(p) if_else(p < 0.001, "< 0.001", sprintf("%.3f", p))

# one scorer's scores with each recall's chain and generation, complete chains
# only. The pilot's recall codes (R01, R02, ...) are matched through the
# coding key, and the main study's codes (C03G2) say both
read_scores <- function(path) {
  scores <- read_csv(path, show_col_types = FALSE)
  scores <- if (pilot) {
    left_join(scores, read_csv(key_path, show_col_types = FALSE), by = "recall")
  } else {
    mutate(scores, chain = as.integer(substr(recall, 2, 3)),
           generation = as.integer(substr(recall, 5, 5)))
  }
  filter(scores, chain %in% complete$chain)
}

# Claude is the primary scorer and Gemma the sensitivity check
scorer_paths <- c(Claude = scores_path, Gemma = gemma_path)
scores_by_model <- map(scorer_paths[file.exists(scorer_paths)], read_scores)
# each chain's social minus non-social difference, plus the four pairs
differences_by_model <- map(scores_by_model, chain_difference)
study_differences <- differences_by_model$Claude
