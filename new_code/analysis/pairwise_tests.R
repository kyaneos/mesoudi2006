# The four pairwise comparisons (H2), each pairing a social material with a
# non-social one, with the primary scorer. The report runs this code live
# using the "## ---- label ----" markers, after load_scores.R.

## ---- pairwise-tests ----
set.seed(2006) # the same flips on every render

# each pair is the same sign-flip test as the planned test, on that pair's
# per-chain differences, at the original's Bonferroni-corrected 0.01
tibble(Pair = c("Gossip vs individual", "Gossip vs physical",
                "Social vs individual", "Social vs physical"),
       column = c("gossip_vs_individual", "gossip_vs_physical",
                  "social_vs_individual", "social_vs_physical")) |>
  mutate(`Mean difference` = map_dbl(column, \(x) mean(study_differences[[x]])),
         p = format_p(map_dbl(column, \(x) sign_flip_p(study_differences[[x]])))) |>
  select(-column) |>
  knitr::kable(format = "latex", booktabs = TRUE, centering = FALSE, digits = 3,
               caption = paste("The four pairwise comparisons with the Claude",
                               "scorer, each a sign-flip test at alpha = 0.01."))
