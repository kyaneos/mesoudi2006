# The four pairwise comparisons (H2), each pairing a social material with a
# non-social one, on the original's data and on this study's (primary
# scorer), plus gossip vs social, which is reported descriptively. The report
# runs this code each time it renders using the "## ---- label ----" markers, after
# load_scores.R.

## ---- pairwise-tests ----
set.seed(2006) # the same flips on every render

# each pair's per-chain differences, from the original and from this study
original_pairs <- mutate(chain_difference(mesoudi), gossip_vs_social = gossip - social)
replication_pairs <- mutate(study_differences, gossip_vs_social = gossip - social)

# each pair is the same sign-flip test as the planned test, at the original's
# Bonferroni-corrected 0.01
pairs <- c(`Gossip vs individual` = "gossip_vs_individual",
           `Gossip vs physical` = "gossip_vs_physical",
           `Social vs individual` = "social_vs_individual",
           `Social vs physical` = "social_vs_physical",
           `Gossip vs social` = "gossip_vs_social")

tibble(Pair = names(pairs),
       `Original difference` = map_dbl(pairs, \(x) mean(original_pairs[[x]])),
       `Original p` = format_p(map_dbl(pairs, \(x) sign_flip_p(original_pairs[[x]]))),
       `Replication difference` = map_dbl(pairs, \(x) mean(replication_pairs[[x]])),
       `Replication p` = format_p(map_dbl(pairs, \(x) sign_flip_p(replication_pairs[[x]])))) |>
  knitr::kable(format = "latex", booktabs = TRUE, centering = FALSE, digits = 2,
               caption = paste("The four pairwise comparisons, each a sign-flip test",
                               "at alpha = 0.01, on the original's data and on this",
                               "study's. Gossip vs social is",
                               "reported descriptively."))
