# The four pairwise comparisons (H2), each pairing a social material with a
# nonsocial one, on the original's data and on this study's (primary
# scorer), plus gossip vs everyday social, which is reported descriptively.
# The report runs this code each time it renders using the
# "## ---- label ----" markers, after load_scores.R.

## ---- pairwise-tests ----
set.seed(2006) # the same flips on every render

# each pair's per-chain differences, from the original and from this study
mesoudi_pairs <- chain_differences(mesoudi) |>
  mutate(gossip_vs_social = gossip - social)
replication_pairs <- differences_by_model$Claude |>
  mutate(gossip_vs_social = gossip - social)

# each pair is the same sign-flip test as H1, at the original's
# Bonferroni-corrected 0.01. The names are the table's, the values the
# columns they come from
pair_columns <- c(`Gossip vs individual` = "gossip_vs_individual",
                  `Gossip vs physical` = "gossip_vs_physical",
                  `Everyday social vs individual` = "social_vs_individual",
                  `Everyday social vs physical` = "social_vs_physical",
                  `Gossip vs everyday social` = "gossip_vs_social")

# every p first, so the intervals don't change which random flips each
# p gets
mesoudi_p <- map_dbl(mesoudi_pairs[pair_columns], sign_flip_p)
replication_p <- map_dbl(replication_pairs[pair_columns], sign_flip_p)
# 99% intervals, to match the pairs' alpha of 0.01
ci_99 <- \(differences) bootstrap_ci(differences, level = 0.99)
mesoudi_ci <- map(mesoudi_pairs[pair_columns], ci_99)
replication_ci <- map(replication_pairs[pair_columns], ci_99)

tibble(
  Pair = names(pair_columns),
  mesoudi = map_dbl(mesoudi_pairs[pair_columns], mean),
  mesoudi_ci = map_chr(mesoudi_ci, format_interval),
  mesoudi_p = format_p(mesoudi_p),
  replication = map_dbl(replication_pairs[pair_columns], mean),
  replication_ci = map_chr(replication_ci, format_interval),
  replication_p = format_p(replication_p)) |>
  knitr::kable(
    format = "latex", booktabs = TRUE, centering = FALSE, digits = 2,
    col.names = c("Pair", "Original", "99% CI", "p",
                  "Replication", "99% CI", "p"),
    caption = paste(
      "The four pairwise comparisons, each a sign-flip test at alpha =",
      "0.01, on the original's data (Mesoudi et al., 2006) and on this",
      "study's: the mean difference in propositions, its bootstrapped",
      "99\\% interval, and p. The intervals are bootstrapped and can",
      "disagree with the sign-flip test near the threshold. Gossip vs",
      "everyday social is reported descriptively."))
