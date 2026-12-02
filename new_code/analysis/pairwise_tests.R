# The four pairwise comparisons (H2), each pairing a social material with a
# nonsocial one, on the original's data and on this study's (primary
# scorer), plus gossip vs everyday social, which is reported descriptively. The
# report runs this code each time it renders using the "## ---- label ----"
# markers, after load_scores.R.

## ---- pairwise-tests ----
set.seed(2006) # the same flips on every render

# each pair's per-chain differences, from the original and from this study
original_pairs <- chain_difference(mesoudi) |>
  mutate(gossip_vs_social = gossip - social)
replication_pairs <- study_differences |>
  mutate(gossip_vs_social = gossip - social)

# each pair is the same sign-flip test as the planned test, at the
# original's Bonferroni-corrected 0.01
pairs <- c(`Gossip vs individual` = "gossip_vs_individual",
           `Gossip vs physical` = "gossip_vs_physical",
           `Everyday social vs individual` = "social_vs_individual",
           `Everyday social vs physical` = "social_vs_physical",
           `Gossip vs everyday social` = "gossip_vs_social")

# every p before any interval, so adding the intervals didn't change which
# random flips each p got
original_p <- map_dbl(pairs, \(x) sign_flip_p(original_pairs[[x]]))
replication_p <- map_dbl(pairs, \(x) sign_flip_p(replication_pairs[[x]]))
# 99% intervals, to match the pairs' alpha of 0.01
original_ci <- map(pairs, \(x) {
  bootstrap_ci(original_pairs[[x]], level = 0.99)
})
replication_ci <- map(pairs, \(x) {
  bootstrap_ci(replication_pairs[[x]], level = 0.99)
})

tibble(
  Pair = names(pairs),
  original = map_dbl(pairs, \(x) mean(original_pairs[[x]])),
  original_ci = map_chr(original_ci, \(ci) format_ci(ci[1], ci[2])),
  original_p = format_p(original_p),
  replication = map_dbl(pairs, \(x) mean(replication_pairs[[x]])),
  replication_ci = map_chr(replication_ci, \(ci) format_ci(ci[1], ci[2])),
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
