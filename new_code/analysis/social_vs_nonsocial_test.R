# The planned test (H1): each chain's social minus non-social difference,
# with a sign-flip test, for both scorers, and the figure that shows the
# difference by generation. The report runs this code each time it renders using the
# "## ---- label ----" markers, after load_scores.R.

## ---- social-vs-nonsocial-test ----
set.seed(2006) # the same flips on every render

imap(differences_by_model, \(differences, scorer) tibble(
  Scorer = scorer,
  Chains = nrow(differences),
  `Mean difference` = mean(differences$difference),
  `Chains above 0` = sum(differences$difference > 0),
  p = format_p(sign_flip_p(differences$difference)))) |>
  list_rbind() |>
  knitr::kable(format = "latex", booktabs = TRUE, centering = FALSE, digits = 3,
               caption = paste("The planned test: each chain's social minus",
                               "non-social difference, in propositions, with a",
                               "two-sided sign-flip test (5,000 flips, alpha = 0.05)."))

## ---- social-vs-nonsocial ----
# propositions recalled per social paragraph (gossip and social) and per
# non-social paragraph (individual and physical) at each generation, in the
# original and in this study with the primary scorer. The gap between the two
# lines is what the planned test measures
social_vs_nonsocial <- bind_rows(
  mutate(mesoudi, study = "Original (10 chains)"),
  mutate(scores_by_model$Claude, study = "Replication (20 chains)")) |>
  mutate(kind = if_else(material %in% c("gossip", "social"), "Social", "Non-social"),
         kind = factor(kind, levels = c("Social", "Non-social"))) |>
  # each chain's mean per kind at each generation, then the mean across chains
  summarize(score = mean(score), .by = c(study, chain, generation, kind)) |>
  summarize(mean = mean(score), se = sd(score) / sqrt(n()),
            .by = c(study, generation, kind))

ggplot(social_vs_nonsocial, aes(x = generation, y = mean, color = kind)) +
  geom_errorbar(aes(ymin = mean - se, ymax = mean + se), width = 0.1) +
  geom_line() +
  geom_point(size = 2) +
  facet_wrap(~study) +
  scale_color_manual(values = c(Social = "#1565C0", `Non-social` = "grey40"), name = NULL) +
  scale_x_continuous(breaks = 1:4, labels = paste0("G", 1:4)) +
  labs(x = "Generation", y = "Propositions recalled")
