# The planned test (H1): each chain's social minus nonsocial difference,
# with a sign-flip test, in the original and this study, and the figure that
# shows the difference by generation. The report runs this code each time it
# renders using the "## ---- label ----" markers, after load_scores.R.

## ---- social-vs-nonsocial-test ----
set.seed(2006) # the same flips on every render

# the original's chains first, then this study's with each model
h1_differences <- list(
  Original = chain_differences(mesoudi)$difference,
  Replication = differences_by_model$Claude$difference,
  `Replication (Gemma)` = differences_by_model$Gemma$difference)

# every p first, so the intervals don't change which random flips each
# p gets
p_values <- map_dbl(h1_differences, sign_flip_p)
intervals <- map(h1_differences, bootstrap_ci)

tibble(Data = names(h1_differences),
       Chains = map_int(h1_differences, length),
       `Mean difference` = map_dbl(h1_differences, mean),
       `95% CI` = map_chr(intervals, format_interval),
       `Chains above 0` = map_int(h1_differences,
                                  \(differences) sum(differences > 0)),
       p = format_p(p_values)) |>
  knitr::kable(
    format = "latex", booktabs = TRUE, centering = FALSE, digits = 2,
    caption = paste(
      "The planned test: each chain's social minus nonsocial difference,",
      "in propositions, with its bootstrapped 95\\% interval (10,000",
      "resamples of the chains) and a two-sided sign-flip test (5,000",
      "flips, alpha = 0.05). The original row uses the data of Mesoudi et",
      "al. (2006), and the Gemma row is the sensitivity check."))

## ---- social-vs-nonsocial ----
# propositions recalled per social paragraph (gossip and everyday social)
# and per nonsocial paragraph (individual and physical) at each generation,
# in the original and in this study with the primary scorer. The gap between
# the two lines is what the planned test measures

social_vs_nonsocial <- bind_rows(
  mutate(mesoudi, study = "Original (10 chains)"),
  mutate(scores_by_model$Claude, study = replication_label)) |>
  mutate(kind = if_else(material %in% c("gossip", "social"),
                        "Social", "Nonsocial"),
         kind = factor(kind, levels = c("Social", "Nonsocial"))) |>
  # each chain's mean per kind at each generation, then the mean across
  # chains
  group_by(study, chain, generation, kind) |>
  summarize(score = mean(score), .groups = "drop") |>
  group_by(study, generation, kind) |>
  summarize(mean = mean(score), se = sd(score) / sqrt(n()),
            .groups = "drop")

ggplot(social_vs_nonsocial, aes(x = generation, y = mean, color = kind)) +
  geom_errorbar(aes(ymin = mean - se, ymax = mean + se), width = 0.1) +
  geom_line() +
  geom_point(size = 2) +
  facet_wrap(~study) +
  scale_color_manual(
    values = c(Social = "#1565C0", Nonsocial = "grey40"),
    name = NULL) +
  scale_x_continuous(breaks = 1:4, labels = paste0("G", 1:4)) +
  labs(x = "Generation", y = "Propositions recalled")
