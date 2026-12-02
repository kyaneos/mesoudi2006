# An exploratory analysis of whether a paragraph's position in the reading
# order affects how much of it survives, which the balanced Latin square
# separates from material. The report runs this code each time it renders
# using the "## ---- label ----" markers, after load_scores.R.

## ---- recall-by-reading-pos ----
# which material each chain read in each position, from the app's four
# orders (whispers src/lib/materials.js). Each order is one row of a
# balanced Latin square
orders <- tibble(
  order = rep(1:4, each = 4),
  position = rep(1:4, times = 4),
  material = c("gossip", "social", "physical", "individual",
               "social", "individual", "gossip", "physical",
               "individual", "physical", "social", "gossip",
               "physical", "gossip", "individual", "social"))

# each chain's mean score for the paragraph it read in each position, across
# its four generations
by_position <- scores_by_model$Claude |>
  left_join(distinct(recalls, chain, order), by = "chain") |>
  left_join(orders, by = c("order", "material")) |>
  group_by(chain, position) |>
  summarize(score = mean(score), .groups = "drop")

# does position matter? The same repeated-measures ANOVA as the original's,
# with chains as the units and Greenhouse-Geisser corrected
position_model <- by_position |>
  mutate(position = factor(position)) |>
  afex::aov_ez(id = "chain", dv = "score", data = _, within = "position")
position_eta <- effectsize::eta_squared(position_model,
                                        alternative = "two.sided")

anova(position_model) |>
  as_tibble(rownames = "Effect") |>
  transmute(Effect = "Reading position",
            df = sprintf("%.1f, %.1f", `num Df`, `den Df`),
            F,
            eta = position_eta$Eta2_partial,
            eta_ci = format_ci(position_eta$CI_low, position_eta$CI_high),
            p = format_p(`Pr(>F)`)) |>
  knitr::kable(
    format = "latex", booktabs = TRUE, centering = FALSE, digits = 2,
    col.names = c("Effect", "df", "F", "Partial eta sq.", "95% CI", "p"),
    caption = paste(
      "Whether a paragraph's position in the reading order affects recall,",
      "with chains as the units, Greenhouse-Geisser corrected."))

ggplot(by_position, aes(x = position, y = score)) +
  stat_summary(fun = mean, geom = "col", fill = "#C3DDF0", width = 0.6) +
  stat_summary(fun.data = mean_se, geom = "linerange",
               linewidth = 1, color = "grey25") +
  geom_point(color = "#1565C0", alpha = 0.6,
             position = position_jitter(width = 0.15, height = 0,
                                        seed = 1)) +
  labs(x = "Position in the reading order", y = "Propositions recalled")
