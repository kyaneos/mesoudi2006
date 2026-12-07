# An exploratory analysis of whether a paragraph's position in the reading
# order affects how much of it survives, which the balanced Latin square
# separates from material. The report runs this code each time it renders
# using the "## ---- label ----" markers, after load_scores.R.

## ---- recall-by-reading-pos ----
# which material each chain read in each position, from the app's four
# orders (whispers src/lib/materials.js). Each order is one row of a
# balanced Latin square
reading_orders <- tibble(
  order = rep(1:4, each = 4),
  position = rep(1:4, times = 4),
  material = c("gossip", "social", "physical", "individual",
               "social", "individual", "gossip", "physical",
               "individual", "physical", "social", "gossip",
               "physical", "gossip", "individual", "social"))

# each chain's mean score per reading position, across its four generations
position_means <- scores_by_model$Claude |>
  left_join(distinct(recalls, chain, order), by = "chain") |>
  left_join(reading_orders, by = c("order", "material")) |>
  group_by(chain, position) |>
  summarize(score = mean(score), .groups = "drop")

# the mean across chains at each position, for the text
position_averages <- position_means |>
  group_by(position) |>
  summarize(score = mean(score))

# same repeated-measures ANOVA as the original's, with position instead of
# material, chains as units and Greenhouse-Geisser corrected
position_model <- position_means |>
  mutate(position = factor(position)) |>
  afex::aov_ez(id = "chain", dv = "score", data = _, within = "position")
position_effect_size <- effectsize::eta_squared(position_model,
                                                alternative = "two.sided")

anova(position_model) |>
  as_tibble(rownames = "Effect") |>
  transmute(Effect = "Reading position",
            df = sprintf("%.1f, %.1f", `num Df`, `den Df`),
            F,
            eta = position_effect_size$Eta2_partial,
            eta_ci = format_ci(position_effect_size$CI_low,
                               position_effect_size$CI_high),
            p = format_p(`Pr(>F)`)) |>
  knitr::kable(
    format = "latex", booktabs = TRUE, centering = FALSE, digits = 2,
    col.names = c("Effect", "df", "F", "Partial eta sq.", "95% CI", "p"),
    caption = paste(
      "Whether a paragraph's position in the reading order affects recall,",
      "with chains as the units, Greenhouse-Geisser corrected."))

ggplot(position_means, aes(x = position, y = score)) +
  stat_summary(fun = mean, geom = "col", fill = "#C3DDF0", width = 0.6) +
  stat_summary(fun.data = mean_se, geom = "linerange",
               linewidth = 1, color = "grey25") +
  # see-through points, fixed seed so points don't change when rerendered
  geom_point(color = "#1565C0", alpha = 0.6,
             position = position_jitter(width = 0.15, height = 0,
                                        seed = 1)) +
  labs(x = "Position in the reading order", y = "Propositions recalled")
