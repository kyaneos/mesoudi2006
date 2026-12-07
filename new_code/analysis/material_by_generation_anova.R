# The original's 4 (material) x 4 (generation) repeated-measures ANOVA, with
# chains as the units and without gender, run on the original's data and on
# this study's (primary scorer), the figure of all four materials by
# generation, and Mesoudi's multilevel model. The report runs this code
# each time it renders using the "## ---- label ----" markers, after
# load_scores.R.

## ---- material-by-generation-anova ----
# one study's ANOVA as table rows. Greenhouse-Geisser corrected by default,
# so df aren't whole numbers. Effect size is partial eta squared with a
# two-sided 95% CI
anova_rows <- function(scores, study) {
  anova_model <- scores |>
    mutate(generation = factor(generation)) |>
    afex::aov_ez(id = "chain", dv = "score", data = _,
                 within = c("material", "generation"))
  effect_sizes <- effectsize::eta_squared(anova_model,
                                          alternative = "two.sided")
  anova(anova_model) |>
    as_tibble(rownames = "Effect") |>
    transmute(Study = study,
              Effect = str_replace(str_to_sentence(Effect), ":", " x "),
              df = sprintf("%.1f, %.1f", `num Df`, `den Df`),
              F,
              eta = effect_sizes$Eta2_partial,
              eta_ci = format_ci(effect_sizes$CI_low, effect_sizes$CI_high),
              p = format_p(`Pr(>F)`))
}

anova_table <- bind_rows(anova_rows(mesoudi, "Original"),
                         anova_rows(scores_by_model$Claude, "Replication"))

anova_table |>
  knitr::kable(
    format = "latex", booktabs = TRUE, centering = FALSE, digits = 2,
    col.names = c("Study", "Effect", "df", "F", "Partial eta sq.",
                  "95% CI", "p"),
    caption = paste(
      "The original's material by generation ANOVA, with chains as the",
      "units, Greenhouse-Geisser corrected, on the original's data",
      "(Mesoudi et al., 2006) and on this study's."))

## ---- recall-by-gn ----
# propositions recalled per material at each generation, original
# (Mesoudi's Figure 4, redrawn) vs this study. Material is differentiated by
# color and shape, as noted in the legend. Social in color, nonsocial in
# black and grey
material_colors <- c(Gossip = "#1565C0", `Everyday social` = "#C62828",
                     Individual = "black", Physical = "#9E9E9E")
# slightly moves materials apart so error bars don't obstruct each other
dodge <- position_dodge(width = 0.15)

material_means <- bind_rows(
  mutate(mesoudi, study = "Original (10 chains)"),
  mutate(scores_by_model$Claude, study = replication_label)) |>
  group_by(study, generation) |>
  summarize_materials()

ggplot(material_means, aes(x = generation, y = mean,
                           color = material, shape = material)) +
  geom_errorbar(aes(ymin = mean - se, ymax = mean + se),
                width = 0.1, position = dodge) +
  geom_line(position = dodge) +
  geom_point(size = 2, position = dodge) +
  facet_wrap(~study) +
  scale_color_manual(values = material_colors, name = "Material") +
  # filled shapes, since the default plus is hard to see
  scale_shape_manual(values = c(16, 17, 15, 18), name = "Material") +
  scale_x_continuous(breaks = 1:4, labels = paste0("G", 1:4)) +
  labs(x = "Generation", y = "Propositions recalled")

## ---- multilevel-model ----
# Mesoudi's reanalysis (mesoudi2006_reanalysis.R in his repo) without
# gender: recall predicted by material and generation, with random
# intercepts for chain and for participant within chain, since recalls in
# the same chain aren't independent. Material's effect is a likelihood-ratio
# test of the model with vs without it
multilevel_row <- function(scores, study) {
  scores <- scores |>
    mutate(material = factor(material,
                             levels = c("gossip", "social",
                                        "individual", "physical")),
           generation = factor(generation),
           # one participant per chain and generation
           participant = paste(chain, generation))
  # Maximum Likelihood, as in Mesoudi's reanalysis, so the models with and
  # without material are scored on the same data. The default, Restricted
  # Maximum Likelihood, removes the fixed effects first, so models with
  # different fixed effects can't be compared
  with_material <- nlme::lme(score ~ material + generation, data = scores,
                             random = ~ 1 | chain / participant,
                             method = "ML")
  without_material <- nlme::lme(score ~ generation, data = scores,
                                random = ~ 1 | chain / participant,
                                method = "ML")
  comparison <- anova(without_material, with_material)
  # gossip is the baseline, so the social coefficient is everyday social
  # minus gossip
  social <- nlme::intervals(with_material, which = "fixed")$fixed[
    "materialsocial", ]
  tibble(Study = study,
         chi_sq = comparison$L.Ratio[2],
         p = format_p(comparison$`p-value`[2]),
         social_minus_gossip = social["est."],
         social_ci = format_ci(social["lower"], social["upper"]))
}

multilevel_table <- bind_rows(
  multilevel_row(mesoudi, "Original"),
  multilevel_row(scores_by_model$Claude, "Replication"))

multilevel_table |>
  knitr::kable(
    format = "latex", booktabs = TRUE, centering = FALSE, digits = 2,
    col.names = c("Study", "Material chi-sq (3 df)", "p",
                  "Everyday social - gossip", "95% CI"),
    caption = paste(
      "Mesoudi's multilevel model on the original's data (Mesoudi et al.,",
      "2006) and on this study's: the test of material, and the",
      "difference between everyday social and gossip in propositions."))
