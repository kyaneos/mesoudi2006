# The original's 4 (material) x 4 (generation) repeated-measures ANOVA, with
# chains as the units and without gender, run on the original's data and on
# this study's (primary scorer), and the figure of all four materials by
# generation. The report runs this code each time it renders using the
# "## ---- label ----" markers, after load_scores.R.

## ---- material-by-generation-anova ----
# one study's ANOVA as table rows. afex applies the Greenhouse-Geisser
# correction by default, which is why the df aren't whole numbers. Each
# effect's size is its partial eta squared, with a two-sided 95% interval
anova_rows <- function(scores, study) {
  model <- scores |>
    mutate(generation = factor(generation)) |>
    afex::aov_ez(id = "chain", dv = "score", data = _,
                 within = c("material", "generation"))
  sizes <- effectsize::eta_squared(model, alternative = "two.sided")
  anova(model) |>
    as_tibble(rownames = "Effect") |>
    transmute(Study = study,
              Effect = str_replace(str_to_sentence(Effect), ":", " x "),
              df = sprintf("%.1f, %.1f", `num Df`, `den Df`),
              F,
              eta = sizes$Eta2_partial,
              eta_ci = format_ci(sizes$CI_low, sizes$CI_high),
              p = format_p(`Pr(>F)`))
}

bind_rows(anova_rows(mesoudi, "Original"),
          anova_rows(scores_by_model$Claude, "Replication")) |>
  knitr::kable(
    format = "latex", booktabs = TRUE, centering = FALSE, digits = 2,
    col.names = c("Study", "Effect", "df", "F", "Partial eta sq.",
                  "95% CI", "p"),
    caption = paste(
      "The original's material by generation ANOVA, with chains as the",
      "units, Greenhouse-Geisser corrected, on the original's data",
      "(Mesoudi et al., 2006) and on this study's."))

## ---- recall-by-gn ----
# propositions recalled from each material at each generation, in the
# original (Mesoudi's Figure 4, redrawn) next to this study with the primary
# scorer. Each material gets its own color and shape, so they stay apart
# without color too. Social materials are in color (blue, red), nonsocial
# in black and grey
material_colors <- c(Gossip = "#1565C0", `Everyday social` = "#C62828",
                     Individual = "black", Physical = "#9E9E9E")
# nudges the four materials apart at each generation so the error bars don't
# overlap
dodge <- position_dodge(width = 0.15)

by_material <- bind_rows(
  mutate(mesoudi, study = "Original (10 chains)"),
  mutate(scores_by_model$Claude, study = "Replication (20 chains)")) |>
  summarize_materials(by = c("study", "generation"))

ggplot(by_material, aes(x = generation, y = mean,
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
