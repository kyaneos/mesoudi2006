# Exploratory: first generation recall of each material here vs the original,
# to compare an online sample with the in-person original. The report runs each
# "## ---- label ----" chunk when it renders, after load_scores.R

## ---- g1-recall ----
# first generation recall of each material, here and in the original
g1_means <- bind_rows(
  mutate(filter(mesoudi, generation == 1), study = "Original"),
  mutate(filter(scores_by_model$Claude, generation == 1),
         study = "Replication")) |>
  group_by(study) |>
  summarize_materials()

# each study's mean over all four materials, for the text
g1_overall <- g1_means |>
  group_by(study) |>
  summarize(mean = mean(mean))

ggplot(g1_means, aes(x = material, y = mean, fill = study)) +
  geom_col(position = position_dodge(width = 0.7), width = 0.65) +
  geom_linerange(aes(ymin = mean - se, ymax = mean + se), linewidth = 1,
                 color = "grey25", position = position_dodge(width = 0.7)) +
  scale_fill_manual(values = c("grey70", "#C3DDF0"), name = NULL) +
  # Everyday social on two lines so the labels don't run together
  scale_x_discrete(labels = \(x) str_wrap(x, 10)) +
  labs(x = NULL, y = "Propositions recalled\nat generation 1")
