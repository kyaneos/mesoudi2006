# An exploratory analysis of first-generation recall of each material here
# and in the original, to see how recall in an online sample compares with
# the in-person original. The report runs this code each time it renders
# using the "## ---- label ----" markers, after load_scores.R.

## ---- g1-recall ----
# first-generation recall of each material, here and in the original
first_generation <- bind_rows(
  mutate(filter(mesoudi, generation == 1), source = "Original"),
  mutate(filter(scores_by_model$Claude, generation == 1),
         source = "Replication")) |>
  summarize_materials(by = "source")

ggplot(first_generation, aes(x = material, y = mean, fill = source)) +
  geom_col(position = position_dodge(width = 0.7), width = 0.65) +
  geom_linerange(aes(ymin = mean - se, ymax = mean + se), linewidth = 1,
                 color = "grey25", position = position_dodge(width = 0.7)) +
  scale_fill_manual(values = c("grey70", "#C3DDF0"), name = NULL) +
  labs(x = NULL, y = "Propositions recalled\nat generation 1")
