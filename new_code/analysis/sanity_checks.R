# Sanity checks for the Mesoudi, Whiten, and Dunbar (2006) Experiment 2
# replication. The report runs this code each time it renders, piece by
# piece, using the "## ---- label ----" markers.

## ---- writing-times ----
# writing time per participant: median, min, max
writing_times <- recalls |>
  summarize(median = median(recall_ms) / 1000,
            min = min(recall_ms) / 1000,
            max = max(recall_ms) / 1000)

writing_times |>
  knitr::kable(
    format = "latex", booktabs = TRUE, centering = FALSE, digits = 1,
    col.names = c("Median", "Min", "Max"),
    caption = "Seconds each participant spent writing their recall.")

## ---- words-per-generation ----
# recall length in words at each generation, checks that recalls shrink.
# Generation 0 is the original paragraphs
recall_lengths <- recalls |>
  mutate(words = count_words(recall_raw)) |>
  select(chain, generation, words)

original_lengths <- recalls |>
  filter(generation == 1) |>
  mutate(generation = 0, words = count_words(input_text)) |>
  select(chain, generation, words)

chain_lengths <- bind_rows(original_lengths, recall_lengths)

# the mean length at each generation, for the text
mean_words <- chain_lengths |>
  group_by(generation) |>
  summarize(words = mean(words))

# one shade of blue per chain, from light to dark, however many chains
n_chains <- n_distinct(chain_lengths$chain)
chain_blues <- colorRampPalette(c("#58A6D6", "#0B1F45"))(n_chains)

ggplot(chain_lengths, aes(x = generation, y = words)) +
  stat_summary(fun = mean, geom = "col", fill = "#C3DDF0", width = 0.6) +
  # one standard error of the mean, across recalls
  stat_summary(fun.data = mean_se, geom = "linerange",
               linewidth = 1, color = "grey25") +
  # see-through points so error bars show, fixed seed so points don't change
  # when rerendered
  geom_point(aes(color = factor(chain)), alpha = 0.6,
             position = position_jitter(width = 0.15, height = 0,
                                        seed = 1)) +
  scale_color_manual(values = chain_blues, guide = "none") +
  labs(x = "Generation (0 = original)", y = "Recall length (words)")

## ---- reading-pace ----
# reading speed per participant
read_screen_limit <- 400       # the fastest the read screen allows
typical_rate <- 238            # average adult silent reading
typical_range <- c(175, 300)   # where most adults fall

reading_speeds <- recalls |>
  # drops read_ms of 0 if reading time is not saved
  filter(read_ms > 0) |>
  mutate(words_read = count_words(input_text),
         wpm = words_read / (read_ms / 60000)) |>
  select(chain, generation, words_read, wpm)

# the reference lines and band, as tables so they get a legend
reference_lines <- tibble(rate = c(typical_rate, read_screen_limit),
                          line = c("Typical (238 wpm)",
                                   "Read screen limit (400 wpm)"))
band <- tibble(ymin = typical_range[1], ymax = typical_range[2],
               label = "Most adults\n(175-300 wpm)")

ggplot(reading_speeds, aes(x = generation, y = wpm)) +
  geom_rect(data = band,
            aes(xmin = -Inf, xmax = Inf, ymin = ymin, ymax = ymax,
                fill = label),
            inherit.aes = FALSE) +
  geom_hline(data = reference_lines,
             aes(yintercept = rate, linetype = line), color = "grey50") +
  # a fixed seed so the dots land in the same place every render
  geom_point(position = position_jitter(width = 0.1, height = 0, seed = 1),
             color = "#2A7CBE") +
  scale_fill_manual(values = "#E1EFF8", name = NULL) +
  scale_linetype_manual(values = c("dashed", "solid"), name = NULL) +
  labs(x = "Generation", y = "Reading speed (wpm)") +
  # line and band legends combined into one
  guides(linetype = guide_legend(order = 1),
         fill = guide_legend(order = 2)) +
  theme(legend.spacing.y = unit(0, "pt"),
        legend.margin = margin(0, 0, 0, 0))
