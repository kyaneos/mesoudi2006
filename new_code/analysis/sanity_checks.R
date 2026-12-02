# Sanity checks for the Mesoudi, Whiten, and Dunbar (2006) Experiment 2
# replication: how long people spent writing, whether recalls shrink down
# the chain, and whether people actually read. The report runs this code
# each time it renders using the "## ---- label ----" markers, after
# data_prep.R's exclusions.

## ---- reading-times ----
# seconds each accepted participant spent writing their recall: the
# median, the fastest and the slowest. Reading time is in the reading speed
# plot below
recalls |>
  summarize(median = median(recall_ms) / 1000,
            min = min(recall_ms) / 1000,
            max = max(recall_ms) / 1000) |>
  knitr::kable(
    format = "latex", booktabs = TRUE, centering = FALSE, digits = 1,
    caption = "Seconds each participant spent writing their recall.")

## ---- words-per-generation ----
# recall length in words at each generation, to check that the chains shrink
# the story: a bar for each generation's mean with its standard error, and a
# point for each recall.
# The originals are generation 0
recall_lengths <- recalls |>
  mutate(words = str_count(recall_raw, "\\S+")) |>
  select(chain, generation, words)

originals <- recalls |>
  filter(generation == 1) |>
  mutate(generation = 0, words = str_count(input_text, "\\S+")) |>
  select(chain, generation, words)

chain_lengths <- bind_rows(originals, recall_lengths)

# one shade of blue per chain, from light to dark, however many chains
n_chains <- n_distinct(chain_lengths$chain)
chain_blues <- colorRampPalette(c("#58A6D6", "#0B1F45"))(n_chains)

ggplot(chain_lengths, aes(x = generation, y = words)) +
  stat_summary(fun = mean, geom = "col", fill = "#C3DDF0", width = 0.6) +
  # one standard error of the mean, across recalls
  stat_summary(fun.data = mean_se, geom = "linerange",
               linewidth = 1, color = "grey25") +
  # see-through points so the error bars show behind them, and a fixed seed
  # so the points land in the same place every render
  geom_point(aes(color = factor(chain)), alpha = 0.6,
             position = position_jitter(width = 0.15, height = 0,
                                        seed = 1)) +
  scale_color_manual(values = chain_blues, guide = "none") +
  labs(x = "Generation (0 = original)", y = "Recall length (words)")

## ---- reading-pace ----
# each person's reading speed, to check that people actually read. The
# dashed line is the read screen's minimum time, and the band and solid line
# are where most adults and the average adult read (Brysbaert, 2019)
reading <- recalls |>
  # a read_ms of 0 means the read screen's data never got saved (one
  # participant), not that they read instantly, so their speed is unknown
  filter(read_ms > 0) |>
  mutate(words_read = str_count(input_text, "\\S+"),
         wpm = words_read / (read_ms / 60000)) |>
  select(chain, generation, words_read, wpm)

app_floor <- 400                  # the fastest the read screen allows
typical_rate <- 238               # average adult silent reading
typical_range <- c(175, 300)      # where most adults fall

# the reference lines and band, as tables so they get a key
rates <- tibble(rate = c(typical_rate, app_floor),
                line = c("Typical (238 wpm)", "App floor (400 wpm)"))
band <- tibble(ymin = typical_range[1], ymax = typical_range[2],
               what = "Most adults\n(175-300 wpm)")

ggplot(reading, aes(x = generation, y = wpm)) +
  geom_rect(data = band,
            aes(xmin = -Inf, xmax = Inf, ymin = ymin, ymax = ymax,
                fill = what),
            inherit.aes = FALSE) +
  geom_hline(data = rates, aes(yintercept = rate, linetype = line),
             color = "grey50") +
  # a fixed seed so the dots land in the same place every render
  geom_point(position = position_jitter(width = 0.1, height = 0, seed = 1),
             color = "#2A7CBE") +
  scale_fill_manual(values = "#E1EFF8", name = NULL) +
  scale_linetype_manual(values = c("dashed", "solid"), name = NULL) +
  labs(x = "Generation", y = "Reading speed (wpm)") +
  # the line key and the band key stacked with no gap, as one key
  guides(linetype = guide_legend(order = 1),
         fill = guide_legend(order = 2)) +
  theme(legend.spacing.y = unit(0, "pt"),
        legend.margin = margin(0, 0, 0, 0))
