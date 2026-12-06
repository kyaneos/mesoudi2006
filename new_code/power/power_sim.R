# Power simulation for the Mesoudi, Whiten, and Dunbar (2006) Experiment 2
# replication. The report runs this code each time it renders, piece by
# piece, using the "## ---- label ----" markers. This file can also run on
# its own with Rscript power_sim.R (about a minute).

## ---- setup ----
library(tidyverse)
set.seed(240) # the same random numbers on every render

# blue gradient, darker for a bigger effect
sciminds_blue_gradient <- c("0.5" = "#A6D0EA", "0.75" = "#58A6D6",
                            "1" = "#2A7CBE")

theme_set(theme_gray(base_family = "mono") +
            theme(panel.background = element_rect(fill = "grey97")))

# Mesoudi's Experiment 2 data, pinned to one version
mesoudi_url <- paste0(
  "https://raw.githubusercontent.com/",
  "amesoudi/mesoudi_whiten_dunbar_2006/",
  "a27a5c3024d55c47d17b30e6cdea7dd28c24e9fc/",
  "mesoudi2006_exp2_data.csv")
mesoudi <- read_csv(mesoudi_url, show_col_types = FALSE) |>
  # propositions recalled correctly, out of 14
  rename(score = correct_recall)

## ---- chain-difference ----
# each chain's social minus nonsocial difference, plus the four pairs
chain_differences <- function(data) {
  data |>
    group_by(chain, material) |>
    summarize(score = mean(score), .groups = "drop") |>
    pivot_wider(names_from = material, values_from = score) |>
    mutate(difference = (gossip + social) / 2 - (individual + physical) / 2,
           gossip_vs_individual = gossip - individual,
           gossip_vs_physical = gossip - physical,
           social_vs_individual = social - individual,
           social_vs_physical = social - physical)
}

mesoudi_differences <- chain_differences(mesoudi)$difference

## ---- sign-flip ----
# if there's no effect, each chain's difference is as likely positive as
# negative, so flip the sign randomly many times and see how often the mean
# is as far from 0 as the real mean
sign_flip_p <- function(differences, n_flips = 5000) {
  n <- length(differences)
  # each row is one round of random signs, a + or - for every chain
  signs <- matrix(sample(c(-1, 1), n_flips * n, replace = TRUE),
                  nrow = n_flips)
  # multiplying gives every round's mean difference at once, which is much
  # faster than a loop that flips one round at a time
  flipped_means <- (signs %*% differences) / n
  # how many flipped means are as far from zero as the real one; the tiny
  # 1e-9 allowance keeps rounding error from missing exact ties
  n_as_extreme <- sum(abs(flipped_means) >= abs(mean(differences)) - 1e-9)
  # the real data is one more possible set of signs (none flipped), so it's
  # added to both counts: the flips (n_flips + 1) and the extreme ones,
  # since it is always as extreme as itself. This keeps p from ever being
  # exactly 0 (Phipson & Smyth, 2010)
  (n_as_extreme + 1) / (n_flips + 1)
}

mesoudi_planned_p <- sign_flip_p(mesoudi_differences)

## ---- bootstrap-effect ----
# the interval of a mean difference: resample the chains with replacement
# 10,000 times, and take the middle 95% (or another level) of the
# resampled means
bootstrap_ci <- function(differences, level = 0.95, n_boot = 10000) {
  boot_means <- map_dbl(1:n_boot,
                        \(i) mean(sample(differences, replace = TRUE)))
  each_tail <- (1 - level) / 2
  quantile(boot_means, c(each_tail, 1 - each_tail))
}

boot_ci <- bootstrap_ci(mesoudi_differences)
# the low end as a share of the original's effect
boot_low_share <- boot_ci[1] / mean(mesoudi_differences)

## ---- mesoudi-effects ----
# readable test names, in the order the tables and figure show them
test_labels <- c(difference = "Social vs nonsocial",
                 gossip_vs_individual = "Gossip vs individual",
                 gossip_vs_physical = "Gossip vs physical",
                 social_vs_individual = "Everyday social vs individual",
                 social_vs_physical = "Everyday social vs physical")

# the original's effect for each test: the mean and SD of its 10 chain
# differences, and the alpha it is tested at (0.01 for the pairs, the
# original's Bonferroni level)
mesoudi_effects <- chain_differences(mesoudi) |>
  # reshape table from wide to long, so one row per chain per test
  pivot_longer(difference:social_vs_physical,
               names_to = "test", values_to = "chain_difference") |>
  mutate(test = factor(test, levels = names(test_labels),
                       labels = test_labels)) |>
  group_by(test) |>
  summarize(mean = mean(chain_difference), sd = sd(chain_difference)) |>
  mutate(alpha = if_else(test == "Social vs nonsocial", 0.05, 0.01))

knitr::kable(
  mesoudi_effects,
  format = "latex", booktabs = TRUE, centering = FALSE,
  digits = 2,
  col.names = c("Test", "Mean difference", "SD", "Alpha"),
  caption = paste(
    "The original's effect for each test, from the data of Mesoudi et al.",
    "(2006): the mean and SD of the 10 chains' differences, in",
    "propositions, and the alpha each test is held to."))

## ---- one-experiment ----
# scorer noise, as a share of the true SD, assuming the scorer agrees with
# hand coding at r = 0.90, so measured and true differences correlate at
# r = 0.90
scorer_noise <- sqrt(1 / 0.90^2 - 1)

# one simulated study with n_chains chains: a p-value for each test. Each
# test gets its own simulated chains, which doesn't change any one test's
# power
one_experiment <- function(n_chains, effect_share) {
  map_dbl(1:nrow(mesoudi_effects), \(i) {
    this_mean <- effect_share * mesoudi_effects$mean[i]
    this_sd <- mesoudi_effects$sd[i]
    true_differences <- rnorm(n_chains, mean = this_mean, sd = this_sd)
    noise <- rnorm(n_chains, mean = 0, sd = this_sd * scorer_noise)
    measured_differences <- true_differences + noise
    # 1,000 flips keeps the render to about a minute
    sign_flip_p(measured_differences, n_flips = 1000)
  })
}

# power: the share of simulated studies that come out significant, for
# each test
estimate_power <- function(n_chains, effect_share, n_sims = 1000) {
  # one row per test, one column per simulated study, so each row is
  # compared with its own test's alpha
  p_values <- replicate(n_sims, one_experiment(n_chains, effect_share))
  tibble(test = mesoudi_effects$test,
         power = rowMeans(p_values < mesoudi_effects$alpha))
}

## ---- no-effect ----
# with no effect, each test should come out significant at about its alpha
estimate_power(n_chains = 20, effect_share = 0, n_sims = 2000) |>
  mutate(alpha = mesoudi_effects$alpha) |>
  knitr::kable(
    format = "latex", booktabs = TRUE, centering = FALSE, digits = 3,
    col.names = c("Test", "Share significant", "Alpha"),
    caption = paste(
      "With no effect built in, the share of 2,000 simulated studies of 20",
      "chains that came out significant for each test. Each share should",
      "be close to the test's alpha."))

## ---- power-sims ----
# 4 to 48 chains in steps of 4, so the reading orders balance
power_results <- expand_grid(n_chains = seq(4, 48, by = 4),
                             effect_share = c(1, 0.75, 0.5)) |>
  mutate(result = map2(n_chains, effect_share,
                       \(n, share) estimate_power(n, share))) |>
  unnest(result)

## ---- power-curve ----
ggplot(power_results,
       aes(x = n_chains, y = power, color = factor(effect_share))) +
  geom_hline(yintercept = 0.8, linetype = "dashed", color = "grey70") +
  geom_line(linewidth = 0.8) +
  facet_wrap(~test, nrow = 1, labeller = label_wrap_gen(width = 10)) +
  scale_x_continuous(breaks = c(12, 24, 36, 48)) +
  scale_color_manual(values = sciminds_blue_gradient,
                     labels = c("50%", "75%", "100%")) +
  labs(x = "Number of chains", y = "Power",
       color = "True effect\n(share of the\noriginal's)")

## ---- chains-needed ----
# the fewest chains that reach a power target, or "> 48" if none do
fewest_chains <- function(n_chains, power, target) {
  if (!any(power >= target)) return("> 48")
  as.character(min(n_chains[power >= target]))
}

# the fewest chains for 80%, 90% and 95% power, and the power at 20 chains
chains_table <- power_results |>
  group_by(test, effect_share) |>
  summarize(chains_for_80 = fewest_chains(n_chains, power, 0.80),
            chains_for_90 = fewest_chains(n_chains, power, 0.90),
            chains_for_95 = fewest_chains(n_chains, power, 0.95),
            power_at_20 = power[n_chains == 20],
            .groups = "drop") |>
  arrange(test, desc(effect_share))

# planned test at 20 chains and 75% of the effect
planned_power_at_20 <- power_results |>
  filter(test == "Social vs nonsocial", effect_share == 0.75,
         n_chains == 20) |>
  pull(power)

# and at 50% of the effect
planned_power_at_20_half <- power_results |>
  filter(test == "Social vs nonsocial", effect_share == 0.5,
         n_chains == 20) |>
  pull(power)

# the two social-paragraph pairs at 20 chains and 75% of the effect,
# averaged
social_pairs_at_20 <- power_results |>
  filter(test %in% c("Everyday social vs individual",
                     "Everyday social vs physical"),
         effect_share == 0.75, n_chains == 20) |>
  pull(power) |>
  mean()

# LaTeX reads a bare % in a caption as the start of a comment, so it's
# written \\%
knitr::kable(
  chains_table,
  format = "latex", booktabs = TRUE, centering = FALSE,
  digits = 2,
  # a small gap after every 3 rows, so each test's rows sit together
  linesep = c("", "", "\\addlinespace"),
  col.names = c("Test", "True effect", "80%", "90%", "95%",
                "Power at 20"),
  caption = paste(
    "The fewest chains, in steps of 4, that reach 80\\%, 90\\%, and 95\\%",
    "power for each test and true effect (as a share of the original's",
    "effect, from the data of Mesoudi et al., 2006), and the power at",
    "the planned 20 chains."))
