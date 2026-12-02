# The preregistered checks of the two LLM scorers against the hand-coded
# third of the chains. The report runs this code each time it renders using
# the "## ---- label ----" markers, after load_scores.R has read the scores.

## ---- scorer-validation-table ----
# each hand-coded paragraph's score from the hand codes and from each model
validation <- imap(scores_by_model, \(scores, scorer)
  inner_join(hand_scores, scores, by = c("chain", "generation", "material"),
             suffix = c("_hand", "_model")) |>
    mutate(scorer = scorer)) |>
  list_rbind()

# the preregistered limits, for when no second human coder is available
# paragraph scores must correlate at least this well
min_r <- 0.90
# and the ICC's lower 95% bound must reach this
min_icc_lower <- 0.75
# a hand-coded chain's difference can be off by this much
max_chain_gap <- 0.5

# how far each hand-coded chain's social minus nonsocial difference moves
# when the model scores it instead of the hand codes
chain_gap <- function(scores) {
  by_hand <- chain_difference(
    select(scores, chain, material, score = score_hand))
  by_model <- chain_difference(
    select(scores, chain, material, score = score_model))
  # the hand-coded difference for each of the model's chains, in its order
  hand_matched <- by_hand$difference[match(by_model$chain, by_hand$chain)]
  mean(abs(by_model$difference - hand_matched))
}

validation |>
  group_by(scorer) |>
  summarize(
    r = cor(score_hand, score_model),
    # two-way, absolute agreement, single scores
    icc_lower = irr::icc(cbind(score_hand, score_model), model = "twoway",
                         type = "agreement", unit = "single")$lbound,
    chain_gap = chain_gap(pick(everything())),
    .groups = "drop") |>
  mutate(passes = r >= min_r & icc_lower >= min_icc_lower &
           chain_gap <= max_chain_gap,
         passes = if_else(passes, "yes", "no")) |>
  knitr::kable(
    format = "latex", booktabs = TRUE, centering = FALSE, digits = 3,
    col.names = c("Scorer", "r (at least 0.90)",
                  "ICC lower bound (at least 0.75)",
                  "Mean chain gap (at most 0.5)", "Passes"),
    caption = paste(
      "Each scorer against the hand-coded third of the chains, with the",
      "preregistered limits for when no second human coder is available."))

## ---- social-minus-nonsocial-by-scorer ----
# the planned test's number for every chain, from each scorer. Points on the
# dashed line are chains the two scorers agree on exactly
by_scorer <- inner_join(
  select(differences_by_model$Claude, chain, Claude = difference),
  select(differences_by_model$Gemma, chain, Gemma = difference),
  by = "chain")

ggplot(by_scorer, aes(x = Claude, y = Gemma)) +
  geom_abline(linetype = "dashed", color = "grey50") +
  geom_point(color = "#1565C0", alpha = 0.7, size = 2) +
  coord_equal() +
  labs(x = "Claude - social minus nonsocial",
       y = "Gemma - social minus nonsocial")

## ---- scorer-validation ----
# the same paragraphs as a scatter. Points on the dashed line are exact
# agreement
ggplot(validation, aes(x = score_hand, y = score_model)) +
  geom_abline(linetype = "dashed", color = "grey50") +
  # a little jitter, since many paragraphs share the same pair of scores
  geom_point(color = "#1565C0", alpha = 0.5,
             position = position_jitter(width = 0.15, height = 0.15,
                                        seed = 1)) +
  facet_wrap(~scorer) +
  coord_equal() +
  labs(x = "Hand-coded score", y = "Model score")
