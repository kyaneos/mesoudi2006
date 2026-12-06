# How the primary scorer was chosen, and the preregistered checks of the two
# LLM scorers against the hand coded third of the chains. The report runs
# this code each time it renders using the "## ---- label ----" markers,
# after load_scores.R has read the scores.

## ---- scorer-choice ----
# one model's runs on the original's recalls ("mesoudi") or this study's
# ("study"), one row per recall, run and proposition. As in the frozen
# scorer, a run that skipped a proposition counts as not present for it
read_runs <- function(recalls_scored, model) {
  runs_path <- here::here("data", paste0("llm_runs_", recalls_scored, "_",
                                         model, "-anon.csv"))
  read_csv(runs_path, show_col_types = FALSE) |>
    complete(recall, run, proposition, fill = list(present = FALSE))
}

# each model's answer for each proposition: the majority of its runs, as in
# the frozen scorer
majority_answers <- function(runs) {
  runs |>
    group_by(recall, proposition) |>
    summarize(model_present = mean(present) > 0.5, .groups = "drop")
}

# Mesoudi's own scores for his recalls, named the way the models name them
# (C03G2)
mesoudi_scores <- mesoudi |>
  mutate(recall = sprintf("C%02dG%d", chain, generation)) |>
  select(recall, material, score_hand = score)

# each model's paragraph scores on the original's recalls against
# Mesoudi's. Whichever agreed better became the primary scorer, before any
# main data were scored
scorer_choice <- map(c(Claude = "claude", Gemma = "gemma"), \(model) {
  read_runs("mesoudi", model) |>
    majority_answers() |>
    # the material is the proposition's name up to the _, e.g. gossip_9
    mutate(material = str_remove(proposition, "_\\d+")) |>
    count(recall, material, wt = model_present, name = "score_model")
}) |>
  list_rbind(names_to = "scorer") |>
  inner_join(mesoudi_scores, by = c("recall", "material")) |>
  group_by(scorer) |>
  summarize(
    r = cor(score_hand, score_model),
    icc_lower = irr::icc(cbind(score_hand, score_model), model = "twoway",
                         type = "agreement", unit = "single")$lbound)

scorer_choice |>
  knitr::kable(
    format = "latex", booktabs = TRUE, centering = FALSE, digits = 3,
    col.names = c("Scorer", "r", "ICC lower bound"),
    caption = paste(
      "Each scorer against Mesoudi's own scores on the original's 40",
      "recalls, before any main data were scored."))

## ---- scorer-validation-table ----
# each hand coded paragraph's score from the hand codes and from each model
hand_vs_model <- imap(scores_by_model, \(scores, scorer)
  inner_join(hand_scores, scores, by = c("chain", "generation", "material"),
             suffix = c("_hand", "_model")) |>
    mutate(scorer = scorer)) |>
  list_rbind()

# the preregistered limits, for when no second human coder is available:
# paragraph scores must correlate at least this well
min_r <- 0.90
# and the ICC's lower 95% bound must reach this
min_icc_lower <- 0.75
# a hand coded chain's difference can be off by this much
max_chain_gap <- 0.5

# how far each hand coded chain's social minus nonsocial difference moves
# when the model scores it instead of the hand codes
mean_chain_gap <- function(scores) {
  by_hand <- chain_differences(
    select(scores, chain, material, score = score_hand))
  by_model <- chain_differences(
    select(scores, chain, material, score = score_model))
  # the hand coded difference for each of the model's chains, in its order
  hand_matched <- by_hand$difference[match(by_model$chain, by_hand$chain)]
  mean(abs(by_model$difference - hand_matched))
}

# the mean social minus nonsocial difference of the hand coded chains, from
# one column of scores
mean_difference <- function(scores, column) {
  scores |>
    select(chain, material, score = all_of(column)) |>
    chain_differences() |>
    pull(difference) |>
    mean()
}

validation_table <- hand_vs_model |>
  group_by(scorer) |>
  summarize(
    r = cor(score_hand, score_model),
    # two-way, absolute agreement, single scores
    icc_lower = irr::icc(cbind(score_hand, score_model), model = "twoway",
                         type = "agreement", unit = "single")$lbound,
    # pick(everything()) hands over this scorer's rows as one table
    chain_gap = mean_chain_gap(pick(everything())),
    .groups = "drop") |>
  mutate(passes = r >= min_r & icc_lower >= min_icc_lower &
           chain_gap <= max_chain_gap,
         passes = if_else(passes, "yes", "no"))

validation_table |>
  knitr::kable(
    format = "latex", booktabs = TRUE, centering = FALSE, digits = 3,
    col.names = c("Scorer", "r (at least 0.90)",
                  "ICC lower bound (at least 0.75)",
                  "Mean chain gap (at most 0.5)", "Passes"),
    caption = paste(
      "Each scorer against the hand coded third of the chains, with the",
      "preregistered limits for when no second human coder is available."))

# the hand coded chains' mean social minus nonsocial difference, by hand
# and by each model
hand_coded_means <- hand_vs_model |>
  group_by(scorer) |>
  summarize(hand = mean_difference(pick(everything()), "score_hand"),
            model = mean_difference(pick(everything()), "score_model"))

## ---- social-minus-nonsocial-by-scorer ----
# each chain's H1 difference, from each model. Points on the dashed line
# are chains the two models agree on exactly
claude_vs_gemma <- inner_join(
  select(differences_by_model$Claude, chain, Claude = difference),
  select(differences_by_model$Gemma, chain, Gemma = difference),
  by = "chain")

ggplot(claude_vs_gemma, aes(x = Claude, y = Gemma)) +
  geom_abline(linetype = "dashed", color = "grey50") +
  geom_point(color = "#1565C0", alpha = 0.7, size = 2) +
  coord_equal() +
  labs(x = "Claude - social minus nonsocial",
       y = "Gemma - social minus nonsocial")

## ---- scorer-validation ----
# the same paragraphs as a scatter. Points on the dashed line are exact
# agreement
ggplot(hand_vs_model, aes(x = score_hand, y = score_model)) +
  geom_abline(linetype = "dashed", color = "grey50") +
  # a little jitter, since many paragraphs share the same pair of scores
  geom_point(color = "#1565C0", alpha = 0.5,
             position = position_jitter(width = 0.15, height = 0.15,
                                        seed = 1)) +
  facet_wrap(~scorer) +
  coord_equal() +
  labs(x = "Hand coded score", y = "Model score")

## ---- proposition-agreement ----
# the preregistered checks one proposition at a time: how often Claude's
# three runs gave the same answer, and Cohen's kappa between each model's
# answer and the hand codes
runs_by_model <- map(c(Claude = "claude", Gemma = "gemma"),
                     \(model) read_runs("study", model))

# the share of propositions where all three of Claude's runs agreed
claude_runs_agree <- runs_by_model$Claude |>
  group_by(recall, proposition) |>
  summarize(agree = n_distinct(present) == 1, .groups = "drop") |>
  pull(agree) |>
  mean()

model_answers <- runs_by_model |>
  map(majority_answers) |>
  list_rbind(names_to = "model")

# the hand codes one proposition at a time, with each recall named the way
# the models name it (C03G2), from the coders who coded anything
hand_answers <- hand_codes |>
  pivot_longer(any_of(rubric$point),
               names_to = "point", values_to = "present") |>
  group_by(coder) |>
  filter(sum(present == 1, na.rm = TRUE) > 0) |>
  ungroup() |>
  left_join(mutate(rubric, proposition = paste0(material, "_", number)) |>
              select(point, proposition),
            by = "point") |>
  left_join(select(key, recall, chain, generation), by = "recall") |>
  transmute(recall = sprintf("C%02dG%d", chain, generation), proposition,
            hand_present = present %in% 1)

proposition_table <- inner_join(hand_answers, model_answers,
                                by = c("recall", "proposition")) |>
  group_by(model) |>
  summarize(
    agreement = mean(hand_present == model_present),
    kappa = irr::kappa2(cbind(hand_present, model_present))$value) |>
  # Gemma ran once, so it has nothing to agree with
  mutate(runs_agree = if_else(model == "Claude",
                              sprintf("%.3f", claude_runs_agree),
                              "one run"),
         .after = model)

proposition_table |>
  knitr::kable(
    format = "latex", booktabs = TRUE, centering = FALSE, digits = 3,
    col.names = c("Model", "Runs agree with each other",
                  "Agreement with hand codes", "Cohen's kappa"),
    caption = paste(
      "Each model one proposition at a time, on the hand coded third of",
      "the chains: how often Claude's three runs gave the same answer, how",
      "often each model's answer matched the hand codes, and Cohen's",
      "kappa."))
