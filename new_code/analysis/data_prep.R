# Data preparation for the Mesoudi, Whiten, and Dunbar (2006) Experiment 2
# replication. The report runs each "## ---- label ----" chunk when it renders

## ---- import-data ----
# raw data are in the whispers PocketBase (lab login needed).
# make_anon_data.R writes the anonymized copies in data/ that this reads.
# here() builds each path from the repo's top folder so it works from
# anywhere
responses_path <- here::here("data", "responses-anon.csv")
responses <- if (file.exists(responses_path)) {
  read_csv(responses_path, show_col_types = FALSE)
} else {
  tibble()
}
# with no data file yet, the data chunks below are skipped
has_data <- nrow(responses) > 0

# the pilot's test rows or the main study rows, by the `pilot` switch
# at the top of the report
if (has_data) responses <- filter(responses, test == pilot)

# hand codes (the coding Google Sheet as an .xlsx) and the key linking each
# recall code to its chain. If the sheet isn't there yet the hand-codes
# chunk is skipped
which_data <- if (pilot) "pilot" else "study"
coded_path <- here::here("data", paste0("coded_", which_data, "-anon.xlsx"))
key_path <- here::here("data",
                       paste0("coding_key_", which_data, "-anon.csv"))
has_codes <- file.exists(coded_path)

# scores from score.py, one row per recall and paragraph. Claude is the
# primary scorer, Gemma the sensitivity check
claude_scores_path <- here::here(
  "data", paste0("llm_scores_", which_data, "_claude-anon.csv"))
gemma_scores_path <- here::here(
  "data", paste0("llm_scores_", which_data, "_gemma-anon.csv"))
has_scores <- has_data && file.exists(claude_scores_path)

## ---- exclusion-rules ----
# exclusion rules to check the app met exclusion criteria (whispers
# src/lib/server/gate.js and src/routes/api/finish/+server.js)
canary_word <- "erstwhile"  # the word the hidden note asks an AI to use
min_typed_share <- 0.5      # at least half as many keystrokes as characters
min_words <- 10             # nearly empty: under 10 words,
min_word_share <- 0.25      #   and under a quarter of the words it read
min_overlap <- 0.15         # off topic: under 15% of its long words are in
                            #   what it read

# words = runs of non-spaces, as the app counts them
count_words <- function(text) str_count(text, "\\S+")

# a text's 4+ letter words, which skips "the", "and", "was"
long_words <- function(text) {
  unique(str_extract_all(tolower(text), "[a-z]{4,}")[[1]])
}

# the rules, named as the app names them
rule_names <- c("canary", "not_typed", "outside_help",
                "near_empty", "off_topic", "instructed_response")

rule_results <- responses |>
  filter(status %in% c("passed", "excluded")) |>
  mutate(
    # clear fails: excluded, and the generation runs again
    canary = str_detect(tolower(recall_raw), canary_word),
    not_typed = large_insertions > 0 |
      keystrokes < min_typed_share * nchar(recall_raw),
    outside_help = outside_help %in% "Yes",
    # borderline: held until the recall is read
    near_empty = count_words(recall_raw) < min_words &
      count_words(recall_raw) < min_word_share * count_words(input_text),
    # a recall with no long words has nothing to compare: not off topic
    off_topic = coalesce(map2_dbl(recall_raw, input_text, \(recall, read)
      mean(long_words(recall) %in% long_words(read))) < min_overlap, FALSE),
    instructed_response = !instructed_passed
  )

# how many recalls each rule caught
rule_results |>
  summarize(across(all_of(rule_names), sum)) |>
  pivot_longer(everything(), names_to = "rule", values_to = "recalls") |>
  knitr::kable(
    format = "latex", booktabs = TRUE, centering = FALSE,
    col.names = c("Rule", "Recalls"),
    caption = paste(
      "Recalls caught by each exclusion rule. Canary, not typed and",
      "outside help excluded a recall; near empty, off topic and",
      "instructed response held it for review, except the chain 11 recall,",
      "which was excluded."))

# recalls caught breaking rules + app decisions
caught <- rule_results |>
  pivot_longer(all_of(rule_names),
               names_to = "rule", values_to = "caught") |>
  filter(caught) |>
  group_by(chain, generation, status) |>
  summarize(rules = paste(rule, collapse = ", "), .groups = "drop")
if (nrow(caught) > 0) {
  knitr::kable(
    caught,
    format = "latex", booktabs = TRUE, centering = FALSE,
    col.names = c("Chain", "Generation", "Outcome", "Caught by"),
    caption = "Each recall a rule caught, and what happened to it.")
}

## ---- exclusions ----
# fate of each recall
recall_outcomes <- responses |>
  # someone who arrived with no open slot never saw the task, so they aren't
  # counted as a participant
  filter(status != "no_slot") |>
  mutate(outcome = case_when(
    status == "excluded" ~ paste("excluded:", exclude_reason),
    status == "passed" & !is.na(flags) ~
      paste("passed after review:", str_replace_all(flags, ";", ", ")),
    status == "abandoned" ~ "left or timed out",
    .default = status
  ))

recall_outcomes |>
  count(outcome, name = "recalls") |>
  knitr::kable(
    format = "latex", booktabs = TRUE, centering = FALSE,
    col.names = c("Outcome", "Recalls"),
    caption = paste(
      "What happened to each recall. Excluded recalls and the one whose",
      "participant left were rerun with a new participant. The participant",
      "who timed out retook the same generation."))

# only accepted recalls go on to scoring
recalls <- filter(responses, status == "passed")

## ---- complete-chains ----
# restricts analysis to complete chains (four generations)
complete_chains <- count(recalls, chain) |> filter(n == 4)
recalls <- filter(recalls, chain %in% complete_chains$chain)

## ---- demographics ----
# who took part, from the accepted participants' final questions
ages <- recalls$age
gender_counts <- table(recalls$gender)
english_counts <- table(recalls$english_fluency)
# chains that read each of the four orders
chains_per_order <- table(distinct(recalls, chain, order)$order)

## ---- asserts ----
# rules the prepared data must follow. If one breaks, the render stops
chain_generations <- recalls |>
  group_by(chain) |>
  summarize(generations = paste(sort(generation), collapse = ""),
            .groups = "drop")
assertthat::assert_that(all(chain_generations$generations == "1234"),
  msg = "a complete chain doesn't have exactly generations 1 to 4")

# each recall next to the one its chain passed on just before it
handoffs <- recalls |>
  arrange(chain, generation) |>
  group_by(chain) |>
  mutate(passed_on = lag(recall_passed)) |>
  ungroup() |>
  filter(generation > 1)
assertthat::assert_that(all(handoffs$input_text == handoffs$passed_on),
  msg = "a generation didn't read what the one before it passed on")

## ---- hand-codes ----
# rubric tab: each proposition column and its material. The material is
# only on the first row of each block of 14, so fill() copies it down
rubric <- readxl::read_excel(coded_path, "rubric") |> fill(material)
key <- read_csv(key_path, show_col_types = FALSE)

# every tab except the rubric is one coder: one row per recall, one column
# per proposition, 1 if present and blank if not
coders <- setdiff(readxl::excel_sheets(coded_path), "rubric")
hand_codes <- map(coders, \(coder) {
  mutate(readxl::read_excel(coded_path, coder), coder = coder)
}) |>
  list_rbind()

# each coder's score per recall and paragraph: how many of its 14
# propositions were marked present, with the recall's chain and generation
hand_scores <- hand_codes |>
  pivot_longer(any_of(rubric$point),
               names_to = "point", values_to = "present") |>
  left_join(select(rubric, point, material), by = "point") |>
  group_by(coder, recall, material) |>
  summarize(score = sum(present == 1, na.rm = TRUE), .groups = "drop") |>
  # skip tabs nobody has coded yet, since blank cells would count as zeros
  group_by(coder) |>
  filter(sum(score) > 0) |>
  ungroup() |>
  left_join(select(key, recall, chain, generation), by = "recall")
