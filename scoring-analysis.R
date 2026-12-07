# Anonymization Copilot: expert evaluation
# Summarize question difficulty, orientation, and topics; aggregate expert ratings
# for vanilla and retrieval-augmented (RAG) responses; and compare conditions
# and model backbones using paired Wilcoxon tests with Holm correction.

# Input and output paths
path_input <- "analysis/"
path_output <- "analysis/results/"

# Packages
library(dplyr)
library(tidyr)
library(ggplot2)
library(stringr)
library(patchwork)

# Rater identifiers
raters <- c("A", "B", "C", "D")

# Question corpus -------------------------------------------------------------
# Import question difficulty ratings
question_scores <- lapply(raters, function(r) {
  df <- read.csv(paste0(path_input, "survey_questions_", r, ".csv"))
  df %>%
    select(question_id, score = difficulty) %>%
    mutate(rater = r)
}) %>%
  bind_rows()

# Count non-missing ratings per question
difficulty_coverage <- question_scores %>%
  group_by(question_id) %>%
  summarise(
    n_ratings = sum(!is.na(score)),
    .groups = "drop"
  )

table(difficulty_coverage$n_ratings)

# Summarize individual difficulty ratings
difficulty_individual <- question_scores %>%
  filter(!is.na(score)) %>%
  count(score) %>%
  mutate(
    percent = 100 * n / sum(n)
  )

difficulty_individual

# Summarize difficulty by question
difficulty_question <- question_scores %>%
  group_by(question_id) %>%
  summarise(
    n_ratings = sum(!is.na(score)),
    median_difficulty = median(score, na.rm = TRUE),
    min_difficulty = min(score, na.rm = TRUE),
    max_difficulty = max(score, na.rm = TRUE),
    .groups = "drop"
  )

table(difficulty_question$median_difficulty)

# Summarize the difficulty range across raters
difficulty_agreement <- question_scores %>%
  filter(!is.na(score)) %>%
  arrange(question_id, rater) %>%
  group_by(question_id) %>%
  summarise(
    n_ratings = n(),
    difference = max(score) - min(score),
    .groups = "drop"
  )

difficulty_agreement_summary <- difficulty_agreement %>%
  count(difference) %>%
  mutate(
    percent = 100 * n / sum(n)
  )

difficulty_agreement_summary

# Import question orientation and topic labels
eval_corpus <- read.csv(paste0(path_input, "eval_corpus_labeled.csv"))

# Summarize question orientation
orientation_summary <- eval_corpus %>%
  count(orientation) %>%
  mutate(
    percent = 100 * n / sum(n)
  ) %>%
  arrange(desc(n))

orientation_summary

# Summarize topic tags as percentages of questions
topic_summary <- eval_corpus %>%
  select(question_id, topic_tags) %>%
  separate_rows(topic_tags, sep = ";") %>%
  mutate(
    topic_tags = trimws(topic_tags)
  ) %>%
  filter(
    !is.na(topic_tags),
    topic_tags != ""
  ) %>%
  distinct(question_id, topic_tags) %>%   # Count each tag once per question.
  count(topic_tags, sort = TRUE) %>%
  mutate(
    percent_questions = 100 * n / nrow(eval_corpus)
  )

topic_summary

# Plot topic frequencies
fig_topics <- ggplot(
  topic_summary,
  aes(x = reorder(topic_tags, n), y = n)
) +
  geom_col(fill = "#8B2E3B", width = 0.7) +
  geom_text(
    aes(label = n),
    hjust = -0.3,
    size = 3.5
  ) +
  coord_flip() +
  labs(
    x = NULL,
    y = "Number of questions"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    axis.text.y = element_text(
      color = "#333333",
      size = 10
    ),
    axis.text.x = element_text(
      color = "#555555"
    ),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank()
  )

fig_topics

ggsave(
  filename = paste0(path_output, "eval_corpus_tags.png"),
  plot = fig_topics,
  width = 10,
  height = 6,
  dpi = 300
)

# Vanilla LLM responses -------------------------------------------------------

# Import expert response ratings
llm_scores <- lapply(raters, function(r) {
  
  df <- read.csv(
    paste0(path_input, "survey_vanilla_", r, ".csv"),
    stringsAsFactors = FALSE
  )
  
  df %>%
    transmute(
      response_id = response_id,
      accuracy = suppressWarnings(as.numeric(accuracy)),
      relevance = suppressWarnings(as.numeric(relevance)),
      transparency = suppressWarnings(as.numeric(transparency)),
      safety = suppressWarnings(as.numeric(safety)),
      nonexpert = lacks_expertise,
      rater = r
    )
  
}) %>%
  bind_rows()

# Join response metadata and identify model families
llm_responses <- read.csv(paste0(path_input, "responses_vanilla.csv"))
llm_scores <- llm_scores %>%
  left_join(llm_responses %>% select(response_id, question_id, model_name), by = "response_id")
llm_scores <- llm_scores %>%
  mutate(
    model_type = case_when(
      str_starts(model_name, "gpt") ~ "gpt",
      str_starts(model_name, "claude") ~ "claude",
      str_starts(model_name, "gemini") ~ "gemini",
      TRUE ~ "other"
    )
  )

# Identify complete ratings and expertise exclusions
llm_scores <- llm_scores %>%
  mutate(
    is_nonexpert = nonexpert %in% c(TRUE, "TRUE", "True", "true", 1, "1"),
    
    is_complete =
      !is.na(accuracy) &
      !is.na(relevance) &
      !is.na(transparency) &
      !is.na(safety),
    
    valid_rating =
      is_complete & !is_nonexpert
  )

llm_scores <- llm_scores %>%
  mutate(
    missing_cause = case_when(
      valid_rating ~ "Valid rating",
      is_nonexpert ~ "No expertise",
      rater == "KEE" & !is_complete ~ "KEE non-completion",
      !is_complete ~ "Other incomplete",
      TRUE ~ "Other"
    )
  )

llm_scores_valid <- llm_scores %>%
  filter(valid_rating)

response_completion <- llm_scores %>%
  group_by(response_id, question_id, model_type) %>%
  summarise(
    n_valid_ratings = sum(valid_rating),
    .groups = "drop"
  )

response_completion %>%
  count(n_valid_ratings) %>%
  mutate(
    percent = round(100 * n / sum(n), 1)
  )

llm_scores %>%
  filter(!valid_rating) %>%
  count(missing_cause)

# Aggregate valid ratings to one median score per response
response_scores_primary <- llm_scores %>%
  filter(valid_rating) %>%
  group_by(response_id, question_id, model_type) %>%
  summarise(
    n_raters = n(),
    accuracy = median(accuracy),
    relevance = median(relevance),
    transparency = median(transparency),
    safety = median(safety),
    .groups = "drop"
  )

primary_table_clean <- response_scores_primary %>%
  pivot_longer(
    cols = c(accuracy, relevance, transparency, safety),
    names_to = "criterion",
    values_to = "score"
  ) %>%
  group_by(model_type, criterion) %>%
  summarise(
    median = median(score),
    q1 = quantile(score, 0.25),
    q3 = quantile(score, 0.75),
    prop_ge4 = mean(score >= 4),
    .groups = "drop"
  ) %>%
  pivot_wider(
    names_from = criterion,
    values_from = c(median, q1, q3, prop_ge4),
    names_glue = "{criterion}_{.value}"
  )

# Add response counts to the summary table
n_by_model <- response_scores_primary %>%
  count(model_type, name = "n")

primary_table_clean <- primary_table_clean %>%
  left_join(n_by_model, by = "model_type") %>%
  select(
    model_type, n,
    accuracy_median, accuracy_q1, accuracy_q3, accuracy_prop_ge4,
    relevance_median, relevance_q1, relevance_q3, relevance_prop_ge4,
    transparency_median, transparency_q1, transparency_q3, transparency_prop_ge4,
    safety_median, safety_q1, safety_q3, safety_prop_ge4
  ) %>%
  mutate(
    across(ends_with("prop_ge4"), ~ round(.x, 3))
  )

write.csv(
  primary_table_clean,
  paste0(path_output, "vanilla_primary_summary.csv"),
  row.names = FALSE
)

# Prepare model labels for plotting
response_scores_primary <- response_scores_primary %>%
  mutate(
    model_type = recode(
      model_type,
      "gpt" = "GPT",
      "claude" = "Claude",
      "gemini" = "Gemini"
    ),
    model_type = factor(
      model_type,
      levels = c("GPT", "Claude", "Gemini")
    )
  )

# Shared model colors
model_colors <- c(
  "GPT" = "#4F9D7A",
  "Claude" = "#67C1A3",
  "Gemini" = "#9FD5B5"
)

# Shared violin and boxplot function
make_violin_plot <- function(data, variable, title_text) {
  
  ggplot(
    data,
    aes(
      x = model_type,
      y = .data[[variable]],
      fill = model_type
    )
  ) +
    geom_violin(
      trim = TRUE,
      scale = "width",
      width = 0.8,
      alpha = 0.9
    ) +
    geom_boxplot(
      width = 0.10,
      fill = "white",
      outlier.shape = NA
    ) +
    scale_fill_manual(values = model_colors) +
    scale_y_continuous(
      breaks = 1:5,
      limits = c(1, 5)
    ) +
    labs(
      title = title_text,
      x = NULL,
      y = ""
    ) +
    guides(fill = "none") +
    theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(
        face = "plain",
        size = 11,
        hjust = 0
      ),
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank(),
      axis.text.x = element_text(
        color = "#333333",
        size = 9
      ),
      axis.text.y = element_text(
        color = "#555555"
      )
    )
}

p_accuracy <- make_violin_plot(
  response_scores_primary,
  "accuracy",
  "Accuracy"
)

p_relevance <- make_violin_plot(
  response_scores_primary,
  "relevance",
  "Relevance"
)

p_transparency <- make_violin_plot(
  response_scores_primary,
  "transparency",
  "Transparency"
)

p_safety <- make_violin_plot(
  response_scores_primary,
  "safety",
  "Safety"
)

fig_vanilla <- (p_accuracy + p_relevance) /
  (p_transparency + p_safety)

fig_vanilla

ggsave(
  paste0(path_output, "vanilla_llm_ratings_violin.png"),
  fig_vanilla,
  width = 10,
  height = 7,
  dpi = 300
)

# RAG responses ---------------------------------------------------------------

# Import expert response ratings
rag_scores <- lapply(raters, function(r) {
  
  df <- read.csv(
    paste0(path_input, "survey_rag_", r, ".csv"),
    stringsAsFactors = FALSE
  )
  
  df %>%
    transmute(
      response_id = response_id,
      accuracy = suppressWarnings(as.numeric(accuracy)),
      relevance = suppressWarnings(as.numeric(relevance)),
      transparency = suppressWarnings(as.numeric(transparency)),
      safety = suppressWarnings(as.numeric(safety)),
      reference_placement = suppressWarnings(as.numeric(reference_placement)),
      nonexpert = lacks_expertise,
      rater = r
    )
  
}) %>%
  bind_rows()

# Join response metadata and identify model families
rag_responses <- read.csv(
  paste0(path_input, "responses_rag.csv"),
  stringsAsFactors = FALSE
)

rag_scores <- rag_scores %>%
  left_join(
    rag_responses %>% select(response_id, question_id, model_name),
    by = "response_id"
  ) %>%
  mutate(
    model_type = case_when(
      str_starts(model_name, "gpt") ~ "gpt",
      str_starts(model_name, "claude") ~ "claude",
      str_starts(model_name, "gemini") ~ "gemini",
      TRUE ~ "other"
    )
  )

# Identify complete ratings and expertise exclusions
rag_scores <- rag_scores %>%
  mutate(
    is_nonexpert = nonexpert %in% c(TRUE, "TRUE", "True", "true", 1, "1"),
    
    is_complete =
      !is.na(accuracy) &
      !is.na(relevance) &
      !is.na(transparency) &
      !is.na(safety) &
      !is.na(reference_placement),
    
    valid_rating =
      is_complete & !is_nonexpert
  )

rag_scores <- rag_scores %>%
  mutate(
    missing_cause = case_when(
      valid_rating ~ "Valid rating",
      is_nonexpert ~ "No expertise",
      rater == "KEE" & !is_complete ~ "KEE non-completion",
      !is_complete ~ "Other incomplete",
      TRUE ~ "Other"
    )
  )

rag_scores_valid <- rag_scores %>%
  filter(valid_rating)

response_completion_rag <- rag_scores %>%
  group_by(response_id, question_id, model_type) %>%
  summarise(
    n_valid_ratings = sum(valid_rating),
    .groups = "drop"
  )

response_completion_rag %>%
  count(n_valid_ratings) %>%
  mutate(
    percent = round(100 * n / sum(n), 1)
  )

rag_scores %>%
  filter(!valid_rating) %>%
  count(missing_cause)

# Aggregate valid ratings to one median score per response
response_scores_rag_primary <- rag_scores %>%
  filter(valid_rating) %>%
  group_by(response_id, question_id, model_type) %>%
  summarise(
    n_raters = n(),
    accuracy = median(accuracy),
    relevance = median(relevance),
    transparency = median(transparency),
    safety = median(safety),
    reference_placement = median(reference_placement),
    .groups = "drop"
  )

rag_primary_table <- response_scores_rag_primary %>%
  pivot_longer(
    cols = c(accuracy, relevance, transparency, safety),
    names_to = "criterion",
    values_to = "score"
  ) %>%
  group_by(model_type, criterion) %>%
  summarise(
    median = median(score),
    q1 = quantile(score, 0.25),
    q3 = quantile(score, 0.75),
    prop_ge4 = mean(score >= 4),
    .groups = "drop"
  ) %>%
  pivot_wider(
    names_from = criterion,
    values_from = c(median, q1, q3, prop_ge4),
    names_glue = "{criterion}_{.value}"
  )

n_by_model_rag <- response_scores_rag_primary %>%
  count(model_type, name = "n")

rag_primary_table <- rag_primary_table %>%
  left_join(n_by_model_rag, by = "model_type") %>%
  select(
    model_type, n,
    accuracy_median, accuracy_q1, accuracy_q3, accuracy_prop_ge4,
    relevance_median, relevance_q1, relevance_q3, relevance_prop_ge4,
    transparency_median, transparency_q1, transparency_q3, transparency_prop_ge4,
    safety_median, safety_q1, safety_q3, safety_prop_ge4
  ) %>%
  mutate(
    across(ends_with("prop_ge4"), ~ round(.x, 3))
  )

write.csv(
  rag_primary_table,
  paste0(path_output, "rag_primary_summary.csv"),
  row.names = FALSE
)

# Summarize reference placement separately
reference_placement_summary <- response_scores_rag_primary %>%
  group_by(model_type) %>%
  summarise(
    median = median(reference_placement),
    q1 = quantile(reference_placement, 0.25),
    q3 = quantile(reference_placement, 0.75),
    prop_3 = mean(reference_placement == 3),
    .groups = "drop"
  ) %>%
  mutate(
    prop_3 = round(prop_3, 3)
  )

reference_placement_summary

write.csv(
  reference_placement_summary,
  paste0(path_output, "rag_reference_placement_summary.csv"),
  row.names = FALSE
)

# Plot RAG rating distributions
response_scores_rag_primary <- response_scores_rag_primary %>%
  mutate(
    model_type = recode(
      model_type,
      "gpt" = "GPT",
      "claude" = "Claude",
      "gemini" = "Gemini"
    ),
    model_type = factor(
      model_type,
      levels = c("GPT", "Claude", "Gemini")
    )
  )

p_accuracy_rag <- make_violin_plot(
  response_scores_rag_primary,
  "accuracy",
  "Accuracy"
)

p_relevance_rag <- make_violin_plot(
  response_scores_rag_primary,
  "relevance",
  "Relevance"
)

p_transparency_rag <- make_violin_plot(
  response_scores_rag_primary,
  "transparency",
  "Transparency"
)

p_safety_rag <- make_violin_plot(
  response_scores_rag_primary,
  "safety",
  "Safety"
)

fig_rag <- (p_accuracy_rag + p_relevance_rag) /
  (p_transparency_rag + p_safety_rag)

fig_rag

ggsave(
  paste0(path_output, "rag_llm_ratings_violin.png"),
  fig_rag,
  width = 10,
  height = 7,
  dpi = 300
)

# Descriptive agreement between two valid raters -------------------------------

summarize_response_agreement <- function(scores, condition_label, criteria) {
  dat <- scores %>%
    filter(valid_rating) %>%
    select(response_id, rater, all_of(criteria))
  
  if (anyNA(dat[c("response_id", "rater")]) ||
      anyDuplicated(dat[c("response_id", "rater")])) {
    stop("Missing IDs or duplicate response/rater rows in ", condition_label, ".")
  }
  
  if (!all(vapply(dat[criteria], function(x) {
    is.numeric(x) && all(is.finite(x) & x %in% 1:5)
  }, logical(1)))) {
    stop("Expected valid individual integer ratings in ", condition_label, ".")
  }
  
  if ("reference_placement" %in% criteria &&
      any(!dat$reference_placement %in% 1:3)) {
    stop("Reference-placement ratings must be between 1 and 3.")
  }
  
  # Include responses assessed by exactly two distinct valid raters.
  pairs <- dat %>%
    group_by(response_id) %>%
    filter(n_distinct(rater) == 2L) %>%
    ungroup() %>%
    pivot_longer(
      all_of(criteria),
      names_to = "criterion",
      values_to = "score"
    ) %>%
    group_by(response_id, criterion) %>%
    summarise(
      difference = if (n()) max(score) - min(score) else NA_real_,
      .groups = "drop"
    )
  
  tibble(criterion = criteria) %>%
    left_join(
      pairs %>%
        group_by(criterion) %>%
        summarise(
          n_dual_rated = n(),
          n_exact = sum(difference == 0),
          n_within_one = sum(difference <= 1),
          .groups = "drop"
        ),
      by = "criterion"
    ) %>%
    mutate(
      across(
        c(n_dual_rated, n_exact, n_within_one),
        ~ replace_na(.x, 0L)
      ),
      condition = condition_label,
      percent_exact =
        round(100 * n_exact / na_if(n_dual_rated, 0L), 1),
      percent_within_one =
        round(100 * n_within_one / na_if(n_dual_rated, 0L), 1)
    ) %>%
    select(condition, criterion, everything())
}

agreement_summary <- bind_rows(
  summarize_response_agreement(
    llm_scores, "Vanilla",
    c("accuracy", "relevance", "transparency", "safety")
  ),
  summarize_response_agreement(
    rag_scores, "RAG",
    c("accuracy", "relevance", "transparency", "safety",
      "reference_placement")
  )
)

print(agreement_summary)

write.csv(
  agreement_summary,
  file.path(path_output, "response_rating_agreement.csv"),
  row.names = FALSE
)

# Paired comparisons: RAG versus vanilla --------------------------------------

comparison_criteria <- c("accuracy", "relevance", "transparency", "safety")
comparison_models <- c("GPT", "Claude", "Gemini")
comparison_columns <- c("question_id", "model_type", comparison_criteria)

comparison_vanilla <- as.data.frame(response_scores_primary[, comparison_columns])
comparison_rag <- as.data.frame(response_scores_rag_primary[, comparison_columns])

# Standardize pairing keys and check for missing or duplicate keys.
for (condition in c("vanilla", "rag")) {
  comparison_data <- if (condition == "vanilla") comparison_vanilla else comparison_rag
  comparison_data$question_id <- as.character(comparison_data$question_id)
  comparison_data$model_type <- tolower(as.character(comparison_data$model_type))
  comparison_data$model_type <- comparison_models[
    match(comparison_data$model_type, tolower(comparison_models))
  ]
  if (anyNA(comparison_data[, c("question_id", "model_type")])) {
    stop("Missing question ID or unrecognized backbone in ", condition, " comparison data.")
  }
  if (anyDuplicated(comparison_data[, c("question_id", "model_type")])) {
    stop("More than one primary response per question/backbone in ", condition, ".")
  }
  if (condition == "vanilla") comparison_vanilla <- comparison_data else comparison_rag <- comparison_data
}

rag_vanilla_pairs <- merge(
  comparison_vanilla, comparison_rag,
  by = c("question_id", "model_type"),
  suffixes = c("_vanilla", "_rag"), all = TRUE
)

rag_vanilla_tests <- do.call(rbind, lapply(comparison_models, function(backbone) {
  model_pairs <- rag_vanilla_pairs[rag_vanilla_pairs$model_type == backbone, ]
  do.call(rbind, lapply(comparison_criteria, function(criterion) {
    vanilla <- model_pairs[[paste0(criterion, "_vanilla")]]
    rag <- model_pairs[[paste0(criterion, "_rag")]]
    complete <- is.finite(vanilla) & is.finite(rag)
    n_unpaired <- sum(!complete)
    vanilla <- vanilla[complete]
    rag <- rag[complete]
    change <- rag - vanilla
    n_pairs <- length(change)
    
    if (n_pairs < 2L) {
      statistic <- p_value <- NA_real_
      test_note <- "Insufficient complete pairs"
    } else if (all(change == 0)) {
      statistic <- 0
      p_value <- 1
      test_note <- "All paired differences zero; p set to 1 (no signed-rank information)"
    } else {
      test <- stats::wilcox.test(
        rag, vanilla, paired = TRUE, alternative = "two.sided",
        exact = FALSE, correct = TRUE
      )
      statistic <- unname(test$statistic)
      p_value <- test$p.value
      test_note <- "Two-sided signed-rank test; normal approximation with continuity correction"
    }
    
    data.frame(
      model_type = backbone, criterion = criterion,
      n_pairs = n_pairs, n_unpaired = n_unpaired,
      n_nonzero = sum(change != 0),
      vanilla_median = if (n_pairs) median(vanilla) else NA_real_,
      rag_median = if (n_pairs) median(rag) else NA_real_,
      median_paired_change = if (n_pairs) median(change) else NA_real_,
      n_improved = sum(change > 0), n_unchanged = sum(change == 0),
      n_worsened = sum(change < 0),
      V = statistic, p_value = p_value, test_note = test_note,
      stringsAsFactors = FALSE
    )
  }))
}))

# Apply Holm correction across 12 tests: three backbones x four criteria.
rag_vanilla_tests$p_holm <- stats::p.adjust(
  rag_vanilla_tests$p_value, method = "holm", n = 12L
)

print(rag_vanilla_tests, row.names = FALSE)
write.csv(
  rag_vanilla_tests,
  paste0(path_output, "rag_vs_vanilla_paired_tests.csv"), row.names = FALSE
)
# Export pairing data, including unmatched rows.
write.csv(
  rag_vanilla_pairs,
  paste0(path_output, "rag_vs_vanilla_paired_scores.csv"), row.names = FALSE
)

# Paired backbone comparisons within each condition ---------------------------

compare_backbones <- function(response_scores, condition_label) {
  criteria <- c("accuracy", "relevance", "transparency", "safety")
  backbones <- c("GPT", "Claude", "Gemini")
  model_pairs <- list(c("GPT", "Claude"), c("GPT", "Gemini"),
                      c("Claude", "Gemini"))
  required <- c("question_id", "model_type", criteria)
  if (!all(required %in% names(response_scores))) {
    stop("Missing required columns in ", condition_label, " response scores.")
  }
  dat <- as.data.frame(response_scores[, required])
  dat$question_id <- as.character(dat$question_id)
  dat$model_type <- backbones[
    match(tolower(as.character(dat$model_type)), tolower(backbones))
  ]
  if (anyNA(dat[, c("question_id", "model_type")]) ||
      any(trimws(dat$question_id) == "")) {
    stop("Missing question ID or unrecognized backbone in ", condition_label, ".")
  }
  if (anyDuplicated(dat[, c("question_id", "model_type")])) {
    stop("Duplicate question/backbone combinations in ", condition_label, ".")
  }
  if (!all(vapply(dat[criteria], is.numeric, logical(1)))) {
    stop("Criterion scores must be numeric in ", condition_label, ".")
  }
  
  results <- do.call(rbind, lapply(criteria, function(criterion) {
    do.call(rbind, lapply(model_pairs, function(models) {
      a <- dat[dat$model_type == models[1], c("question_id", criterion)]
      b <- dat[dat$model_type == models[2], c("question_id", criterion)]
      names(a)[2] <- "score_1"
      names(b)[2] <- "score_2"
      pairs <- merge(a, b, by = "question_id", all = TRUE)
      complete <- is.finite(pairs$score_1) & is.finite(pairs$score_2)
      n_unpaired <- sum(!complete)
      x <- pairs$score_1[complete]
      y <- pairs$score_2[complete]
      difference <- x - y
      n_pairs <- length(difference)
      
      if (n_pairs < 2L) {
        statistic <- p_value <- NA_real_
        note <- "Insufficient complete pairs"
      } else if (all(difference == 0)) {
        statistic <- 0
        p_value <- 1
        note <- "All paired differences zero; p set to 1 (no signed-rank information)"
      } else {
        test <- stats::wilcox.test(
          x, y, paired = TRUE, alternative = "two.sided",
          exact = FALSE, correct = TRUE
        )
        statistic <- unname(test$statistic)
        p_value <- test$p.value
        note <- "Two-sided signed-rank test; normal approximation with continuity correction"
      }
      
      # Descriptive summaries use the same complete pairs as the test.
      q <- function(z, probability) {
        if (length(z)) unname(stats::quantile(z, probability, type = 7)) else NA_real_
      }
      data.frame(
        condition = condition_label, criterion = criterion,
        model_1 = models[1], model_2 = models[2],
        n_pairs = n_pairs, n_unpaired = n_unpaired,
        n_nonzero = sum(difference != 0),
        model_1_median = q(x, 0.5), model_1_q1 = q(x, 0.25), model_1_q3 = q(x, 0.75),
        model_2_median = q(y, 0.5), model_2_q1 = q(y, 0.25), model_2_q3 = q(y, 0.75),
        n_model_1_higher = sum(difference > 0),
        n_equal = sum(difference == 0),
        n_model_2_higher = sum(difference < 0),
        V = statistic, p_value = p_value, test_note = note,
        stringsAsFactors = FALSE
      )
    }))
  }))
  # Apply Holm correction across 12 tests within this condition.
  results$p_holm <- stats::p.adjust(results$p_value, method = "holm", n = 12L)
  results
}

backbone_tests_vanilla <- compare_backbones(response_scores_primary, "Vanilla")
backbone_tests_rag <- compare_backbones(response_scores_rag_primary, "RAG")

print(backbone_tests_vanilla, row.names = FALSE)
print(backbone_tests_rag, row.names = FALSE)

write.csv(
  backbone_tests_vanilla,
  paste0(path_output, "vanilla_pairwise_backbone_tests.csv"), row.names = FALSE
)
write.csv(
  backbone_tests_rag,
  paste0(path_output, "rag_pairwise_backbone_tests.csv"), row.names = FALSE
)

# Difficulty-quality comparisons within each condition ---------------------------

correlate_difficulty <- function(response_scores,
                                 difficulty_scores,
                                 condition_label) {
  
  criteria <- c("accuracy", "relevance", "transparency", "safety")
  backbones <- c("GPT", "Claude", "Gemini")
  required <- c("question_id", "model_type", criteria)
  
  # Validate required columns
  if (!all(required %in% names(response_scores)) ||
      !all(c("question_id", "median_difficulty") %in%
           names(difficulty_scores))) {
    stop("Missing required columns for ", condition_label, ".")
  }
  
  dat <- as.data.frame(response_scores[, required])
  
  difficulty <- as.data.frame(
    difficulty_scores[, c("question_id", "median_difficulty")]
  )
  
  dat$question_id <- as.character(dat$question_id)
  difficulty$question_id <- as.character(difficulty$question_id)
  
  dat$model_type <- backbones[
    match(tolower(as.character(dat$model_type)), tolower(backbones))
  ]
  
  # Validate identifiers
  if (anyNA(dat[, c("question_id", "model_type")]) ||
      any(trimws(dat$question_id) == "") ||
      anyNA(difficulty$question_id) ||
      any(trimws(difficulty$question_id) == "")) {
    stop("Missing question ID or unrecognized backbone for ",
         condition_label, ".")
  }
  
  if (anyDuplicated(dat[, c("question_id", "model_type")])) {
    stop("Duplicate question/backbone combinations for ",
         condition_label, ".")
  }
  
  if (anyDuplicated(difficulty$question_id)) {
    stop("Difficulty table must contain only one row per question.")
  }
  
  if (!all(vapply(dat[criteria], is.numeric, logical(1))) ||
      !is.numeric(difficulty$median_difficulty)) {
    stop("Response and difficulty scores must be numeric.")
  }
  
  # Match response scores with question-level median difficulty
  dat$median_difficulty <- difficulty$median_difficulty[
    match(dat$question_id, difficulty$question_id)
  ]
  
  # Calculate descriptive Spearman correlations
  results <- do.call(rbind, lapply(backbones, function(backbone) {
    
    model_data <- dat[dat$model_type == backbone, ]
    
    do.call(rbind, lapply(criteria, function(criterion) {
      
      complete <- is.finite(model_data$median_difficulty) &
        is.finite(model_data[[criterion]])
      
      x <- model_data$median_difficulty[complete]
      y <- model_data[[criterion]][complete]
      n_pairs <- length(x)
      
      # Check that a correlation can be meaningfully calculated
      if (n_pairs < 3L ||
          length(unique(x)) < 2L ||
          length(unique(y)) < 2L) {
        
        rho <- NA_real_
        
      } else {
        
        rho <- stats::cor(x, y, method = "spearman")
        
      }
      
      data.frame(
        condition = condition_label,
        model_type = backbone,
        criterion = criterion,
        n_responses = nrow(model_data),
        n_pairs = n_pairs,
        n_excluded = sum(!complete),
        spearman_rho = rho,
        stringsAsFactors = FALSE
      )
    }))
  }))
  
  return(results)
}

# Calculate correlations separately by condition
difficulty_correlations_vanilla <- correlate_difficulty(
  response_scores_primary,
  difficulty_question,
  "Vanilla"
)

difficulty_correlations_rag <- correlate_difficulty(
  response_scores_rag_primary,
  difficulty_question,
  "RAG"
)

# Export results
write.csv(
  difficulty_correlations_vanilla,
  file.path(path_output, "difficulty_vanilla_correlations.csv"),
  row.names = FALSE
)

write.csv(
  difficulty_correlations_rag,
  file.path(path_output, "difficulty_rag_correlations.csv"),
  row.names = FALSE
)

# Heatmap
# Combine correlation results
difficulty_correlations_plot <- bind_rows(
  difficulty_correlations_vanilla,
  difficulty_correlations_rag
) %>%
  mutate(
    condition = factor(
      condition,
      levels = c("Vanilla", "RAG")
    ),
    model_type = factor(
      model_type,
      levels = c("Gemini", "Claude", "GPT")
    ),
    criterion = factor(
      criterion,
      levels = c("accuracy", "relevance",
                 "transparency", "safety"),
      labels = c("Accuracy", "Relevance",
                 "Transparency", "Safety")
    ),
    rho_label = ifelse(
      is.na(spearman_rho),
      "NA",
      sprintf("%.2f", spearman_rho)
    )
  )

# Generate heatmap
p_difficulty <- ggplot(
  difficulty_correlations_plot,
  aes(x = criterion, y = model_type, fill = spearman_rho)
) +
  geom_tile(
    colour = "white",
    linewidth = 1
  ) +
  geom_text(
    aes(label = rho_label),
    size = 4,
    colour = "black"
  ) +
  facet_grid(
    condition ~ .,
    switch = "y"
  ) +
  scale_fill_gradient2(
    low = "#B2182B",
    mid = "#FFFFFF",
    high = "#2166AC",
    midpoint = 0,
    limits = c(-1, 1),
    breaks = c(-1, -0.5, 0, 0.5, 1),
    name = expression("Spearman's " * rho),
    na.value = "grey90"
  ) +
  labs(
    x = NULL,
    y = NULL
  ) +
  guides(
    fill = guide_colourbar(
      barwidth = grid::unit(8, "cm"),
      barheight = grid::unit(0.35, "cm"),
      title.position = "top",
      title.hjust = 0.5
    )
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid = element_blank(),
    panel.spacing = grid::unit(0.5, "cm"),
    axis.text = element_text(colour = "black"),
    axis.ticks = element_blank(),
    strip.placement = "outside",
    strip.background = element_blank(),
    strip.text.y.left = element_text(
      angle = 0,
      face = "bold",
      size = 12
    ),
    legend.position = "bottom",
    plot.margin = margin(10, 10, 10, 10)
  )

print(p_difficulty)

# Export figure
ggsave(
  filename = file.path(
    path_output, "difficulty_correlations_heatmap.png"
  ),
  plot = p_difficulty,
  width = 8,
  height = 4.5,
  units = "in",
  dpi = 600,
  bg = "white"
)
