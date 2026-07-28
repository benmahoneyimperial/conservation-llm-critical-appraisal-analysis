library(dplyr)
library(ggplot2)

rating_levels <- c("Low", "Medium", "High")

make_score_distribution <- function(data) {
  bind_rows(
    data |>
      transmute(assessor = "LLM", judgement = llm_judgement),
    data |>
      transmute(assessor = "Expert", judgement = expert_judgement)
  ) |>
    mutate(
      assessor = factor(assessor, levels = c("Expert", "LLM")),
      judgement = factor(judgement, levels = rating_levels)
    ) |>
    count(assessor, judgement, name = "n_assessments") |>
    group_by(assessor) |>
    mutate(percent = 100 * n_assessments / sum(n_assessments)) |>
    ungroup()
}

make_directional_disagreement <- function(data) {
  data |>
    mutate(
      expert_rating = match(expert_judgement, rating_levels),
      llm_rating = match(llm_judgement, rating_levels),
      rating_difference = llm_rating - expert_rating,
      difference_label = factor(
        rating_difference,
        levels = -2:2,
        labels = c("2 below", "1 below", "Match", "1 above", "2 above")
      )
    )
}

summarise_directional_disagreement <- function(data) {
  data |>
    count(rating_difference, difference_label, name = "n_assessments") |>
    mutate(percent = 100 * n_assessments / sum(n_assessments))
}

summarise_directional_disagreement_by <- function(data, group_variable) {
  data |>
    group_by(
      across(all_of(group_variable)),
      rating_difference,
      difference_label
    ) |>
    summarise(n_assessments = n(), .groups = "drop") |>
    group_by(across(all_of(group_variable))) |>
    mutate(percent = 100 * n_assessments / sum(n_assessments)) |>
    ungroup()
}

plot_score_distribution <- function(data) {
  ggplot(
    data,
    aes(x = judgement, y = percent, fill = assessor)
  ) +
    geom_col(
      position = "identity",
      width = 0.75,
      alpha = 0.55,
      colour = "white"
    ) +
    scale_fill_manual(
      values = c("Expert" = "#D55E00", "LLM" = "#0072B2")
    ) +
    scale_y_continuous(labels = function(x) paste0(x, "%")) +
    labs(
      x = "Risk-of-bias judgement",
      y = "Percentage of eligible assessments",
      fill = NULL
    ) +
    theme_classic()
}

make_directional_disagreement_plot <- function(data) {
  ggplot(
    data,
    aes(x = difference_label, y = n_assessments, fill = difference_label)
  ) +
    geom_col(width = 0.8, show.legend = FALSE) +
    scale_fill_manual(
      values = c(
        "2 below" = "#0072B2",
        "1 below" = "#56B4E9",
        "Match" = "#999999",
        "1 above" = "#E69F00",
        "2 above" = "#D55E00"
      )
    ) +
    labs(
      x = "LLM rating relative to expert rating",
      y = "Number of assessments"
    ) +
    theme_classic()
}

plot_grouped_directional_disagreement <- function(
  data,
  group_variable,
  group_title,
  colours,
  labels
) {
  ggplot(
    data,
    aes(
      x = difference_label,
      y = percent,
      colour = .data[[group_variable]]
    )
  ) +
    geom_point(size = 2.5) +
    scale_colour_manual(
      name = group_title,
      values = colours,
      labels = labels
    ) +
    scale_y_continuous(labels = function(x) paste0(x, "%")) +
    labs(
      x = "LLM rating relative to expert rating",
      y = "Percentage of eligible assessments"
    ) +
    theme_classic()
}

# Domain-level scores
domain_scores <- appraisals |>
  filter(ordinal_eligible)

domain_score_distribution <- make_score_distribution(domain_scores)

domain_directional_disagreement <- make_directional_disagreement(domain_scores)
domain_directional_disagreement_summary <- summarise_directional_disagreement(
  domain_directional_disagreement
)

domain_directional_disagreement_by_model <- summarise_directional_disagreement_by(
  domain_directional_disagreement,
  "model"
) |>
  mutate(
    model = factor(
      model,
      levels = c("claude-opus-5", "deepseek-v4-pro", "glm-5.2", "gpt-5.6-sol")
    )
  )

domain_directional_disagreement_by_method <- summarise_directional_disagreement_by(
  domain_directional_disagreement,
  "method"
) |>
  mutate(
    method = factor(
      method,
      levels = c("sequential", "tree_guided", "question_scoring")
    )
  )

plot_domain_score_distribution <- plot_score_distribution(
  domain_score_distribution
)
plot_domain_directional_disagreement <- make_directional_disagreement_plot(
  domain_directional_disagreement_summary
)
plot_domain_directional_disagreement_by_model <-
  plot_grouped_directional_disagreement(
    domain_directional_disagreement_by_model,
    group_variable = "model",
    group_title = "Model",
    colours = c(
      "claude-opus-5" = "#0072B2",
      "deepseek-v4-pro" = "#D55E00",
      "glm-5.2" = "#009E73",
      "gpt-5.6-sol" = "#CC79A7"
    ),
    labels = c(
      "claude-opus-5" = "Claude",
      "deepseek-v4-pro" = "DeepSeek",
      "glm-5.2" = "GLM",
      "gpt-5.6-sol" = "GPT"
    )
  )
plot_domain_directional_disagreement_by_method <-
  plot_grouped_directional_disagreement(
    domain_directional_disagreement_by_method,
    group_variable = "method",
    group_title = "Prompting strategy",
    colours = c(
      "sequential" = "#0072B2",
      "tree_guided" = "#D55E00",
      "question_scoring" = "#009E73"
    ),
    labels = c(
      "sequential" = "Sequential",
      "tree_guided" = "Tree-guided",
      "question_scoring" = "Question-scoring"
    )
  )

# Backward-compatible names for the original domain directional-disagreement output.
directional_disagreement <- domain_directional_disagreement
directional_disagreement_summary <- domain_directional_disagreement_summary
plot_directional_disagreement <- plot_domain_directional_disagreement

# Overall scores
overall_scores <- overall_appraisals |>
  filter(ordinal_eligible)

overall_score_distribution <- make_score_distribution(overall_scores)

overall_directional_disagreement <- make_directional_disagreement(overall_scores)
overall_directional_disagreement_summary <- summarise_directional_disagreement(
  overall_directional_disagreement
)

plot_overall_score_distribution <- plot_score_distribution(
  overall_score_distribution
)
plot_overall_directional_disagreement <- make_directional_disagreement_plot(
  overall_directional_disagreement_summary
)
