library(dplyr)
library(readr)
library(stringr)

source("analysis/helpers/agreement.R")
source("analysis/helpers/overall_scores.R")
source("analysis/helpers/plots.R")

expert_overall <- read_csv("data/expert_results.csv", show_col_types = FALSE) |>
  filter(Domain == "Overall") |>
  transmute(
    paper_id,
    expert_judgement = recode(
      str_squish(score_trimmed),
      "Unclear" = "Medium",
      "not assessed" = NA_character_
    )
  )

# The highest available ordinal domain judgement determines overall risk.
overall_appraisals <- appraisals |>
  group_by(paper_id, model, method) |>
  summarise(
    n_ordinal_domains = sum(llm_judgement %in% c("Low", "Medium", "High")),
    llm_judgement = highest_ordinal_judgement(llm_judgement),
    .groups = "drop"
  ) |>
  left_join(expert_overall, by = "paper_id") |>
  mutate(
    ordinal_eligible =
      expert_judgement %in% c("Low", "Medium", "High") &
      llm_judgement %in% c("Low", "Medium", "High"),
    agreement = if_else(
      ordinal_eligible,
      llm_judgement == expert_judgement,
      NA
    )
  )

set.seed(20260810)

overall_agreement_by_model <- summarise_agreement(
  filter(overall_appraisals, ordinal_eligible),
  group_vars = "model"
)

overall_agreement_by_model_method <- summarise_agreement(
  filter(overall_appraisals, ordinal_eligible),
  group_vars = c("model", "method")
)

overall_plot_kappa_by_model <- plot_kappa_bars(
  overall_agreement_by_model,
  x = "model",
  title = "Overall agreement with expert judgements by model"
)

overall_plot_kappa_by_model_method <- plot_kappa_bars(
  overall_agreement_by_model_method,
  x = "model",
  fill = "method",
  title = "Overall agreement with expert judgements by model and method"
)
