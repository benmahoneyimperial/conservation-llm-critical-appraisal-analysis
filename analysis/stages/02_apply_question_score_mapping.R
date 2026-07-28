library(dplyr)

source("analysis/helpers/question_score_mapping.R")

appraisals <- appraisals |>
  mutate(
    llm_judgement = case_when(
      method != "question_scoring" ~ judgement,
      TRUE ~ map_question_scores(
        score_0_10,
        applicable,
        low_max = 4,
        medium_max = 6
      )
    ),
    ordinal_eligible =
      expert_ordinal_eligible &
      llm_judgement %in% c("Low", "Medium", "High"),
    agreement = if_else(
      ordinal_eligible,
      llm_judgement == expert_judgement,
      NA
    )
  )
