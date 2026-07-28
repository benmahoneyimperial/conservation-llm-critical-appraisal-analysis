library(dplyr)
library(readr)
library(stringr)

expert <- read_csv("data/expert_results.csv", show_col_types = FALSE) |>
  filter(Domain != "Overall") |>
  transmute(
    paper_id,
    domain = parse_number(Domain),
    review_code = `Review Code`,
    expert_judgement = recode(
      str_squish(score_trimmed),
      "Unclear" = "Medium",
      "not assessed" = NA_character_
    )
  )

appraisals <- read_csv("data/appraisals_long.csv", show_col_types = FALSE) |>
  mutate(
    judgement = str_squish(judgement),
    applicable = str_squish(applicable),
    llm_usable = if_else(
      method == "question_scoring",
      applicable == "no" | !is.na(score_0_10),
      !is.na(judgement)
    )
  ) |>
  left_join(expert, by = c("paper_id", "domain")) |>
  mutate(
    expert_ordinal_eligible = expert_judgement %in% c("Low", "Medium", "High"),
    direct_ordinal_eligible =
      method != "question_scoring" &
      judgement %in% c("Low", "Medium", "High") &
      expert_ordinal_eligible,
    question_scoring_ordinal_eligible =
      method == "question_scoring" &
      applicable == "yes" &
      llm_usable &
      expert_ordinal_eligible,
    agreement_direct = if_else(
      direct_ordinal_eligible,
      judgement == expert_judgement,
      NA
    )
  )

appraisals |>
  count(method, llm_usable) |>
  print(n = Inf)
