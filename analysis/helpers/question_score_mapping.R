map_question_scores <- function(score_0_10, applicable, low_max, medium_max) {
  dplyr::case_when(
    applicable == "no" ~ "Not applicable",
    is.na(score_0_10) ~ NA_character_,
    score_0_10 <= low_max ~ "Low",
    score_0_10 <= medium_max ~ "Medium",
    TRUE ~ "High"
  )
}
