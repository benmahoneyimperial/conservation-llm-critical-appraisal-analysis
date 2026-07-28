highest_ordinal_judgement <- function(judgements) {
  levels <- c("Low", "Medium", "High")
  ranks <- match(judgements, levels)

  if (all(is.na(ranks))) {
    return("Not applicable")
  }

  levels[max(ranks, na.rm = TRUE)]
}
