library(dplyr)

source("analysis/helpers/agreement.R")

set.seed(20260809)

ordinal_levels <- c("Low", "Medium", "High")

llm_ordinal <- appraisals |>
  filter(llm_judgement %in% ordinal_levels) |>
  transmute(
    paper_id,
    domain,
    model,
    method,
    llm_judgement
  )

summarise_paired_ratings <- function(paired, n_boot = 1000) {
  interval <- bootstrap_pairwise_agreement(
    paired$rating_1,
    paired$rating_2,
    paired$paper_id,
    n_boot = n_boot
  )

  tibble(
    n_eligible = nrow(paired),
    exact_agreement_percent = 100 * mean(paired$rating_1 == paired$rating_2),
    exact_lower = unname(interval[["exact_lower"]]),
    exact_upper = unname(interval[["exact_upper"]]),
    quadratic_weighted_kappa = quadratic_weighted_kappa(
      paired$rating_1,
      paired$rating_2
    ),
    kappa_lower = unname(interval[["kappa_lower"]]),
    kappa_upper = unname(interval[["kappa_upper"]])
  )
}

pairwise_interrater <- function(data, rater_var, by_domain = FALSE, n_boot = 1000) {
  raters <- sort(unique(as.character(data[[rater_var]])))
  id_vars <- setdiff(c("paper_id", "domain", "model", "method"), rater_var)

  purrr::map_dfr(
    utils::combn(raters, 2, simplify = FALSE),
    function(pair) {
      left <- data |>
        filter(.data[[rater_var]] == pair[[1]]) |>
        select(all_of(id_vars), rating_1 = llm_judgement)
      right <- data |>
        filter(.data[[rater_var]] == pair[[2]]) |>
        select(all_of(id_vars), rating_2 = llm_judgement)
      paired <- inner_join(left, right, by = id_vars)

      pair_labels <- tibble(rater_1 = pair[[1]], rater_2 = pair[[2]])

      if (!by_domain) {
        return(bind_cols(pair_labels, summarise_paired_ratings(paired, n_boot)))
      }

      paired |>
        group_by(domain) |>
        group_modify(
          function(group, key) summarise_paired_ratings(group, n_boot)
        ) |>
        ungroup() |>
        mutate(
          rater_1 = pair[[1]],
          rater_2 = pair[[2]],
          .before = 1
        )
    }
  )
}

interrater_agreement_by_model_pair <- pairwise_interrater(
  llm_ordinal,
  "model"
)

interrater_agreement_by_method_pair <- pairwise_interrater(
  llm_ordinal,
  "method"
)

interrater_agreement_by_model_pair_domain <- pairwise_interrater(
  llm_ordinal,
  "model",
  by_domain = TRUE
)

interrater_agreement_by_method_pair_domain <- pairwise_interrater(
  llm_ordinal,
  "method",
  by_domain = TRUE
)

print(interrater_agreement_by_model_pair)
print(interrater_agreement_by_method_pair)
print(interrater_agreement_by_model_pair_domain)
print(interrater_agreement_by_method_pair_domain)

# Results draft (pairwise LLM agreement)
#
# Presentation: one short paragraph in the main text, one small pooled table
# in the appendix. Do not put the 42/21 domain rows in the main results.
#
# Models agree with each other more than with experts (exact ~56–70% vs 47.7%).
# Closest model pair: DeepSeek–GLM (70.3%); closest on QWK: Claude–GPT (0.61).
# Weakest: Claude–GLM (56.1%, QWK 0.46). Prompting: sequential and tree-guided
# are similar (74.4%, QWK 0.65). Question-scoring is the odd one out (~48–52%).
