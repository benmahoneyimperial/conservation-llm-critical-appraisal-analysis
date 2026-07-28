library(dplyr)

# Table 1, Panel A: domain-level agreement by model.
table_1_domain <- agreement_by_model |>
  transmute(
    Model = model,
    `Eligible assessments` = n_eligible,
    `Exact agreement (%)` = round(exact_agreement_percent, 1),
    QWK = round(quadratic_weighted_kappa, 3),
    `QWK 95% CI lower` = round(kappa_lower, 3),
    `QWK 95% CI upper` = round(kappa_upper, 3)
  )

# Table 1, Panel B: overall-score agreement by model.
table_1_overall <- overall_agreement_by_model |>
  transmute(
    Model = model,
    `Eligible assessments` = n_eligible,
    `Exact agreement (%)` = round(exact_agreement_percent, 1),
    QWK = round(quadratic_weighted_kappa, 3),
    `QWK 95% CI lower` = round(kappa_lower, 3),
    `QWK 95% CI upper` = round(kappa_upper, 3)
  )

# Table 2: sensitivity of question-scoring agreement to score boundaries.
table_2 <- threshold_sensitivity |>
  transmute(
    `Score boundaries` = boundaries,
    `Eligible assessments` = n_eligible,
    Recategorised = n_recategorised,
    `Exact agreement (%)` = round(exact_agreement_percent, 1),
    QWK = round(quadratic_weighted_kappa, 3)
  )

table_3_model <- model_marginal_agreement |>
  transmute(
    Model = model,
    `Adjusted agreement (%)` = round(100 * prob, 1),
    `95% CI lower` = round(100 * asymp.LCL, 1),
    `95% CI upper` = round(100 * asymp.UCL, 1)
  )

table_3_model_method <- model_method_marginal_agreement |>
  transmute(
    Model = model,
    `Prompting strategy` = method,
    `Adjusted agreement (%)` = round(100 * prob, 1),
    `95% CI lower` = round(100 * asymp.LCL, 1),
    `95% CI upper` = round(100 * asymp.UCL, 1)
  )

table_3_domain <- domain_marginal_agreement |>
  transmute(
    `Bias domain` = domain,
    `Adjusted agreement (%)` = round(100 * prob, 1),
    `95% CI lower` = round(100 * asymp.LCL, 1),
    `95% CI upper` = round(100 * asymp.UCL, 1)
  )

interaction_p_value <- model_method_interaction_tests$p.value[
  model_method_interaction_tests$`model term` == "model:method"
]

table_3_note <- paste0(
  "Adjusted for bias domain; random intercepts for paper and paper-domain. ",
  "Model x prompting-strategy interaction: p ",
  if_else(
    interaction_p_value < 0.0001,
    "< .0001",
    paste0("= ", formatC(interaction_p_value, format = "f", digits = 4))
  ),
  "."
)

print(table_1_domain)
print(table_1_overall)
print(table_2)
print(table_3_model)
print(table_3_model_method)
print(table_3_domain)
cat(table_3_note, "\n")

table_a7_glmm_summary_review_adjusted <- broom.mixed::tidy(
  agreement_glmm_review_adjusted,
  conf.int = TRUE
)

dir.create("analysis/out/tables", recursive = TRUE, showWarnings = FALSE)
readr::write_csv(
  table_a7_glmm_summary_review_adjusted,
  "analysis/out/tables/table_a7_glmm_summary_review_adjusted.csv"
)
print(table_a7_glmm_summary_review_adjusted)
