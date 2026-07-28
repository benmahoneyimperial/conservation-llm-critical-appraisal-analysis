library(dplyr)
library(lme4)
library(emmeans)

source("analysis/helpers/models.R")

# Keep only rows with an ordinal expert-LLM comparison.
glmm_data <- appraisals |>
  filter(ordinal_eligible) |>
  transmute(
    agreement = as.integer(agreement),
    model = factor(model),
    method = factor(
      method,
      levels = c("sequential", "tree_guided", "question_scoring")
    ),
    domain = factor(domain),
    review_code = factor(review_code),
    paper_id = factor(paper_id)
  )

# Compare paper-level clustering with the fuller paper-domain structure.
agreement_glmm_paper_only <- glmer(
  agreement ~ model * method + domain + (1 | paper_id),
  data = glmm_data,
  family = binomial
)

agreement_glmm_full <- glmer(
  agreement ~ model * method + domain +
    (1 | paper_id) + (1 | paper_id:domain),
  data = glmm_data,
  family = binomial
)

random_structure_comparison <- compare_random_structures(
  agreement_glmm_paper_only,
  agreement_glmm_full
)

print(random_structure_comparison)

# Use the full random-effects structure for all reported results.
agreement_glmm <- agreement_glmm_full

random_effect_variances <- as.data.frame(VarCorr(agreement_glmm)) |>
  filter(is.na(var2)) |>
  transmute(
    random_effect = recode(
      grp,
      "paper_id" = "Paper",
      "paper_id:domain" = "Paper-by-domain"
    ),
    variance = vcov,
    standard_deviation = sdcor
  )

print(random_effect_variances)

# Sensitivity analysis: adjust for systematic differences between source reviews.
agreement_glmm_review_adjusted <- glmer(
  agreement ~ model * method + domain + review_code +
    (1 | paper_id) + (1 | paper_id:domain),
  data = glmm_data,
  family = binomial
)

# Fixed-effect coefficients are on the log-odds scale.
model_coefficients <- summary(agreement_glmm)$coefficients
print(model_coefficients)

# Adjusted agreement probabilities for each model, method, and domain.
model_marginal_agreement <- as.data.frame(
  emmeans(agreement_glmm, ~ model, type = "response")
)

method_marginal_agreement <- as.data.frame(
  emmeans(agreement_glmm, ~ method, type = "response")
)

domain_marginal_agreement <- as.data.frame(
  emmeans(agreement_glmm, ~ domain, type = "response")
)

model_method_marginal_agreement <- as.data.frame(
  emmeans(agreement_glmm, ~ model * method, type = "response")
)

# Pairwise adjusted model and method comparisons.
model_contrasts <- as.data.frame(
  pairs(emmeans(agreement_glmm, ~ model), type = "response")
)

method_contrasts <- as.data.frame(
  pairs(emmeans(agreement_glmm, ~ method), type = "response")
)

# Tests whether prompt effects differ across models.
model_method_interaction_tests <- as.data.frame(
  joint_tests(agreement_glmm)
)

review_sensitivity_model <- as.data.frame(
  emmeans(
    agreement_glmm_review_adjusted,
    ~ model,
    type = "response",
    weights = "proportional"
  )
)

review_sensitivity_model_method <- as.data.frame(
  emmeans(
    agreement_glmm_review_adjusted,
    ~ model * method,
    type = "response",
    weights = "proportional"
  )
)

review_sensitivity_interaction_tests <- as.data.frame(
  joint_tests(agreement_glmm_review_adjusted)
)

review_sensitivity_model_contrasts <- as.data.frame(
  pairs(emmeans(agreement_glmm_review_adjusted, ~ model), type = "response")
)

review_sensitivity_method_contrasts <- as.data.frame(
  pairs(emmeans(agreement_glmm_review_adjusted, ~ method), type = "response")
)

review_sensitivity_comparison <- bind_rows(
  model_marginal_agreement |>
    transmute(
      result = "Model",
      model,
      method = NA_character_,
      primary_probability = prob
    ) |>
    left_join(
      review_sensitivity_model |>
        transmute(model, review_adjusted_probability = prob),
      by = "model"
    ),
  model_method_marginal_agreement |>
    transmute(
      result = "Model x method",
      model,
      method,
      primary_probability = prob
    ) |>
    left_join(
      review_sensitivity_model_method |>
        transmute(model, method, review_adjusted_probability = prob),
      by = c("model", "method")
    )
) |>
  mutate(
    difference_percentage_points =
      100 * (review_adjusted_probability - primary_probability)
  )




#### Model Checks

library(DHARMa)

# Simulated residual diagnostics
sim_res <- simulateResiduals(agreement_glmm)
plot(sim_res)                      # QQ + residual-vs-predicted
testOutliers(sim_res)

# Convergence robustness: refit with different optimisers
agreement_glmm_bobyqa <- update(
  agreement_glmm, control = glmerControl(optimizer = "bobyqa")
)
agreement_glmm_nm <- update(
  agreement_glmm, control = glmerControl(optimizer = "Nelder-Mead")
)
all.equal(fixef(agreement_glmm), fixef(agreement_glmm_nm))


### Model output table

library(broom.mixed)
write.csv(
  tidy(agreement_glmm, effects = c("fixed", "ran_pars"), conf.int = TRUE),
  "~/Thesis/conservation-llm-critical-appraisal-analysis/analysis/out/tables/table_a7_glmm_summary.csv"
)
