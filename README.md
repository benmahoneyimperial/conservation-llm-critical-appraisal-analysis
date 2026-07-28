# conservation-llm-critical-appraisal-analysis

## Analysis

This repository contains an incrementally developed R analysis pipeline for
comparing LLM risk-of-bias judgements with expert judgements. Stage 1 builds
the canonical analysis dataset; later stages remain scaffolded.

Inputs are:

- `data/appraisals_long.csv`: one LLM assessment per paper, domain, model,
  and method;
- `data/expert_results.csv`: expert domain-level reference assessments.

The planned structure is:

```text
analysis/
  config.R
  helpers/       # reusable agreement and plot helpers as needed
  stages/        # data construction, score mapping, descriptives, and GLMM stages
  run_all.R      # future orchestration entry point
  out/           # ignored generated data, tables, and figures
```

The planned primary analysis will use expert `score_trimmed`, mapping
`Unclear` to `Medium`. Expert `not assessed` records are missing expert data;
they are distinct from an assessor's `Not applicable` decision. Both will be
excluded from ordinal agreement analyses, while `Not applicable` overlap will
be reported separately.

Question scores use the prompt-defined shared mapping: `0–4 = Low`,
`5–6 = Medium`, and `7–10 = High`. For question-scoring, `applicable == "no"`
means `Not applicable` regardless of the score. The second-reviewer
acceptability comparison awaits a pre-specified human-reviewer benchmark and
citation.

## Running Stage 1

With `dplyr`, `readr`, and `stringr` installed, source this from an R session
at the repository root:

```r
source("analysis/stages/01_build_analysis_data.R")
```

This creates `appraisals` in the active environment. It retains `review_code`,
adds the normalised expert judgement, minimal eligibility fields, and
`agreement_direct`, then prints a small method-by-usability check. The unified
all-method `agreement` field is deferred until question-scoring outcomes have
been mapped in Stage 2.

## Applying question-score categories

After sourcing Stage 1, source:

```r
source("analysis/stages/02_apply_question_score_mapping.R")
```

This adds `llm_judgement`, `ordinal_eligible`, and the unified exact
`agreement` field to `appraisals`.

## Descriptives

After Stages 1 and 2, source:

```r
source("analysis/stages/03_descriptives.R")
```

This creates in-memory agreement tables by model, model/domain, and
model/method; each reports eligible sample size, exact agreement percentage,
quadratic-weighted kappa, and a 1,000 paper-cluster-bootstrap 95% interval.
It also creates four kappa plots, including a model-domain-method plot
faceted by prompting strategy and a two-panel method/domain plot
(`patchwork` required), a DeepSeek domain-by-method plot, plus usability and
applicability-overlap tables and the compact alternative-threshold sensitivity
table.

## GLMM

With `lme4` and `emmeans` installed, source Stage 4 after Stages 1 and 2:

```r
source("analysis/stages/04_models.R")
```

This fits paper-only and paper-plus-paper-domain random-intercept models,
compares their fit, and uses the full model to create adjusted probabilities
and model/method/domain contrasts in memory. It also fits a review-adjusted
fixed-effect sensitivity model and creates compact primary-versus-sensitivity
probability comparisons and review-adjusted contrasts.

## GLMM summary plots

After Stage 4, source:

```r
source("analysis/stages/09_glmm_summary_plots.R")
```

This prints three slide-ready bar plots of GLMM adjusted exact-agreement
probabilities, with 95% CIs: `plot_glmm_agreement_by_domain`,
`plot_glmm_agreement_by_model`, and `plot_glmm_agreement_by_method`.
It also prints three matching coefficient plots of the main-effect
log-odds versus the reference level (Claude, sequential, Domain 1):
`plot_glmm_coefficients_by_domain`, `plot_glmm_coefficients_by_model`,
and `plot_glmm_coefficients_by_method`. Terms whose 95% CI excludes 0
are shown in blue. The plots are not written to disk.

## Overall-score descriptives

After Stages 1 and 2, source:

```r
source("analysis/stages/05_overall_scores.R")
```

This creates `overall_appraisals` by taking the highest available LLM ordinal
domain judgement for each paper, model, and method. It also creates overall
agreement summaries and kappa plots by model and model/method.

## Reporting tables

After Stages 3 and 5, source:

```r
source("analysis/stages/06_reporting_tables.R")
```

This creates clean in-memory tibbles for Table 1's domain-level and
overall-score panels (`table_1_domain`, `table_1_overall`) and the
threshold-sensitivity Table 2 (`table_2`), plus adjusted GLMM Table 3 panels
(`table_3_model`, `table_3_model_method`, `table_3_domain`) and its note
(`table_3_note`).

## Directional disagreement

After Stages 1, 2, and 5, source:

```r
source("analysis/stages/07_directional_disagreement.R")
```

This creates descriptive domain-level and overall-score distributions. The
score-distribution objects and plots are `domain_score_distribution`,
`plot_domain_score_distribution`, `overall_score_distribution`, and
`plot_overall_score_distribution`. Each plot overlays the matched expert and
LLM category distributions.

It also creates directional-disagreement objects for each level:
`domain_directional_disagreement`,
`plot_domain_directional_disagreement`, `overall_directional_disagreement`,
and `plot_overall_directional_disagreement`. Differences range from −2 to +2;
negative values mean the LLM rated risk lower than the expert, and positive
values mean it rated risk higher. The original domain-level names
(`directional_disagreement`, `directional_disagreement_summary`, and
`plot_directional_disagreement`) remain available.

For domain-level assessments, `domain_directional_disagreement_by_model` and
`domain_directional_disagreement_by_method` summarise directional differences
within each model and prompting strategy. Their point plots are
`plot_domain_directional_disagreement_by_model` and
`plot_domain_directional_disagreement_by_method`.

## Pairwise LLM agreement

After Stages 1 and 2, source:

```r
source("analysis/stages/08_shared_assessment_outcomes.R")
```

This creates pairwise interrater tables from Low/Medium/High LLM judgements.
`interrater_agreement_by_model_pair` compares models on the same paper,
domain, and prompting strategy, pooled across domain and prompt.
`interrater_agreement_by_method_pair` compares prompting strategies on the
same paper, domain, and model, pooled across model and domain. Domain-
stratified versions are `interrater_agreement_by_model_pair_domain` and
`interrater_agreement_by_method_pair_domain`. Each table reports eligible
pair count, exact agreement percentage, quadratic-weighted kappa, and 1,000
paper-cluster-bootstrap 95% intervals for both metrics. An expert ordinal
rating is not required.