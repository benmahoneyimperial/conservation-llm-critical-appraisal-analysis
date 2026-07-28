library(dplyr)
library(ggplot2)

source("analysis/helpers/agreement.R")
source("analysis/helpers/plots.R")
source("analysis/helpers/question_score_mapping.R")

set.seed(20260809)

ordinal_appraisals <- appraisals |>
  filter(ordinal_eligible)

agreement_by_model <- summarise_agreement(
  ordinal_appraisals,
  group_vars = "model"
)

agreement_by_model_domain <- summarise_agreement(
  ordinal_appraisals,
  group_vars = c("model", "domain")
)

agreement_by_domain <- summarise_agreement(
  ordinal_appraisals,
  group_vars = "domain"
)

agreement_by_model_method <- summarise_agreement(
  ordinal_appraisals,
  group_vars = c("model", "method")
)

agreement_by_model_domain_method <- summarise_agreement(
  ordinal_appraisals,
  group_vars = c("model", "domain", "method")
)

usability_by_model_method <- appraisals |>
  group_by(model, method) |>
  summarise(
    n_assessments = n(),
    n_unusable = sum(!llm_usable),
    n_ordinal_eligible = sum(ordinal_eligible),
    .groups = "drop"
  )

applicability_appraisals <- appraisals |>
  filter(
    !is.na(expert_judgement),
    llm_usable,
    !(review_code == 7 & domain %in% c(3, 4))
  ) |>
  mutate(
    expert_not_applicable = expert_judgement == "Not applicable",
    llm_not_applicable = llm_judgement == "Not applicable"
  )

applicability_overlap <- applicability_appraisals |>
  count(model, method, expert_not_applicable, llm_not_applicable)

question_scoring <- appraisals |>
  filter(
    method == "question_scoring",
    applicable == "yes",
    expert_ordinal_eligible,
    !is.na(score_0_10)
  )

mapping_specs <- tibble::tribble(
  ~boundaries, ~low_max, ~medium_max,
  "0-4 / 5-6 / 7-10 (primary)", 4, 6,
  "0-3 / 4-6 / 7-10", 3, 6,
  "0-4 / 5-7 / 8-10", 4, 7,
  "0-5 / 6-7 / 8-10", 5, 7,
  "0-3 / 4-7 / 8-10", 3, 7
)

threshold_sensitivity <- purrr::pmap_dfr(
  mapping_specs,
  function(boundaries, low_max, medium_max) {
    mapped_judgement <- map_question_scores(
      question_scoring$score_0_10,
      question_scoring$applicable,
      low_max,
      medium_max
    )

    agreement_metrics(
      question_scoring |>
        mutate(
          llm_judgement = mapped_judgement,
          agreement = llm_judgement == expert_judgement
        )
    ) |>
      mutate(
        boundaries = boundaries,
        n_recategorised = sum(
          mapped_judgement != question_scoring$llm_judgement
        )
      )
  }
) |>
  select(
    boundaries,
    n_eligible,
    n_recategorised,
    exact_agreement_percent,
    quadratic_weighted_kappa
  )

plot_kappa_by_model <- plot_kappa_bars(
  agreement_by_model,
  x = "model",
  title = "Agreement with expert judgements by model"
)

plot_kappa_by_model_domain <- plot_kappa_bars(
  agreement_by_model_domain,
  x = "model",
  fill = "domain",
  title = "Agreement with expert judgements by model and domain"
)

plot_kappa_by_model_domain_journal <- plot_kappa_bars(
  agreement_by_model_domain,
  x = "model",
  fill = "domain",
  title = NULL,
  show_n = FALSE,
  ylim = c(-0.1, 0.45)
) +
  geom_hline(yintercept = 0, colour = "grey50", linewidth = 0.3) +
  scale_x_discrete(
    labels = c(
      "claude-opus-5" = "Claude",
      "deepseek-v4-pro" = "DeepSeek",
      "glm-5.2" = "GLM",
      "gpt-5.6-sol" = "GPT"
    )
  ) +
  scale_fill_manual(
    name = "Domain",
    values = c(
      "1" = "#0072B2",
      "2" = "#E69F00",
      "3" = "#009E73",
      "4" = "#CC79A7",
      "5" = "#56B4E9",
      "6" = "#D55E00",
      "7" = "#999999"
    ),
    labels = paste0("D", 1:7)
  ) +
  guides(fill = guide_legend(nrow = 2, byrow = TRUE)) +
  scale_y_continuous(breaks = seq(-0.1, 0.4, by = 0.1)) +
  labs(y = "Quadratic-weighted kappa") +
  journal_theme()

plot_kappa_by_model_domain_supplementary <- plot_kappa_by_model_domain_journal

plot_kappa_by_domain_journal <- plot_kappa_bars(
  agreement_by_domain |>
    mutate(summary = "Pooled"),
  x = "domain",
  fill = "summary",
  title = NULL,
  show_n = FALSE,
  ylim = c(-0.1, 0.4)
) +
  geom_hline(yintercept = 0, colour = "grey50", linewidth = 0.3) +
  scale_x_continuous(
    breaks = 1:7,
    labels = paste0("D", 1:7)
  ) +
  scale_fill_manual(values = c("Pooled" = "#0072B2")) +
  guides(fill = "none") +
  scale_y_continuous(breaks = seq(-0.1, 0.4, by = 0.1)) +
  labs(x = "Bias domain", y = "Quadratic-weighted kappa") +
  journal_theme()

plot_kappa_by_model_method <- plot_kappa_bars(
  agreement_by_model_method,
  x = "model",
  fill = "method",
  title = NULL,
  show_n = FALSE,
  ylim = c(-0.1, 0.45)
) +
  geom_hline(yintercept = 0, colour = "grey50", linewidth = 0.3) +
  scale_x_discrete(
    labels = c(
      "claude-opus-5" = "Claude",
      "deepseek-v4-pro" = "DeepSeek",
      "glm-5.2" = "GLM",
      "gpt-5.6-sol" = "GPT"
    )
  ) +
  scale_fill_manual(
    name = "Prompting strategy",
    values = c(
      "sequential" = "#0072B2",
      "tree_guided" = "#D55E00",
      "question_scoring" = "#009E73"
    ),
    labels = c(
      "sequential" = "Sequential",
      "tree_guided" = "Tree-guided",
      "question_scoring" = "Question-scoring"
    )
  ) +
  guides(fill = guide_legend(nrow = 1, byrow = TRUE)) +
  scale_y_continuous(breaks = seq(-0.1, 0.4, by = 0.1)) +
  labs(y = "Quadratic-weighted kappa") +
  journal_theme()

plot_kappa_by_model_domain_method <- plot_kappa_bars(
  agreement_by_model_domain_method,
  x = "model",
  fill = "domain",
  facet = "method",
  title = "Agreement with expert judgements by model, domain, and method"
)

plot_kappa_deepseek_by_domain <- plot_kappa_bars(
  filter(agreement_by_model_domain_method, model == "deepseek-v4-pro"),
  x = "domain",
  fill = "method",
  title = "DeepSeek agreement with expert judgements by domain and method"
)

plot_kappa_by_model_method_and_domain <- patchwork::wrap_plots(
  plot_kappa_by_model_method,
  plot_kappa_by_domain_journal,
  ncol = 1
) +
  patchwork::plot_annotation(tag_levels = "A") &
  theme(plot.tag = element_text(face = "bold", size = 12))
