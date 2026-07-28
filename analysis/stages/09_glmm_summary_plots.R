library(dplyr)
library(ggplot2)

slide_theme <- function(base_size = 18) {
  theme_classic(base_size = base_size) +
    theme(
      axis.line = element_line(colour = "grey20"),
      axis.ticks = element_line(colour = "grey20"),
      axis.title.y = element_text(margin = margin(r = 10)),
      plot.title = element_text(face = "bold", size = rel(1.1)),
      panel.grid.major.y = element_line(colour = "grey90", linewidth = 0.4),
      panel.grid.minor = element_blank(),
      legend.position = "none"
    )
}

plot_glmm_agreement_bars <- function(data, category, title) {
  plot_data <- data |>
    transmute(
      category = .data[[category]],
      agreement_percent = 100 * prob,
      lower = 100 * asymp.LCL,
      upper = 100 * asymp.UCL
    )

  ggplot(plot_data, aes(x = category, y = agreement_percent)) +
    geom_col(fill = "#4C78A8", width = 0.7) +
    geom_errorbar(
      aes(ymin = lower, ymax = upper),
      width = 0.15,
      linewidth = 0.6
    ) +
    coord_cartesian(ylim = c(0, 100)) +
    labs(
      title = title,
      x = NULL,
      y = "Adjusted exact agreement (%)"
    ) +
    slide_theme()
}

plot_glmm_coefficients <- function(data, title) {
  plot_data <- data |>
    mutate(
      significant = conf.low > 0 | conf.high < 0,
      term_label = factor(term_label, levels = rev(term_label))
    )

  ggplot(plot_data, aes(x = estimate, y = term_label, colour = significant)) +
    geom_vline(xintercept = 0, colour = "grey50", linewidth = 0.6) +
    geom_pointrange(aes(xmin = conf.low, xmax = conf.high), linewidth = 0.8) +
    scale_colour_manual(values = c("FALSE" = "grey55", "TRUE" = "#4C78A8")) +
    labs(
      title = title,
      x = "Log-odds of exact agreement",
      y = NULL
    ) +
    slide_theme()
}

plot_glmm_agreement_by_domain <- plot_glmm_agreement_bars(
  domain_marginal_agreement |>
    mutate(domain = paste("Domain", domain)),
  "domain",
  "Agreement by bias domain"
)

plot_glmm_agreement_by_model <- plot_glmm_agreement_bars(
  model_marginal_agreement |>
    mutate(
      model = recode(
        model,
        "claude-opus-5" = "Claude",
        "deepseek-v4-pro" = "DeepSeek",
        "glm-5.2" = "GLM",
        "gpt-5.6-sol" = "GPT"
      )
    ),
  "model",
  "Agreement by model"
)

plot_glmm_agreement_by_method <- plot_glmm_agreement_bars(
  method_marginal_agreement |>
    mutate(
      method = recode(
        method,
        "sequential" = "Sequential",
        "tree_guided" = "Tree-guided",
        "question_scoring" = "Question-scoring"
      )
    ),
  "method",
  "Agreement by prompting strategy"
)

glmm_coefficients <- broom.mixed::tidy(agreement_glmm, conf.int = TRUE) |>
  filter(effect == "fixed", term != "(Intercept)", !grepl(":", term))

plot_glmm_coefficients_by_model <- plot_glmm_coefficients(
  glmm_coefficients |>
    filter(startsWith(term, "model")) |>
    mutate(
      term_label = recode(
        term,
        "modeldeepseek-v4-pro" = "DeepSeek vs Claude",
        "modelglm-5.2" = "GLM vs Claude",
        "modelgpt-5.6-sol" = "GPT vs Claude"
      )
    ),
  "Model effects on agreement"
)

plot_glmm_coefficients_by_method <- plot_glmm_coefficients(
  glmm_coefficients |>
    filter(startsWith(term, "method")) |>
    mutate(
      term_label = recode(
        term,
        "methodtree_guided" = "Tree-guided vs sequential",
        "methodquestion_scoring" = "Question-scoring vs sequential"
      )
    ),
  "Prompting-strategy effects on agreement"
)

plot_glmm_coefficients_by_domain <- plot_glmm_coefficients(
  glmm_coefficients |>
    filter(startsWith(term, "domain")) |>
    mutate(term_label = paste("Domain", sub("domain", "", term), "vs 1")),
  "Domain effects on agreement"
)

print(plot_glmm_agreement_by_domain)
print(plot_glmm_agreement_by_model)
print(plot_glmm_agreement_by_method)
print(plot_glmm_coefficients_by_domain)
print(plot_glmm_coefficients_by_model)
print(plot_glmm_coefficients_by_method)
