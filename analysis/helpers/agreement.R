quadratic_weighted_kappa <- function(expert, llm,
                                     levels = c("Low", "Medium", "High"),
                                     observation_weights = NULL) {
  expert_code <- match(expert, levels)
  llm_code <- match(llm, levels)
  valid <- !is.na(expert_code) & !is.na(llm_code)

  if (!any(valid)) {
    return(NA_real_)
  }

  if (is.null(observation_weights)) {
    observation_weights <- rep(1, length(expert))
  }

  expert_code <- expert_code[valid]
  llm_code <- llm_code[valid]
  observation_weights <- observation_weights[valid]
  cells <- (expert_code - 1) * length(levels) + llm_code
  observed_counts <- matrix(0, nrow = length(levels), ncol = length(levels))
  cell_counts <- rowsum(
    observation_weights,
    group = cells,
    reorder = FALSE
  )
  observed_counts[as.integer(rownames(cell_counts))] <- as.numeric(cell_counts)
  observed <- observed_counts / sum(observed_counts)
  expected <- outer(rowSums(observed), colSums(observed))
  distances <- outer(seq_along(levels), seq_along(levels), "-")
  weights <- 1 - (distances / (length(levels) - 1))^2

  observed_agreement <- sum(weights * observed)
  expected_agreement <- sum(weights * expected)

  if (isTRUE(all.equal(expected_agreement, 1))) {
    return(NA_real_)
  }

  (observed_agreement - expected_agreement) / (1 - expected_agreement)
}

agreement_metrics <- function(data) {
  tibble::tibble(
    n_eligible = nrow(data),
    exact_agreement_percent = 100 * mean(data$agreement),
    quadratic_weighted_kappa = quadratic_weighted_kappa(
      data$expert_judgement,
      data$llm_judgement
    )
  )
}

bootstrap_pairwise_agreement <- function(rating_1, rating_2, paper_id,
                                         n_boot = 1000) {
  papers <- unique(paper_id)
  paper_index <- match(paper_id, papers)

  bootstrap_values <- replicate(n_boot, {
    sampled_papers <- sample.int(length(papers), length(papers), replace = TRUE)
    observation_weights <- tabulate(
      sampled_papers,
      nbins = length(papers)
    )[paper_index]

    exact_agreement_percent <- 100 * sum(
      observation_weights * (rating_1 == rating_2)
    ) / sum(observation_weights)

    c(
      exact_agreement_percent,
      quadratic_weighted_kappa(
        rating_1,
        rating_2,
        observation_weights = observation_weights
      )
    )
  })

  exact_interval <- stats::quantile(
    bootstrap_values[1, ],
    probs = c(0.025, 0.975),
    na.rm = TRUE,
    names = FALSE
  )
  kappa_interval <- stats::quantile(
    bootstrap_values[2, ],
    probs = c(0.025, 0.975),
    na.rm = TRUE,
    names = FALSE
  )

  c(
    exact_lower = exact_interval[1],
    exact_upper = exact_interval[2],
    kappa_lower = kappa_interval[1],
    kappa_upper = kappa_interval[2]
  )
}

bootstrap_kappa <- function(data, n_boot = 1000) {
  papers <- unique(data$paper_id)
  paper_index <- match(data$paper_id, papers)

  bootstrap_values <- replicate(n_boot, {
    sampled_papers <- sample.int(length(papers), length(papers), replace = TRUE)
    observation_weights <- tabulate(
      sampled_papers,
      nbins = length(papers)
    )[paper_index]

    quadratic_weighted_kappa(
      data$expert_judgement,
      data$llm_judgement,
      observation_weights = observation_weights
    )
  })

  stats::quantile(
    bootstrap_values,
    probs = c(0.025, 0.975),
    na.rm = TRUE,
    names = FALSE
  )
}

summarise_agreement <- function(data, group_vars, n_boot = 1000) {
  groups <- data |>
    dplyr::group_by(dplyr::across(dplyr::all_of(group_vars)))

  group_keys <- dplyr::group_keys(groups)
  group_data <- dplyr::group_split(groups)

  summaries <- lapply(group_data, function(group) {
    metrics <- agreement_metrics(group)
    interval <- bootstrap_kappa(group, n_boot = n_boot)

    dplyr::mutate(
      metrics,
      kappa_lower = interval[1],
      kappa_upper = interval[2]
    )
  })

  dplyr::bind_cols(group_keys, dplyr::bind_rows(summaries))
}
