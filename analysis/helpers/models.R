compare_random_structures <- function(paper_only, full) {
  dplyr::bind_rows(
    tibble::tibble(
      random_structure = "paper_only",
      AIC = stats::AIC(paper_only),
      BIC = stats::BIC(paper_only),
      log_likelihood = as.numeric(stats::logLik(paper_only))
    ),
    tibble::tibble(
      random_structure = "paper_plus_paper_domain",
      AIC = stats::AIC(full),
      BIC = stats::BIC(full),
      log_likelihood = as.numeric(stats::logLik(full))
    )
  )
}
