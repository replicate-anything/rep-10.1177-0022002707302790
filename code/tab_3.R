# replicateEverything provenance: translation (Stata -> R)
# Table 3 — Correlation matrix of measures of reintegration
# Study repo: https://github.com/replicate-anything/rep-10.1177-0022002707302790

make_tab_3 <- function(data) {
  vars <- jcr_outcomes()
  mat <- stats::cor(data[vars], use = "pairwise.complete.obs")
  alpha <- psych::alpha(data[vars], warnings = FALSE)$total$raw_alpha
  list(cor = mat, alpha = alpha)
}

format_tab_3 <- function(object) {
  labs <- unname(jcr_outcome_labels()[colnames(object$cor)])
  tab <- as.data.frame(round(object$cor, 2), stringsAsFactors = FALSE)
  names(tab) <- labs
  tab <- cbind(Variable = labs, tab, stringsAsFactors = FALSE)
  jcr_html_table(
    tab,
    "Table 3. Correlation Matrix of Measures of Reintegration",
    sprintf("Pairwise correlations. Cronbach's alpha = %.2f.", object$alpha)
  )
}
