# replicateEverything provenance: translation (Stata -> R)
# Table 3 — Correlation matrix of measures of reintegration
# Study repo: https://github.com/replicate-anything/rep-10.1177-0022002707302790

make_tab_3 <- function(data) {
  vars <- c("DELINKED", "EMPLOY", "DEMBELIEF", "ACCEPTED")
  mat <- stats::cor(data[vars], use = "pairwise.complete.obs")
  alpha <- psych::alpha(data[vars], warnings = FALSE)$total$raw_alpha
  list(cor = mat, alpha = alpha)
}

format_tab_3 <- function(object) {
  labels <- c("Delinked?", "Employed?", "Democratic?", "Accepted?")
  tab <- as.data.frame(round(object$cor, 2), stringsAsFactors = FALSE)
  names(tab) <- labels
  tab <- cbind(Variable = labels, tab, stringsAsFactors = FALSE)
  html <- knitr::kable(
    tab,
    format = "html",
    escape = FALSE,
    caption = "Table 3. Correlation Matrix of Measures of Reintegration",
    row.names = FALSE
  )
  paste0(
    html,
    "<p><em>",
    sprintf("Pairwise correlations. Cronbach's alpha = %.2f.", object$alpha),
    "</em></p>"
  )
}
