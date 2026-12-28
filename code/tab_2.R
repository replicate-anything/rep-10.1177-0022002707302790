# replicateEverything provenance: translation (Stata -> R)
# Table 2 — Measures of reintegration
# Study repo: https://github.com/replicate-anything/rep-10.1177-0022002707302790

make_tab_2 <- function(data) {
  outcomes <- c("DELINKED", "EMPLOY", "DEMBELIEF", "ACCEPTED")
  labels <- c(
    DELINKED = "Delinked?",
    EMPLOY = "Employed?",
    DEMBELIEF = "Democratic?",
    ACCEPTED = "Accepted?"
  )
  rows <- lapply(outcomes, function(v) {
    x <- data[[v]]
    cdf <- data$CDF == 1
    ruf <- data$RUF == 1
    sub <- data[cdf | ruf, ]
    tt <- stats::t.test(sub[[v]] ~ sub$CDF, var.equal = TRUE)
    diff <- mean(x[cdf], na.rm = TRUE) - mean(x[ruf], na.rm = TRUE)
    tstat <- abs(unname(tt$statistic)) * sign(diff)
    data.frame(
      Variable = unname(labels[[v]]),
      N = sum(!is.na(x)),
      Mean = mean(x, na.rm = TRUE),
      SD = stats::sd(x, na.rm = TRUE),
      `Mean | CDF` = mean(x[cdf], na.rm = TRUE),
      `Mean | RUF` = mean(x[ruf], na.rm = TRUE),
      Difference = diff,
      t = tstat,
      stringsAsFactors = FALSE,
      check.names = FALSE
    )
  })
  do.call(rbind, rows)
}

format_tab_2 <- function(object) {
  show <- object
  show$Mean <- sprintf("%.2f", object$Mean)
  show$SD <- sprintf("%.2f", object$SD)
  show$`Mean | CDF` <- sprintf("%.2f", object$`Mean | CDF`)
  show$`Mean | RUF` <- sprintf("%.2f", object$`Mean | RUF`)
  show$Difference <- sprintf("%.2f<br/>(%.2f)", object$Difference, abs(object$t))
  show$t <- NULL
  html <- knitr::kable(
    show,
    format = "html",
    escape = FALSE,
    caption = "Table 2. Measures of Reintegration",
    row.names = FALSE
  )
  paste0(
    html,
    "<p><em>CDF = Civil Defense Forces; RUF = Revolutionary United Front. T-statistics in parentheses.</em></p>"
  )
}
