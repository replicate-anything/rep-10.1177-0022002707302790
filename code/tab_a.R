# replicateEverything provenance: translation (Stata -> R)
# Appendix — Summary statistics for independent variables
# Study repo: https://github.com/replicate-anything/rep-10.1177-0022002707302790

make_tab_a <- function(data) {
  vars <- c(
    DISTRUST = "Distrust",
    DISSATISFIED = "Dissatisfied",
    age = "Age",
    gender = "Male",
    MENDE = "Mende",
    reason_abducted = "Abducted",
    reason_support = "Political support",
    EDUCATE = "Educated",
    POOR = "Poor",
    OFFICER = "Officer",
    ABUSIVE = "Abusiveness",
    DIST_WEALTH = "District wealth",
    SUFFERING = "Community suffering",
    GO_DDR = "Entered DDR program",
    COMPLETE_DDR = "Completed DDR program",
    PER_DEMOB = "Share in chiefdom demobilized"
  )
  rows <- lapply(names(vars), function(v) {
    x <- data[[v]]
    data.frame(
      Variable = unname(vars[[v]]),
      N = sum(!is.na(x)),
      Mean = mean(x, na.rm = TRUE),
      SD = stats::sd(x, na.rm = TRUE),
      Min = min(x, na.rm = TRUE),
      Max = max(x, na.rm = TRUE),
      id = v,
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

format_tab_a <- function(object) {
  show <- object
  show$id <- NULL
  show$Mean <- sprintf("%.2f", object$Mean)
  show$SD <- sprintf("%.2f", object$SD)
  show$Min <- sprintf("%.2f", object$Min)
  show$Max <- sprintf("%.2f", object$Max)
  html <- knitr::kable(
    show,
    format = "html",
    escape = FALSE,
    caption = "Appendix. Summary Statistics (Independent Variables)",
    row.names = FALSE
  )
  paste0(
    html,
    "<p><em>DDR = disarmament, demobilization, and reintegration.</em></p>"
  )
}
