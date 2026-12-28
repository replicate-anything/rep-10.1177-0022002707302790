# Shared extractors for published-value checks.

jcr_model_stat <- function(model, term, statistic) {
  if (identical(statistic, "nobs")) {
    return(as.numeric(model$n))
  }
  if (identical(statistic, "me")) {
    return(as.numeric(model$me[[term]]))
  }
  if (identical(statistic, "z")) {
    return(abs(as.numeric(model$z[[term]])))
  }
  stop("Unknown model statistic: ", statistic, call. = FALSE)
}

jcr_tab2_stat <- function(object, variable, statistic) {
  labels <- c(
    DELINKED = "Delinked?",
    EMPLOY = "Employed?",
    DEMBELIEF = "Democratic?",
    ACCEPTED = "Accepted?"
  )
  row <- object[object$Variable == unname(labels[[variable]]), , drop = FALSE]
  if (!nrow(row)) {
    stop("Unknown Table 2 variable: ", variable, call. = FALSE)
  }
  switch(
    statistic,
    n = row$N[[1]],
    mean = row$Mean[[1]],
    sd = row$SD[[1]],
    mean_cdf = row$`Mean | CDF`[[1]],
    mean_ruf = row$`Mean | RUF`[[1]],
    diff = row$Difference[[1]],
    t = abs(row$t[[1]]),
    stop("Unknown Table 2 statistic: ", statistic, call. = FALSE)
  )
}

jcr_taba_stat <- function(object, variable, statistic) {
  row <- object[object$id == variable, , drop = FALSE]
  if (!nrow(row)) {
    stop("Unknown appendix variable: ", variable, call. = FALSE)
  }
  switch(
    statistic,
    n = row$N[[1]],
    mean = row$Mean[[1]],
    sd = row$SD[[1]],
    min = row$Min[[1]],
    max = row$Max[[1]],
    stop("Unknown appendix statistic: ", statistic, call. = FALSE)
  )
}
