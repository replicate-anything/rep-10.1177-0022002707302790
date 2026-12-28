# replicateEverything provenance: translation (Stata -> R)
# Table 6 — Impact of DDR program on reintegration by type
# Study repo: https://github.com/replicate-anything/rep-10.1177-0022002707302790
# Probit marginal effects at means, discrete changes for 0/1 regressors,
# HC1 cluster-robust SEs by chiefdom. Matches Stata dprobit, cluster.

make_tab_6 <- function(data) {
  outcomes <- c("DELINKED", "EMPLOY", "DEMBELIEF", "ACCEPTED")
  labels <- c(
    DELINKED = "Delinked?",
    EMPLOY = "Employed?",
    DEMBELIEF = "Democratic?",
    ACCEPTED = "Accepted?"
  )
  other_controls <- c(
    "age", "gender", "MENDE", "EDUCATE", "POOR",
    "reason_abducted", "reason_support", "OFFICER", "ABUSIVE", "DIST_WEALTH",
    "SUFFERING", "SLA", "AFRC", "CDF", "WSB"
  )
  cluster <- "SURV_LOC_L3"

  data$GO_DDR_x_DISTRUST <- data$GO_DDR * data$DISTRUST
  data$GO_DDR_x_DISSATISFIED <- data$GO_DDR * data$DISSATISFIED
  data$COMPLETE_DDR_x_DISTRUST <- data$COMPLETE_DDR * data$DISTRUST
  data$COMPLETE_DDR_x_DISSATISFIED <- data$COMPLETE_DDR * data$DISSATISFIED

  enter_rhs <- c(
    "GO_DDR", "DISTRUST", "GO_DDR_x_DISTRUST", "DISSATISFIED",
    "GO_DDR_x_DISSATISFIED", other_controls
  )
  complete_rhs <- c(
    "COMPLETE_DDR", "DISTRUST", "COMPLETE_DDR_x_DISTRUST", "DISSATISFIED",
    "COMPLETE_DDR_x_DISSATISFIED", other_controls
  )
  specs <- c(
    lapply(outcomes, function(y) {
      list(y = y, rhs = enter_rhs, label = paste0(labels[[y]], " | Enter"))
    }),
    lapply(outcomes, function(y) {
      list(y = y, rhs = complete_rhs, label = paste0(labels[[y]], " | Complete"))
    })
  )

  lapply(specs, function(s) {
    vars <- unique(s$rhs)
    need <- c(s$y, vars, cluster)
    dat <- data[stats::complete.cases(data[need]), , drop = FALSE]
    fit <- stats::glm(
      stats::as.formula(paste(s$y, "~", paste(vars, collapse = " + "))),
      data = dat,
      family = stats::binomial(link = "probit")
    )
    b <- stats::coef(fit)
    V <- sandwich::vcovCL(fit, cluster = dat[[cluster]], type = "HC1")
    means <- vapply(vars, function(v) mean(dat[[v]]), numeric(1))

    mem_fun <- function(bb) {
      vapply(vars, function(v) {
        x <- dat[[v]]
        dummy <- all(x %in% c(0, 1))
        if (dummy) {
          m1 <- means
          m0 <- means
          m1[[v]] <- 1
          m0[[v]] <- 0
          stats::pnorm(sum(c(1, m1) * bb)) - stats::pnorm(sum(c(1, m0) * bb))
        } else {
          xb <- sum(c(1, means) * bb)
          stats::dnorm(xb) * bb[[v]]
        }
      }, numeric(1))
    }

    me <- mem_fun(b)
    eps <- 1e-6
    J <- vapply(seq_along(b), function(j) {
      bp <- b
      bm <- b
      bp[[j]] <- bp[[j]] + eps
      bm[[j]] <- bm[[j]] - eps
      (mem_fun(bp) - mem_fun(bm)) / (2 * eps)
    }, numeric(length(vars)))
    if (is.null(dim(J))) {
      J <- matrix(J, nrow = length(vars))
    }
    se <- sqrt(pmax(0, diag(J %*% V %*% t(J))))
    names(se) <- vars
    list(
      outcome = s$y,
      label = s$label,
      n = nrow(dat),
      pseudo_r2 = 1 - fit$deviance / fit$null.deviance,
      me = me,
      se = se,
      z = me / se,
      fit = fit
    )
  })
}

format_tab_6 <- function(object) {
  other_controls <- c(
    "age", "gender", "MENDE", "EDUCATE", "POOR",
    "reason_abducted", "reason_support", "OFFICER", "ABUSIVE", "DIST_WEALTH",
    "SUFFERING", "SLA", "AFRC", "CDF", "WSB"
  )
  coef_order <- c(
    "GO_DDR", "COMPLETE_DDR", "DISTRUST", "GO_DDR_x_DISTRUST", "COMPLETE_DDR_x_DISTRUST",
    "DISSATISFIED", "GO_DDR_x_DISSATISFIED", "COMPLETE_DDR_x_DISSATISFIED",
    other_controls
  )
  cols <- lapply(object, function(m) {
    cells <- vapply(coef_order, function(term) {
      if (!term %in% names(m$me) || !is.finite(m$me[[term]])) {
        return("")
      }
      sprintf("%.3f<br/>[%.2f]", m$me[[term]], abs(m$z[[term]]))
    }, character(1))
    c(cells, as.character(m$n), sprintf("%.2f", m$pseudo_r2))
  })
  tab <- as.data.frame(cols, stringsAsFactors = FALSE)
  names(tab) <- vapply(object, function(m) m$label, character(1))
  rownames(tab) <- c(coef_order, "Observations", "Pseudo R2")
  html <- knitr::kable(
    tab,
    format = "html",
    escape = FALSE,
    caption = "Table 6. Impact of DDR Program on Reintegration by Type"
  )
  paste0(
    html,
    "<p><em>",
    paste(
      "Marginal effects at mean values from probit models.",
      "Absolute z statistics in brackets, clustered by chiefdom."
    ),
    "</em></p>"
  )
}
