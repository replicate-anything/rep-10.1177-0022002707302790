# replicateEverything provenance: translation (Stata -> R)
# Shared helpers for Humphreys and Weinstein, JCR 2007.
# Study repo: https://github.com/replicate-anything/rep-10.1177-0022002707302790

jcr_num <- function(x) {
  as.numeric(x)
}

jcr_plain_df <- function(data) {
  out <- as.data.frame(data, stringsAsFactors = FALSE)
  for (nm in names(out)) {
    if (inherits(out[[nm]], "haven_labelled") || is.numeric(out[[nm]])) {
      out[[nm]] <- jcr_num(out[[nm]])
    }
  }
  out
}

# Stata egen ..., by() treats missing keys as their own group.
jcr_na_level <- function(x) {
  x <- jcr_num(x)
  x[is.na(x)] <- -999
  x
}

jcr_mean_by <- function(x, ...) {
  keys <- interaction(..., drop = TRUE, lex.order = TRUE)
  ave(x, keys, FUN = function(z) mean(z, na.rm = TRUE))
}

jcr_rescale01 <- function(x) {
  rng <- range(x, na.rm = TRUE)
  (x - rng[[1]]) / (rng[[2]] - rng[[1]])
}

jcr_fa_score <- function(df, vars) {
  X <- as.data.frame(lapply(df[vars], jcr_num))
  ok <- stats::complete.cases(X)
  fa <- psych::fa(
    X[ok, , drop = FALSE],
    nfactors = 1,
    fm = "pa",
    rotate = "none",
    scores = "regression"
  )
  sc <- rep(NA_real_, nrow(df))
  sc[ok] <- as.numeric(fa$scores[, 1])
  sc
}

# Two-item district-wealth index: psych::fa allows two indicators; factanal does not.
jcr_fa_score_allow_missing <- function(df, vars) {
  X <- as.data.frame(lapply(df[vars], jcr_num))
  fa <- psych::fa(
    X,
    nfactors = 1,
    fm = "pa",
    rotate = "none",
    scores = "regression",
    missing = TRUE
  )
  as.numeric(fa$scores[, 1])
}

jcr_controls <- function() {
  c(
    "DISTRUST", "DISSATISFIED", "age", "gender", "MENDE", "EDUCATE", "POOR",
    "reason_abducted", "reason_support", "OFFICER", "ABUSIVE", "DIST_WEALTH",
    "SUFFERING", "SLA", "AFRC", "CDF", "WSB"
  )
}

jcr_outcomes <- function() {
  c("DELINKED", "EMPLOY", "DEMBELIEF", "ACCEPTED")
}

jcr_outcome_labels <- function() {
  c(
    DELINKED = "Delinked?",
    EMPLOY = "Employed?",
    DEMBELIEF = "Democratic?",
    ACCEPTED = "Accepted?"
  )
}

# Probit marginal effects at means, with discrete changes for 0/1 regressors
# and cluster-robust SEs (Stata dprobit, cluster).
jcr_dprobit <- function(data, y, rhs, cluster = "SURV_LOC_L3") {
  vars <- unique(rhs)
  need <- c(y, vars, cluster)
  dat <- data[stats::complete.cases(data[need]), , drop = FALSE]
  fit <- stats::glm(
    stats::as.formula(paste(y, "~", paste(vars, collapse = " + "))),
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
  z <- me / se

  list(
    outcome = y,
    n = nrow(dat),
    pseudo_r2 = 1 - fit$deviance / fit$null.deviance,
    me = me,
    se = se,
    z = z,
    fit = fit
  )
}

jcr_format_mem_table <- function(models, title, coef_order, notes) {
  labs <- jcr_outcome_labels()
  cols <- lapply(models, function(m) {
    cells <- vapply(coef_order, function(term) {
      if (!term %in% names(m$me) || !is.finite(m$me[[term]])) {
        return("")
      }
      sprintf("%.3f<br/>[%.2f]", m$me[[term]], abs(m$z[[term]]))
    }, character(1))
    c(cells, as.character(m$n), sprintf("%.2f", m$pseudo_r2))
  })
  tab <- as.data.frame(cols, stringsAsFactors = FALSE)
  names(tab) <- vapply(models, function(m) {
    if (!is.null(m$label) && nzchar(m$label)) m$label else labs[[m$outcome]]
  }, character(1))
  rownames(tab) <- c(coef_order, "Observations", "Pseudo R2")
  html <- knitr::kable(tab, format = "html", escape = FALSE, caption = title)
  paste0(
    html,
    "<p><em>", notes, "</em></p>"
  )
}

jcr_html_table <- function(df, title, notes = NULL) {
  html <- knitr::kable(df, format = "html", escape = FALSE, caption = title, row.names = FALSE)
  if (!is.null(notes) && nzchar(notes)) {
    html <- paste0(html, "<p><em>", notes, "</em></p>")
  }
  html
}
