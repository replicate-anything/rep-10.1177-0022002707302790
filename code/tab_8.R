# replicateEverything provenance: translation (Stata -> R)
# Table 8 — Selection into the DDR program (propensity and Mahalanobis matching)
# Study repo: https://github.com/replicate-anything/rep-10.1177-0022002707302790

jcr_match_att <- function(data, treat, outcome, method = c("psm", "mahal")) {
  method <- match.arg(method)
  covars <- c(jcr_controls(), "SURV_LOC_L2")
  need <- c(treat, outcome, covars)
  dat <- data[stats::complete.cases(data[need]), , drop = FALSE]
  dat$SURV_LOC_L2 <- factor(dat$SURV_LOC_L2)
  fml <- stats::as.formula(paste(treat, "~", paste(jcr_controls(), collapse = " + "), "+ SURV_LOC_L2"))

  if (identical(method, "psm")) {
    m <- MatchIt::matchit(fml, data = dat, method = "nearest", replace = TRUE, distance = "glm")
  } else {
    m <- MatchIt::matchit(
      fml,
      data = dat,
      method = "nearest",
      distance = "mahalanobis",
      replace = TRUE
    )
  }
  md <- MatchIt::match.data(m)
  att <- stats::weighted.mean(md[[outcome]][md[[treat]] == 1], md$weights[md[[treat]] == 1]) -
    stats::weighted.mean(md[[outcome]][md[[treat]] == 0], md$weights[md[[treat]] == 0])
  # Cluster-naive two-sample SE on the matched sample; published t-stats used psmatch2.
  tt <- stats::t.test(md[[outcome]][md[[treat]] == 1], md[[outcome]][md[[treat]] == 0])
  list(
    treat = treat,
    outcome = outcome,
    method = method,
    att = att,
    t = unname(tt$statistic),
    n_treat = sum(md[[treat]] == 1),
    n_ctrl = sum(md[[treat]] == 0)
  )
}

make_tab_8 <- function(data) {
  treatments <- c("GO_DDR", "COMPLETE_DDR")
  methods <- c("psm", "mahal")
  grid <- expand.grid(
    treat = treatments,
    outcome = jcr_outcomes(),
    method = methods,
    stringsAsFactors = FALSE
  )
  rows <- lapply(seq_len(nrow(grid)), function(i) {
    jcr_match_att(data, grid$treat[[i]], grid$outcome[[i]], grid$method[[i]])
  })
  rows
}

format_tab_8 <- function(object) {
  labs <- jcr_outcome_labels()
  rows <- lapply(object, function(m) {
    data.frame(
      Treatment = if (identical(m$treat, "GO_DDR")) "Entered DDR" else "Completed DDR",
      Outcome = unname(labs[[m$outcome]]),
      Method = if (identical(m$method, "psm")) "A: propensity" else "B: Mahalanobis",
      ATT = sprintf("%.2f", m$att),
      t = sprintf("[%.2f]", abs(m$t)),
      stringsAsFactors = FALSE
    )
  })
  tab <- do.call(rbind, rows)
  jcr_html_table(
    tab,
    "Table 8. Selection into the DDR Program",
    paste(
      "Each cell is an ATT from nearest-neighbor matching with replacement.",
      "Method A uses a logit propensity score; Method B uses Mahalanobis distance.",
      "R MatchIt is a translation of the original psmatch2 estimates."
    )
  )
}
