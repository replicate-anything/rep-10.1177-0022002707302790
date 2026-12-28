# replicateEverything provenance: translation (Stata -> R)
# Table 6 — Impact of DDR program on reintegration by type
# Study repo: https://github.com/replicate-anything/rep-10.1177-0022002707302790

jcr_interact <- function(data, a, b) {
  data[[paste0(a, "_x_", b)]] <- data[[a]] * data[[b]]
  data
}

make_tab_6 <- function(data) {
  enter <- lapply(jcr_outcomes(), function(y) {
    dd <- jcr_interact(data, "GO_DDR", "DISTRUST")
    dd <- jcr_interact(dd, "GO_DDR", "DISSATISFIED")
    rhs <- c("GO_DDR", "DISTRUST", "GO_DDR_x_DISTRUST", "DISSATISFIED",
             "GO_DDR_x_DISSATISFIED", setdiff(jcr_controls(), c("DISTRUST", "DISSATISFIED")))
    m <- jcr_dprobit(dd, y, rhs)
    m$label <- paste0(jcr_outcome_labels()[[y]], " | Enter")
    m
  })
  complete <- lapply(jcr_outcomes(), function(y) {
    dd <- jcr_interact(data, "COMPLETE_DDR", "DISTRUST")
    dd <- jcr_interact(dd, "COMPLETE_DDR", "DISSATISFIED")
    rhs <- c("COMPLETE_DDR", "DISTRUST", "COMPLETE_DDR_x_DISTRUST", "DISSATISFIED",
             "COMPLETE_DDR_x_DISSATISFIED", setdiff(jcr_controls(), c("DISTRUST", "DISSATISFIED")))
    m <- jcr_dprobit(dd, y, rhs)
    m$label <- paste0(jcr_outcome_labels()[[y]], " | Complete")
    m
  })
  c(enter, complete)
}

format_tab_6 <- function(object) {
  jcr_format_mem_table(
    object,
    "Table 6. Impact of DDR Program on Reintegration by Type",
    c(
      "GO_DDR", "COMPLETE_DDR", "DISTRUST", "GO_DDR_x_DISTRUST", "COMPLETE_DDR_x_DISTRUST",
      "DISSATISFIED", "GO_DDR_x_DISSATISFIED", "COMPLETE_DDR_x_DISSATISFIED",
      setdiff(jcr_controls(), c("DISTRUST", "DISSATISFIED"))
    ),
    paste(
      "Marginal effects at mean values from probit models.",
      "Absolute z statistics in brackets, clustered by chiefdom."
    )
  )
}
