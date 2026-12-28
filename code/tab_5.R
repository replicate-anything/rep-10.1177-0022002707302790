# replicateEverything provenance: translation (Stata -> R)
# Table 5 — Impact of DDR program on reintegration
# Study repo: https://github.com/replicate-anything/rep-10.1177-0022002707302790

make_tab_5 <- function(data) {
  enter <- lapply(jcr_outcomes(), function(y) {
    m <- jcr_dprobit(data, y, c("GO_DDR", jcr_controls()))
    m$label <- paste0(jcr_outcome_labels()[[y]], " | Enter")
    m
  })
  complete <- lapply(jcr_outcomes(), function(y) {
    m <- jcr_dprobit(data, y, c("COMPLETE_DDR", jcr_controls()))
    m$label <- paste0(jcr_outcome_labels()[[y]], " | Complete")
    m
  })
  c(enter, complete)
}

format_tab_5 <- function(object) {
  jcr_format_mem_table(
    object,
    "Table 5. Impact of DDR Program on Reintegration",
    c("GO_DDR", "COMPLETE_DDR", jcr_controls()),
    paste(
      "Marginal effects at mean values from probit models.",
      "Absolute z statistics in brackets, clustered by chiefdom.",
      "Columns 1-4 use Enter DDR; columns 5-8 use Completed DDR."
    )
  )
}
