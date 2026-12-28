# replicateEverything provenance: translation (Stata -> R)
# Table 7 — Spillover effects
# Study repo: https://github.com/replicate-anything/rep-10.1177-0022002707302790

make_tab_7 <- function(data) {
  main <- lapply(jcr_outcomes(), function(y) {
    m <- jcr_dprobit(data, y, c("GO_DDR", "PER_DEMOB", jcr_controls()))
    m$label <- paste0(jcr_outcome_labels()[[y]], " | additive")
    m
  })
  inter <- lapply(jcr_outcomes(), function(y) {
    dd <- data
    dd$GO_DDR_x_PER_DEMOB <- dd$GO_DDR * dd$PER_DEMOB
    m <- jcr_dprobit(dd, y, c("GO_DDR", "PER_DEMOB", "GO_DDR_x_PER_DEMOB", jcr_controls()))
    m$label <- paste0(jcr_outcome_labels()[[y]], " | interaction")
    m
  })
  c(main, inter)
}

format_tab_7 <- function(object) {
  jcr_format_mem_table(
    object,
    "Table 7. Spillover Effects",
    c("GO_DDR", "PER_DEMOB", "GO_DDR_x_PER_DEMOB", "DISTRUST", "DISSATISFIED"),
    paste(
      "Marginal effects at mean values from probit models.",
      "Absolute z statistics in brackets, clustered by chiefdom.",
      "Additional controls match Tables 4 and 5."
    )
  )
}
