# replicateEverything provenance: translation (Stata -> R)
# Table 4 — Nonprogram determinants of reintegration success
# Study repo: https://github.com/replicate-anything/rep-10.1177-0022002707302790

make_tab_4 <- function(data) {
  lapply(jcr_outcomes(), function(y) jcr_dprobit(data, y, jcr_controls()))
}

format_tab_4 <- function(object) {
  jcr_format_mem_table(
    object,
    "Table 4. Nonprogram Determinants of Reintegration Success",
    jcr_controls(),
    paste(
      "Marginal effects at mean values from probit models.",
      "Absolute z statistics in brackets, clustered by chiefdom.",
      "RUF is the omitted faction."
    )
  )
}
