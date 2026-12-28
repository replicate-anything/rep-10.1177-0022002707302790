# Substantive checks for Table 2.

substantive_check_tab_2 <- function(object) {
  stopifnot(is.data.frame(object))
  truth <- load_step_truth()
  got <- vapply(seq_len(nrow(truth)), function(i) {
    jcr_tab2_stat(object, truth$variable[[i]], truth$statistic[[i]])
  }, numeric(1))
  compare_truth_claims(truth, got, label = "Table 2 published")
}
