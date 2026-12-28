# Substantive checks for the appendix summary-statistics table.

substantive_check_tab_a <- function(object) {
  stopifnot(is.data.frame(object))
  truth <- load_step_truth()
  got <- vapply(seq_len(nrow(truth)), function(i) {
    jcr_taba_stat(object, truth$variable[[i]], truth$statistic[[i]])
  }, numeric(1))
  compare_truth_claims(truth, got, label = "Appendix published")
}
