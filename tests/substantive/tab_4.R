# Substantive checks for Table 4.

substantive_check_tab_4 <- function(object) {
  stopifnot(is.list(object), length(object) == 4L)
  truth <- load_step_truth()
  got <- vapply(seq_len(nrow(truth)), function(i) {
    jcr_model_stat(object[[as.integer(truth$column[[i]])]], truth$term[[i]], truth$statistic[[i]])
  }, numeric(1))
  compare_truth_claims(truth, got, label = "Table 4 published")
}
