# Substantive checks for Table 3.

substantive_check_tab_3 <- function(object) {
  stopifnot(is.list(object), !is.null(object$cor))
  truth <- load_step_truth()
  got <- vapply(seq_len(nrow(truth)), function(i) {
    if (identical(truth$statistic[[i]], "alpha")) {
      return(as.numeric(object$alpha))
    }
    as.numeric(object$cor[truth$row[[i]], truth$col[[i]]])
  }, numeric(1))
  compare_truth_claims(truth, got, label = "Table 3 published")
}
