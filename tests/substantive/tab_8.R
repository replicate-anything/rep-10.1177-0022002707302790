# Substantive checks for Table 8. Partial coverage: MatchIt recovers some,
# but not all, published psmatch2 ATTs.

substantive_check_tab_8 <- function(object) {
  stopifnot(is.list(object), length(object) >= 1L)
  truth <- load_step_truth()
  got <- vapply(seq_len(nrow(truth)), function(i) {
    hit <- vapply(object, function(m) {
      identical(m$treat, truth$treat[[i]]) &&
        identical(m$outcome, truth$outcome[[i]]) &&
        identical(m$method, truth$method[[i]])
    }, logical(1))
    if (!any(hit)) {
      stop("No Table 8 match for ", truth$claim_id[[i]], call. = FALSE)
    }
    as.numeric(object[[which(hit)[[1]]]]$att)
  }, numeric(1))
  compare_truth_claims(truth, got, label = "Table 8 published")
}
