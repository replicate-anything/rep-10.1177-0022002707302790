# replicateEverything provenance: translation (Stata -> R)
# Prep helpers for the JCR 2007 analysis dataset.
# Table and figure scripts do not use this file.
# Study repo: https://github.com/replicate-anything/rep-10.1177-0022002707302790

jcr_num <- function(x) {
  as.numeric(x)
}

jcr_plain_df <- function(data) {
  out <- as.data.frame(data, stringsAsFactors = FALSE)
  labelled <- c(
    "Faction_00", "Faction_99", "Faction_98", "Faction_97", "Faction_96",
    "Faction_92", "Join_91", "P_Complain_local", "P_Complain_Freetown",
    "P_Complain_Trad", "P_Complain_Faction", "P_Complain_NGOs", "P_Complain_Elections",
    "P_Complain_Peaceful", "P_Complain_Internat", "P_Complain_Fight", "Free_time",
    "Start_Business", "r_job_now", "Prob_Acc_Fam_Today", "Prob_Acc_Neighb_Today",
    "Renege_Gov", "Renege_SLA", "Renege_RUF", "Renege_AFRC", "Renege_CDF",
    "Renege_WSB", "Renege_People", "Renege_Other", "Lome_Renege", "Lome_Worst",
    "Tribe1", "r_education", "walls", "rank_2", "Food_regular", "Food_whenever",
    "trouble_steal_civ", "trouble_rape_civ", "trouble_amputate_civ", "Food_forced",
    "Prot_Civ", "Edu_Civ", "SF_Rand", "RESPLOC_L2", "Faction_Rand",
    "SURV_LOC_L1", "SURV_LOC_L2", "Enter_DDR", "DDR_Completed",
    "gender", "reason_abducted", "reason_support"
  )
  for (nm in labelled) {
    out[[nm]] <- jcr_num(out[[nm]])
  }
  out
}

# Stata egen ..., by() treats missing keys as their own group.
jcr_na_level <- function(x) {
  x <- jcr_num(x)
  x[is.na(x)] <- -999
  x
}

jcr_mean_by <- function(x, ...) {
  keys <- interaction(..., drop = TRUE, lex.order = TRUE)
  ave(x, keys, FUN = function(z) mean(z, na.rm = TRUE))
}

jcr_rescale01 <- function(x) {
  rng <- range(x, na.rm = TRUE)
  (x - rng[[1]]) / (rng[[2]] - rng[[1]])
}

jcr_fa_score <- function(df, vars) {
  X <- as.data.frame(lapply(df[vars], jcr_num))
  ok <- stats::complete.cases(X)
  fa <- psych::fa(
    X[ok, , drop = FALSE],
    nfactors = 1,
    fm = "pa",
    rotate = "none",
    scores = "regression"
  )
  sc <- rep(NA_real_, nrow(df))
  sc[ok] <- as.numeric(fa$scores[, 1])
  sc
}

# Two-item district-wealth index: psych::fa allows two indicators; factanal does not.
jcr_fa_score_allow_missing <- function(df, vars) {
  X <- as.data.frame(lapply(df[vars], jcr_num))
  fa <- psych::fa(
    X,
    nfactors = 1,
    fm = "pa",
    rotate = "none",
    scores = "regression",
    missing = TRUE
  )
  as.numeric(fa$scores[, 1])
}
