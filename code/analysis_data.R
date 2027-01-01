# replicateEverything provenance: translation (Stata -> R)
# Analysis dataset for Humphreys and Weinstein, JCR 2007.
# Reconstructs JCRREP.do recodes. Posted data use r_education, Lome_Renege,
# Start_Business, reason_support, Faction_Rand, and SF_Rand rather than the
# truncated names in the original do-file.
# Study repo: https://github.com/replicate-anything/rep-10.1177-0022002707302790

library(psych)

# Prep helpers used only by this analysis dataset.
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

make_analysis_data <- function(data) {
  d <- jcr_plain_df(data)

  fl <- d$Faction_00
  repl <- function(cur, src) ifelse(is.na(cur) | cur == 6, src, cur)
  for (v in c("Faction_99", "Faction_98", "Faction_97", "Faction_96", "Faction_92", "Join_91")) {
    fl <- repl(fl, d[[v]])
  }
  fl[d$surveyid == 12040] <- 4
  d$Faction_Last <- fl
  d$SLA <- as.numeric(fl == 1)
  d$RUF <- as.numeric(fl == 2)
  d$AFRC <- as.numeric(fl == 3)
  d$CDF <- as.numeric(fl == 4)
  d$WSB <- as.numeric(fl == 5)
  d$NONE <- as.numeric(fl == 6)

  pvars <- c(
    "P_Complain_local", "P_Complain_Freetown", "P_Complain_Trad", "P_Complain_Faction",
    "P_Complain_NGOs", "P_Complain_Elections", "P_Complain_Peaceful",
    "P_Complain_Internat", "P_Complain_Fight"
  )
  top <- apply(d[pvars], 1, function(z) if (all(is.na(z))) NA_real_ else max(z, na.rm = TRUE))
  d$DELINKED <- as.numeric(d$P_Complain_Faction != top)
  d$DELINKED[is.na(d$P_Complain_Faction)] <- NA
  d$DELINKED[d$Free_time == 5 | d$Start_Business == 5] <- 0

  d$EMPLOY <- ifelse(is.na(d$r_job_now), NA, 1)
  d$EMPLOY[d$r_job_now %in% c(0, 11, 12)] <- 0

  d$DEMBELIEF <- ifelse(is.na(d$P_Complain_Elections), NA, 0)
  d$DEMBELIEF[!is.na(d$P_Complain_Elections) & d$P_Complain_Elections == top] <- 1
  d$DEMBELIEF[!is.na(d$P_Complain_Freetown) & d$P_Complain_Freetown == top] <- 1
  d$DEMBELIEF[!is.na(d$P_Complain_local) & d$P_Complain_local == top] <- 1

  d$ACCEPTED <- as.numeric((d$Prob_Acc_Fam_Today + d$Prob_Acc_Neighb_Today) == 6)
  d$ACCEPTED[is.na(d$Prob_Acc_Fam_Today) | is.na(d$Prob_Acc_Neighb_Today)] <- NA

  renege_vars <- c(
    "Renege_Gov", "Renege_SLA", "Renege_RUF", "Renege_AFRC",
    "Renege_CDF", "Renege_WSB", "Renege_People", "Renege_Other"
  )
  n_renege <- rowSums(vapply(renege_vars, function(v) ifelse(is.na(d[[v]]), 0, d[[v]]), numeric(nrow(d))))
  d$DISTRUST <- as.numeric(d$Lome_Renege == 2)
  d$DISTRUST[is.na(d$Lome_Renege)] <- NA
  own <- list(
    c("SLA", "Renege_SLA"), c("RUF", "Renege_RUF"), c("AFRC", "Renege_AFRC"),
    c("CDF", "Renege_CDF"), c("WSB", "Renege_WSB")
  )
  for (pair in own) {
    hit <- n_renege == 1 & d[[pair[[2]]]] == 1 & d[[pair[[1]]]] == 1
    hit[is.na(hit)] <- FALSE
    d$DISTRUST[hit] <- 0
  }

  d$DISSATISFIED <- ifelse(is.na(d$Lome_Worst), NA, 0)
  d$DISSATISFIED[d$SLA == 1 & d$Lome_Worst == 2] <- 1
  d$DISSATISFIED[d$RUF == 1 & d$Lome_Worst == 3] <- 1
  d$DISSATISFIED[d$AFRC == 1 & d$Lome_Worst == 4] <- 1
  d$DISSATISFIED[d$CDF == 1 & d$Lome_Worst == 5] <- 1
  d$DISSATISFIED[d$WSB == 1 & d$Lome_Worst == 6] <- 1

  d$MENDE <- as.numeric(d$Tribe1 == 1)
  d$MENDE[is.na(d$Tribe1)] <- NA

  # Original do-file leaves missing education at 0.
  d$EDUCATE <- 0
  d$EDUCATE[!is.na(d$r_education) & d$r_education > 1] <- 1
  d$EDUCATE[!is.na(d$r_education) & d$r_education > 3] <- 2

  d$POOR <- as.numeric(d$walls == 1)
  d$POOR[is.na(d$walls)] <- NA

  d$OFFICER <- as.numeric(d$rank_2 >= 8 & d$rank_2 < 16)
  d$OFFICER[is.na(d$rank_2)] <- NA
  d$OFFICER[!is.na(d$rank_2) & d$rank_2 %in% c(16, 21)] <- 1

  abuse_vars <- c(
    "Food_regular", "Food_whenever", "trouble_steal_civ", "trouble_rape_civ",
    "trouble_amputate_civ", "Food_forced", "Prot_Civ", "Edu_Civ"
  )
  abuse_score <- jcr_fa_score(d, abuse_vars)
  if (stats::cor(abuse_score, d$trouble_steal_civ, use = "complete.obs") < 0) {
    abuse_score <- -abuse_score
  }
  d$ABUSE_C <- jcr_rescale01(abuse_score)

  d$SFD_ABUSE <- jcr_mean_by(
    d$ABUSE_C,
    jcr_na_level(d$SF_Rand),
    jcr_na_level(d$RESPLOC_L2),
    jcr_na_level(d$Period)
  )
  d$FCH_ABUSE <- jcr_mean_by(
    d$ABUSE_C,
    jcr_na_level(d$Faction_Rand),
    jcr_na_level(d$RESPLOC_L3),
    jcr_na_level(d$Period)
  )
  d$ABUSIVE <- (d$FCH_ABUSE + d$SFD_ABUSE) / 2
  d$ABUSIVE[is.na(d$ABUSIVE)] <- d$FCH_ABUSE[is.na(d$ABUSIVE)]
  d$ABUSIVE[is.na(d$ABUSIVE)] <- d$SFD_ABUSE[is.na(d$ABUSIVE)]

  wealth_score <- jcr_fa_score_allow_missing(d, c("D_p0food", "D_rent"))
  # Higher score is coded so that the published appendix mean is 0.28.
  d$DIST_WEALTH <- 1 - jcr_rescale01(wealth_score)

  suf_map <- tapply(d$ABUSIVE, d$RESPLOC_L3, mean, na.rm = TRUE)
  d$SUFFERING <- as.numeric(suf_map[as.character(d$SURV_LOC_L3)])
  ft <- mean(d$SUFFERING[d$SURV_LOC_L1 == 3], na.rm = TRUE)
  d$SUFFERING[d$SURV_LOC_L3 %in% c(301000, 302000)] <- ft

  d$GO_DDR <- 2 - d$Enter_DDR
  d$COMPLETE_DDR <- d$GO_DDR
  d$COMPLETE_DDR[d$DDR_Completed == 2] <- 0
  d$PER_DEMOB <- ave(d$GO_DDR, d$SURV_LOC_L3, FUN = function(z) mean(z, na.rm = TRUE))

  d <- d[!is.na(d$surveyid), , drop = FALSE]
  d
}
