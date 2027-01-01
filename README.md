# Humphreys & Weinstein (2007) — Demobilization and Reintegration

Folder-backed R replication of [10.1177/0022002707302790](https://doi.org/10.1177/0022002707302790), *Journal of Conflict Resolution* 51(4): 531–567.

Study repository: [replicate-anything/rep-10.1177-0022002707302790](https://github.com/replicate-anything/rep-10.1177-0022002707302790).

This repository is an R translation of the authors’ posted Stata materials (`JCRDATA.dta`, `JCRREP.do`). The original Columbia URLs are no longer reliably available; the same files are mirrored at [macartan.github.io/code/jcr2007](https://macartan.github.io/code/jcr2007/).

## Run

From this study folder. Display uses baked files in `outputs/`:

```r
library(replicateEverything)
run_replication("local", "tab_4", format = TRUE)
```

## Layout

```
replication.yml
data/JCRDATA.dta
code/
outputs/
truth/
tests/substantive/
tests/testthat/
```

## What is claimed

| Exhibit | Status |
|---------|--------|
| Table 1 | Conceptual 2×2 for sampling-bias algebra; not a computed exhibit |
| Tables 2–7 | Onboarded in R |
| Table 8 | Onboarded as an R translation of `psmatch2`; matching ATTs may differ from Stata |
| Appendix summary statistics | Onboarded in R |
| Figures | None in the published article |
| Extra do-file material after `exit` | Footnote / unreported checks; not claimed |

## Data notes

The posted analysis file does not contain every name used in `JCRREP.do`. The R prep maps:

- `r_educa` → `r_education`
- `Lome_Ren` → `Lome_Renege`
- `Start_B` → `Start_Business`
- `reason_suppor` → `reason_support`
- `Renege_Peo` → `Renege_People`
- `ABUSE_C` reconstructed by principal-factor analysis of the civilian-abuse items
- `Faction_R` / `SF_R` → `Faction_Rand` / `SF_Rand`

`JCRREP.do` also refers to `DEMB` / `DEMBE` in two `ttest` / `psmatch2` lines; the constructed outcome is `DEMBELIEF`.

The survey microdata were posted by the authors as public replication materials. This repo ships the analysis file only.

Explained and unexplained deviations are recorded in `notes/mismatches.md`.

## Tests

```r
testthat::test_dir("tests/testthat")
replicateEverything::check_and_bake_study(".", build_artifacts = TRUE)
```

## Credits

Humphreys, Macartan, and Jeremy M. Weinstein. 2007. “Demobilization and Reintegration.” *Journal of Conflict Resolution* 51(4): 531–567.
