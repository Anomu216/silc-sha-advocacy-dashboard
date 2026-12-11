# ==============================================================================
# prepare_public_data.R
# ==============================================================================
# Run ONCE locally before pushing to GitHub or deploying to shinyapps.io:
#   Rscript prepare_public_data.R
#
# Reads your PRIVATE SILC_Master_Analysis.dta, computes ONLY aggregated
# summaries (outcomes, baseline sociodemographics, and Modified Poisson table),
# and writes them to ./public_data/. No participant-level rows are ever written.
# ==============================================================================

source("global.R")

if (!file.exists(PATHS$dta)) {
  stop("Private Stata file not found at: ", PATHS$dta)
}

dir.create(PUBLIC_DIR, showWarnings = FALSE, recursive = TRUE)

readr::write_csv(ANALYTICS$sc_wave_agg,  PATHS$pub_sc_wave)
readr::write_csv(ANALYTICS$grp_wave_agg, PATHS$pub_grp_wave)
if (nrow(ANALYTICS$fp_df) > 0) {
  readr::write_csv(ANALYTICS$fp_df, PATHS$pub_forest)
}
if (nrow(ANALYTICS$demo_cat_agg) > 0) {
  readr::write_csv(ANALYTICS$demo_cat_agg, PATHS$pub_demo_cat)
}
if (nrow(ANALYTICS$demo_cont_agg) > 0) {
  readr::write_csv(ANALYTICS$demo_cont_agg, PATHS$pub_demo_cont)
}

cat("Saved privacy-safe aggregated files to:", PUBLIC_DIR, "\n")
cat(" -", PATHS$pub_sc_wave, "\n")
cat(" -", PATHS$pub_grp_wave, "\n")
cat(" -", PATHS$pub_forest, "\n")
cat(" -", PATHS$pub_demo_cat, "\n")
cat(" -", PATHS$pub_demo_cont, "\n")
cat("Regression status:", ANALYTICS$fp_msg, "\n")
