#' Simulated auto insurance frequency data with known ground truth
#'
#' Simulated data to imitate some aspects of frequency rating for auto
#' insurance. The ground truth relativities are known, allowing evaluation of
#' how well models recover the true underlying structure. The base frequency is
#' 5\%, with age/gender relativities (e.g. 4.65x for a 17-year-old male, 2.55x
#' for a 17-year-old female). Includes correlated and uncorrelated noise
#' features to test model selection.
#'
#' @usage data(dt_sims)
#'
#' @format A data frame with 1,000,000 rows and 93 columns:
#' \describe{
#'   \item{age}{Driver age in years (17-99). Distribution from sim_profiles.xlsx}
#'   \item{unique_id}{Unique row identifier (1-based)}
#'   \item{gender_corr_1}{Numeric feature correlated with gender. Uniform(-0.5, 0.5). Used to generate gender via logistic model}
#'   \item{gender_corr_2}{Numeric feature correlated with gender. Normal(0, 3). Used to generate gender via logistic model}
#'   \item{gender}{"M" or "F". Generated from logistic model: logit(P(F)) = 5 * gender_corr_1 + 0.5 * gender_corr_2}
#'   \item{gt_intercept_freq}{Ground truth base frequency: 0.05 (5\%) for all rows}
#'   \item{gt_intercept_sev}{Ground truth base severity: 500 for all rows}
#'   \item{gt_age}{Ground truth age-gender relativity. Varies by age and gender, from sim_profiles.xlsx}
#'   \item{noncor_1}{Uncorrelated noise feature 1. Normal(0, 1), independent of all other features. This is the only noncor feature with a ground truth effect}
#'   \item{noncor_2}{Uncorrelated noise feature 2. Normal(0, 1), independent, no ground truth effect}
#'   \item{noncor_3}{Uncorrelated noise feature 3. Normal(0, 1), independent, no ground truth effect}
#'   \item{noncor_4}{Uncorrelated noise feature 4. Normal(0, 1), independent, no ground truth effect}
#'   \item{noncor_5}{Uncorrelated noise feature 5. Normal(0, 1), independent, no ground truth effect}
#'   \item{noncor_6}{Uncorrelated noise feature 6. Normal(0, 1), independent, no ground truth effect}
#'   \item{noncor_7}{Uncorrelated noise feature 7. Normal(0, 1), independent, no ground truth effect}
#'   \item{noncor_8}{Uncorrelated noise feature 8. Normal(0, 1), independent, no ground truth effect}
#'   \item{noncor_9}{Uncorrelated noise feature 9. Normal(0, 1), independent, no ground truth effect}
#'   \item{noncor_10}{Uncorrelated noise feature 10. Normal(0, 1), independent, no ground truth effect}
#'   \item{noncor_11}{Uncorrelated noise feature 11. Normal(0, 1), independent, no ground truth effect}
#'   \item{noncor_12}{Uncorrelated noise feature 12. Normal(0, 1), independent, no ground truth effect}
#'   \item{noncor_13}{Uncorrelated noise feature 13. Normal(0, 1), independent, no ground truth effect}
#'   \item{noncor_14}{Uncorrelated noise feature 14. Normal(0, 1), independent, no ground truth effect}
#'   \item{noncor_15}{Uncorrelated noise feature 15. Normal(0, 1), independent, no ground truth effect}
#'   \item{noncor_16}{Uncorrelated noise feature 16. Normal(0, 1), independent, no ground truth effect}
#'   \item{noncor_17}{Uncorrelated noise feature 17. Normal(0, 1), independent, no ground truth effect}
#'   \item{noncor_18}{Uncorrelated noise feature 18. Normal(0, 1), independent, no ground truth effect}
#'   \item{noncor_19}{Uncorrelated noise feature 19. Normal(0, 1), independent, no ground truth effect}
#'   \item{noncor_20}{Uncorrelated noise feature 20. Normal(0, 1), independent, no ground truth effect}
#'   \item{gt_noncor_1}{Ground truth relativity for noncor_1: exp(noncor_1 * 0.3). Varies by row}
#'   \item{gt_noncor_2}{Ground truth relativity for noncor_2: always 1.0 (no effect)}
#'   \item{gt_noncor_3}{Ground truth relativity for noncor_3: always 1.0 (no effect)}
#'   \item{gt_noncor_4}{Ground truth relativity for noncor_4: always 1.0 (no effect)}
#'   \item{gt_noncor_5}{Ground truth relativity for noncor_5: always 1.0 (no effect)}
#'   \item{gt_noncor_6}{Ground truth relativity for noncor_6: always 1.0 (no effect)}
#'   \item{gt_noncor_7}{Ground truth relativity for noncor_7: always 1.0 (no effect)}
#'   \item{gt_noncor_8}{Ground truth relativity for noncor_8: always 1.0 (no effect)}
#'   \item{gt_noncor_9}{Ground truth relativity for noncor_9: always 1.0 (no effect)}
#'   \item{gt_noncor_10}{Ground truth relativity for noncor_10: always 1.0 (no effect)}
#'   \item{gt_noncor_11}{Ground truth relativity for noncor_11: always 1.0 (no effect)}
#'   \item{gt_noncor_12}{Ground truth relativity for noncor_12: always 1.0 (no effect)}
#'   \item{gt_noncor_13}{Ground truth relativity for noncor_13: always 1.0 (no effect)}
#'   \item{gt_noncor_14}{Ground truth relativity for noncor_14: always 1.0 (no effect)}
#'   \item{gt_noncor_15}{Ground truth relativity for noncor_15: always 1.0 (no effect)}
#'   \item{gt_noncor_16}{Ground truth relativity for noncor_16: always 1.0 (no effect)}
#'   \item{gt_noncor_17}{Ground truth relativity for noncor_17: always 1.0 (no effect)}
#'   \item{gt_noncor_18}{Ground truth relativity for noncor_18: always 1.0 (no effect)}
#'   \item{gt_noncor_19}{Ground truth relativity for noncor_19: always 1.0 (no effect)}
#'   \item{gt_noncor_20}{Ground truth relativity for noncor_20: always 1.0 (no effect)}
#'   \item{cor_1}{Correlated noise feature 1. Normal(0, 1), pairwise correlation 0.8 with all other cor_ features. This is the only cor feature with a ground truth effect}
#'   \item{cor_2}{Correlated noise feature 2. Normal(0, 1), pairwise correlation 0.8, no ground truth effect}
#'   \item{cor_3}{Correlated noise feature 3. Normal(0, 1), pairwise correlation 0.8, no ground truth effect}
#'   \item{cor_4}{Correlated noise feature 4. Normal(0, 1), pairwise correlation 0.8, no ground truth effect}
#'   \item{cor_5}{Correlated noise feature 5. Normal(0, 1), pairwise correlation 0.8, no ground truth effect}
#'   \item{cor_6}{Correlated noise feature 6. Normal(0, 1), pairwise correlation 0.8, no ground truth effect}
#'   \item{cor_7}{Correlated noise feature 7. Normal(0, 1), pairwise correlation 0.8, no ground truth effect}
#'   \item{cor_8}{Correlated noise feature 8. Normal(0, 1), pairwise correlation 0.8, no ground truth effect}
#'   \item{cor_9}{Correlated noise feature 9. Normal(0, 1), pairwise correlation 0.8, no ground truth effect}
#'   \item{cor_10}{Correlated noise feature 10. Normal(0, 1), pairwise correlation 0.8, no ground truth effect}
#'   \item{cor_11}{Correlated noise feature 11. Normal(0, 1), pairwise correlation 0.8, no ground truth effect}
#'   \item{cor_12}{Correlated noise feature 12. Normal(0, 1), pairwise correlation 0.8, no ground truth effect}
#'   \item{cor_13}{Correlated noise feature 13. Normal(0, 1), pairwise correlation 0.8, no ground truth effect}
#'   \item{cor_14}{Correlated noise feature 14. Normal(0, 1), pairwise correlation 0.8, no ground truth effect}
#'   \item{cor_15}{Correlated noise feature 15. Normal(0, 1), pairwise correlation 0.8, no ground truth effect}
#'   \item{cor_16}{Correlated noise feature 16. Normal(0, 1), pairwise correlation 0.8, no ground truth effect}
#'   \item{cor_17}{Correlated noise feature 17. Normal(0, 1), pairwise correlation 0.8, no ground truth effect}
#'   \item{cor_18}{Correlated noise feature 18. Normal(0, 1), pairwise correlation 0.8, no ground truth effect}
#'   \item{cor_19}{Correlated noise feature 19. Normal(0, 1), pairwise correlation 0.8, no ground truth effect}
#'   \item{cor_20}{Correlated noise feature 20. Normal(0, 1), pairwise correlation 0.8, no ground truth effect}
#'   \item{gt_cor_1}{Ground truth relativity for cor_1: exp(cor_1 * 0.3). Varies by row}
#'   \item{gt_cor_2}{Ground truth relativity for cor_2: always 1.0 (no effect)}
#'   \item{gt_cor_3}{Ground truth relativity for cor_3: always 1.0 (no effect)}
#'   \item{gt_cor_4}{Ground truth relativity for cor_4: always 1.0 (no effect)}
#'   \item{gt_cor_5}{Ground truth relativity for cor_5: always 1.0 (no effect)}
#'   \item{gt_cor_6}{Ground truth relativity for cor_6: always 1.0 (no effect)}
#'   \item{gt_cor_7}{Ground truth relativity for cor_7: always 1.0 (no effect)}
#'   \item{gt_cor_8}{Ground truth relativity for cor_8: always 1.0 (no effect)}
#'   \item{gt_cor_9}{Ground truth relativity for cor_9: always 1.0 (no effect)}
#'   \item{gt_cor_10}{Ground truth relativity for cor_10: always 1.0 (no effect)}
#'   \item{gt_cor_11}{Ground truth relativity for cor_11: always 1.0 (no effect)}
#'   \item{gt_cor_12}{Ground truth relativity for cor_12: always 1.0 (no effect)}
#'   \item{gt_cor_13}{Ground truth relativity for cor_13: always 1.0 (no effect)}
#'   \item{gt_cor_14}{Ground truth relativity for cor_14: always 1.0 (no effect)}
#'   \item{gt_cor_15}{Ground truth relativity for cor_15: always 1.0 (no effect)}
#'   \item{gt_cor_16}{Ground truth relativity for cor_16: always 1.0 (no effect)}
#'   \item{gt_cor_17}{Ground truth relativity for cor_17: always 1.0 (no effect)}
#'   \item{gt_cor_18}{Ground truth relativity for cor_18: always 1.0 (no effect)}
#'   \item{gt_cor_19}{Ground truth relativity for cor_19: always 1.0 (no effect)}
#'   \item{gt_cor_20}{Ground truth relativity for cor_20: always 1.0 (no effect)}
#'   \item{gt_freq}{Ground truth frequency: gt_intercept_freq * gt_age * gt_noncor_1 * gt_cor_1. Product of all gt_ columns except gt_intercept_sev}
#'   \item{gt_sev}{Ground truth severity: gt_intercept_sev * gt_noncor_1}
#'   \item{ex}{Exposure in years. 50\% of rows have ex = 1; remaining are Uniform(0.03, 1)}
#'   \item{nu_cl}{Number of claims. Poisson(ex * gt_freq). Primary model target}
#'   \item{incurred}{Total incurred loss. Sum of nu_cl Gamma(shape=1, scale=gt_sev) draws. Zero when nu_cl = 0}
#' }
#'
#' @details
#' The simulation is designed to test:
#' \itemize{
#'   \item Whether a model can recover age/gender relativities from the ground truth
#'   \item Whether regularisation correctly selects noncor_1 and cor_1 as the only predictive noise features
#'   \item How correlated features (cor_1 through cor_20, pairwise r=0.8) affect variable selection
#'   \item Performance metric evaluation when the true answer is known
#' }
#'
#' Ground truth frequency = 0.05 * gt_age * exp(noncor_1 * 0.3) * exp(cor_1 * 0.3)
#'
#' Seeds used: age/gender (2023), noncor features (2023), cor features (2024),
#' exposure (2025), claims (2026), severity (2026).
#'
#' @source Simulated by Alan Chalk for CAS Monograph 16 case studies.
"dt_sims"
