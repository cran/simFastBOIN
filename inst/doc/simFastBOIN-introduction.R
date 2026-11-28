## ----setup, include = FALSE---------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>")
library(simFastBOIN)

## -----------------------------------------------------------------------------
boin_lambda(target = 0.30)

## -----------------------------------------------------------------------------
bd <- boin_boundary(target = 0.30, max_n = 18, extrasafe = TRUE)
print(bd, cohort_size = 3)

## -----------------------------------------------------------------------------
decisions <- boin_decision_table(target = 0.30, max_n = 18)

print(decisions, cohort_size = 3)

## ----decision-plot, fig.width = 8, fig.height = 6, eval = requireNamespace("ggplot2", quietly = TRUE)----
plot(decisions)

## -----------------------------------------------------------------------------
boin_stopping_table(bd, cohort_size = 3)

## -----------------------------------------------------------------------------
oc <- sim_boin(
  target = 0.30,
  p_true = c(0.05, 0.15, 0.30, 0.45, 0.60),
  n_cohort = 10,
  cohort_size = 3,
  n_trials = 2000,
  seed = 123
)

oc

## -----------------------------------------------------------------------------
oc$sel_percent
oc$percent_no_mtd
oc$overdose$pct_patients

## -----------------------------------------------------------------------------
scenarios <- list(
  "MTD at dose 2" = c(0.15, 0.30, 0.45, 0.60, 0.75),
  "MTD at dose 4" = c(0.02, 0.06, 0.15, 0.30, 0.50),
  "All doses toxic" = c(0.40, 0.55, 0.65, 0.75, 0.85)
)

sim_boin_multi(
  target = 0.30,
  scenarios = scenarios,
  n_cohort = 10,
  cohort_size = 3,
  n_trials = 2000,
  seed = 123
)

## -----------------------------------------------------------------------------
safe_curve <- c(0.01, 0.02, 0.05, 0.12, 0.30)

plain <- sim_boin(target = 0.30, p_true = safe_curve, n_cohort = 12,
                  cohort_size = 3, n_trials = 1000, seed = 1)
titrated <- sim_boin(target = 0.30, p_true = safe_curve, n_cohort = 12,
                     cohort_size = 3, n_trials = 1000, titration = TRUE, seed = 1)

rbind(plain = plain$n_pts_dose, titrated = titrated$n_pts_dose)

## -----------------------------------------------------------------------------
standard <- sim_boin(target = 0.30, p_true = safe_curve, n_cohort = 8,
                     cohort_size = 3, n_trials = 1000, seed = 1)
accelerated <- sim_boin(target = 0.30, p_true = safe_curve, n_cohort = 8,
                        cohort_size = 3, n_trials = 1000, titration = TRUE,
                        titration_doses = 2, n_earlystop = 6, seed = 1)

round(rbind(standard = c(standard$sel_percent,
                         patients = standard$total_n_pts),
            accelerated = c(accelerated$sel_percent,
                            patients = accelerated$total_n_pts)), 1)

## ----include = FALSE----------------------------------------------------------
kojima <- utils::read.csv(system.file("reproduce", "results",
                                      "reproduce_Kojima2024.csv",
                                      package = "simFastBOIN"),
                          stringsAsFactors = FALSE)
kojima_aboin <- kojima[kojima$design == "ABOIN", ]

## -----------------------------------------------------------------------------
toxic_curve <- c(0.35, 0.45, 0.55, 0.65, 0.75)

c(
  plain = sim_boin(target = 0.30, p_true = toxic_curve, n_cohort = 12,
                   cohort_size = 3, n_trials = 1000, seed = 2)$percent_no_mtd,
  extrasafe = sim_boin(target = 0.30, p_true = toxic_curve, n_cohort = 12,
                       cohort_size = 3, n_trials = 1000, extrasafe = TRUE,
                       seed = 2)$percent_no_mtd
)

## -----------------------------------------------------------------------------
c(default = boin_decision_table(0.25, 9)["1", "3"],
  modified = boin_decision_table(0.25, 9, stay_on_1_of_3 = TRUE)["1", "3"])

## -----------------------------------------------------------------------------
skeleton <- c(0.10, 0.19, 0.30, 0.42, 0.54)
ibd <- iboin_boundary(target = 0.30, skeleton = skeleton, prior_ess = 3,
                      max_n = 30)
print(ibd, cohort_size = 3)

## -----------------------------------------------------------------------------
zhou <- list(
  "Scenario 3" = list(p_true = c(0.08, 0.15, 0.31, 0.45, 0.55),
                      skeleton = c(0.10, 0.19, 0.30, 0.42, 0.54), mtd = 3),
  "Scenario 9" = list(p_true = c(0.04, 0.08, 0.10, 0.18, 0.27),
                      skeleton = c(0.04, 0.09, 0.30, 0.40, 0.45), mtd = 5)
)
correct <- sapply(zhou, function(s) {
  run <- function(...) {
    oc <- sim_iboin(target = 0.30, p_true = s$p_true, skeleton = s$skeleton,
                    n_cohort = 10, cohort_size = 3, n_earlystop = 100,
                    n_trials = 2000, seed = 123, ...)
    unname(oc$sel_percent[s$mtd])
  }
  c(BOIN = run(prior_ess = 0), iBOIN = run(prior_ess = 3),
    "iBOIN, robust prior" = run(prior_ess = 3, robust = TRUE),
    "iBOIN, MTD from the data" = run(prior_ess = 3,
                                     select_with_prior = FALSE))
})
round(correct, 1)

## ----include = FALSE----------------------------------------------------------
read_result <- function(dir, file) {
  utils::read.csv(system.file(dir, "results", file, package = "simFastBOIN"),
                  stringsAsFactors = FALSE)
}
n_pass <- function(x) sum(x$judgement == "PASS")
n_explained <- function(x) sum(x$judgement == "EXPLAINED")
n_fail <- function(x) sum(x$judgement == "FAIL")

z21 <- read_result("reproduce", "reproduce_Zhou2021.csv")
z21_t1 <- z21[grepl("^Table 1", z21$item), ]
z21_sim <- z21[grepl("^Scenario", z21$item) &
                 z21$design %in% c("BOIN", "iBOIN", "iBOINR"), ]
z21_other <- z21_sim[z21_sim$judgement != "PASS", ]
z21_other_scenarios <- paste(unique(sub("^Scenario ", "", z21_other$item)),
                             collapse = " and ")

## -----------------------------------------------------------------------------
p_grade <- rbind(
  "Grade 0-1" = c(0.83, 0.75, 0.62, 0.51, 0.34, 0.19),
  "Grade 2" = c(0.12, 0.15, 0.18, 0.19, 0.16, 0.11),
  "Grade 3" = c(0.04, 0.07, 0.11, 0.14, 0.15, 0.11),
  "Grade 4" = c(0.01, 0.03, 0.09, 0.16, 0.35, 0.59)
)
oc_grade <- sim_gboin(target = 0.47 / 1.5, p_grade = p_grade,
                      score = c(0, 0.5, 1, 1.5), n_cohort = 10,
                      cohort_size = 3, n_earlystop = 100, n_trials = 2000,
                      seed = 123)
oc_grade
round(oc_grade$n_grade_dose, 2)

## ----include = FALSE----------------------------------------------------------
mtd_grade <- which.min(abs(oc_grade$p_true - 0.47 / 1.5))

## -----------------------------------------------------------------------------
p_dlt <- c(0.05, 0.15, 0.30, 0.45, 0.60)
oc_two <- sim_gboin(target = 0.30, p_grade = rbind(1 - p_dlt, p_dlt),
                    score = c(0, 1), n_cohort = 10, cohort_size = 3,
                    n_trials = 1000, seed = 123)
oc_bin <- sim_boin(target = 0.30, p_true = p_dlt, n_cohort = 10,
                   cohort_size = 3, n_trials = 1000, seed = 123)
identical(oc_two$sel_percent, oc_bin$sel_percent)

## ----include = FALSE----------------------------------------------------------
mu <- read_result("reproduce", "reproduce_Mu2019.csv")
mu_bd <- mu[mu$item == "Table 2", ]
mu_sim <- mu[mu$design == "gBOIN" & grepl("^Scenario", mu$item), ]
mu_fail_10 <- sum(mu_sim$judgement == "FAIL" & mu_sim$item == "Scenario 10")
udf <- read_result("validation", "compare-with-UnifiedDoseFinding.csv")
udf_count <- udf[udf$design == "elim_rule = count", ]
# The cells that fail, compared with the values of 'UnifiedDoseFinding'
# with the allowance of reproduce_Mu2019.R for 4,000 trials on both sides.
# For the numbers of patients, the tolerance in the comparison file is four
# standard errors plus 0.005, and the allowance four standard errors plus
# 0.05 for the rounding of the article.
mu_fail <- mu_sim[mu_sim$judgement == "FAIL", ]
udf_ref <- udf_count[match(paste(mu_fail$item, mu_fail$quantity),
                           paste(udf_count$item, udf_count$quantity)), ]
p_udf <- (mu_fail$published + udf_ref$UnifiedDoseFinding) / 200
allow_udf <- ifelse(grepl("^Selection", mu_fail$quantity),
                    400 * sqrt(p_udf * (1 - p_udf)) * sqrt(2 / 4000) + 0.5,
                    udf_ref$tolerance - 0.005 + 0.05)
mu_fail_udf <- sum(abs(mu_fail$published - udf_ref$UnifiedDoseFinding) >
                     allow_udf)

## -----------------------------------------------------------------------------
trials <- boin_simulate(
  target = 0.30,
  p_true = c(0.05, 0.15, 0.30, 0.45, 0.60),
  n_cohort = 10,
  cohort_size = 3,
  n_trials = 1000,
  seed = 123
)

trials

## -----------------------------------------------------------------------------
free <- boin_select_mtd(trials$n_pts, trials$n_tox, target = 0.30)
bounded <- boin_select_mtd(trials$n_pts, trials$n_tox, target = 0.30,
                           bound_mtd = TRUE)

table(free$mtd, bounded$mtd, useNA = "ifany")

## -----------------------------------------------------------------------------
round(boin_isotonic(trials$n_pts[1:5, ], trials$n_tox[1:5, ]), 3)

## -----------------------------------------------------------------------------
oc_3p3(p_true = c(0.05, 0.15, 0.25, 0.45, 0.60))

## -----------------------------------------------------------------------------
expanded <- oc_3p3(p_true = c(0.05, 0.15, 0.25, 0.45, 0.60),
                   mtd_rule = "expand")

round(expanded$sel_percent, 1)
round(expanded$total_n_pts, 2)

## -----------------------------------------------------------------------------
decision_table_3p3(mtd_rule = "expand")

## -----------------------------------------------------------------------------
scenarios_two <- scenarios[c("MTD at dose 2", "MTD at dose 4")]
truth <- oc_scenarios(scenarios_two, target = 0.30)
truth

boin_two <- sim_boin_multi(target = 0.30, scenarios = scenarios_two,
                           n_cohort = 10, cohort_size = 3, n_trials = 2000,
                           seed = 123)
three_two <- lapply(scenarios_two, function(p) oc_3p3(p_true = p))

results <- oc_results(BOIN = boin_two, "3+3" = three_two)
comparison <- oc_compare(BOIN = boin_two, "3+3" = three_two, truth = truth)
comparison

## ----include = FALSE----------------------------------------------------------
correct_4 <- function(design) {
  comparison$pct_correct[comparison$design == design &
                           comparison$scenario == "MTD at dose 4"]
}

## ----results-plot, fig.width = 7, fig.height = 4.5, eval = requireNamespace("ggplot2", quietly = TRUE)----
plot(results)

## ----compare-plot, fig.width = 7, fig.height = 6, eval = requireNamespace("ggplot2", quietly = TRUE)----
plot(comparison)

## ----eval = FALSE-------------------------------------------------------------
# reference <- BOIN::get.oc(
#   target = 0.30, p.true = c(0.05, 0.15, 0.25, 0.45, 0.60),
#   ncohort = 20, cohortsize = 3, n.earlystop = 18,
#   ntrial = 1000, seed = 6
# )
# 
# ours <- sim_boin(
#   target = 0.30, p_true = c(0.05, 0.15, 0.25, 0.45, 0.60),
#   n_cohort = 20, cohort_size = 3, n_earlystop = 18,
#   n_trials = 1000, seed = 6
# )
# 
# all.equal(unname(ours$sel_percent), reference$selpercent)
# all.equal(unname(ours$n_pts_dose), reference$npatients)

