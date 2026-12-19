# The shared teaching case of the course "Data, Algorithms, Responsibility".
# A fictitious emergency department in which a pulse oximeter, an early-warning score and
# triage form one chain. Every value is synthetic; every coefficient is a teaching assumption.
# No number describes a real device, a real score or a real hospital.
#
# Interface used by several labs:
#   early_warning_score(spo2, resp_rate, heart_rate, age)  -> predicted risk between 0 and 1
#   case_triage(score, threshold = case_triage_threshold)  -> factor "high" / "low"
#   oximeter_bias(sao2, pigmentation)                      -> mean overestimation in percentage points
#   case_index_patient()                                   -> one-row data frame, the index patient
#   make_case_cohort(n = 200, seed = 20261111)             -> data frame, row 1 = index patient

# Early-warning score (assumption): logistic score on centred vital signs and age
case_score_coefficients <- c(intercept = -1.8, spo2 = -0.35, resp_rate = 0.12, heart_rate = 0.02, age = 0.02)
case_score_centres <- c(spo2 = 92, resp_rate = 18, heart_rate = 90, age = 60)
case_triage_threshold <- 0.20   # score at or above this value: high triage priority

early_warning_score <- function(spo2, resp_rate, heart_rate, age) {
  b <- case_score_coefficients
  m <- case_score_centres
  stats::plogis(b[["intercept"]] +
                  b[["spo2"]] * (spo2 - m[["spo2"]]) +
                  b[["resp_rate"]] * (resp_rate - m[["resp_rate"]]) +
                  b[["heart_rate"]] * (heart_rate - m[["heart_rate"]]) +
                  b[["age"]] * (age - m[["age"]]))
}

case_triage <- function(score, threshold = case_triage_threshold) {
  factor(ifelse(score >= threshold, "high", "low"), levels = c("high", "low"))
}

# Pulse oximeter error (assumption): the reading overestimates arterial saturation, more so at low
# saturation and more so with darker skin pigmentation. The direction follows published findings
# (Sjoding et al. 2020, doi:10.1056/NEJMc2029240); the size is set for teaching.
oximeter_bias <- function(sao2, pigmentation) {
  below <- pmax(0, 95 - sao2)
  ifelse(pigmentation == "darker", 1.0 + 0.6 * below, 0.3 + 0.15 * below)
}

# The index patient of the case: SpO2 94% on the oximeter, SaO2 86% in the blood gas three hours later
case_index_patient <- function() {
  data.frame(id = "INDEX", age = 67, pigmentation = factor("darker", levels = c("lighter", "darker")),
             resp_rate = 22, heart_rate = 104, sao2 = 86, spo2 = 94)
}

make_case_cohort <- function(n = 200, seed = 20261111) {
  stopifnot(n >= 2)
  set.seed(seed)
  m <- n - 1
  hypox_group <- stats::rbinom(m, 1, 0.20)
  sao2 <- ifelse(hypox_group == 1, stats::rnorm(m, 85.5, 2.5), stats::rnorm(m, 95.5, 1.5))
  sao2 <- round(pmin(100, pmax(75, sao2)), 1)
  pigmentation <- factor(ifelse(stats::runif(m) < 0.30, "darker", "lighter"), levels = c("lighter", "darker"))
  others <- data.frame(
    id = sprintf("A%03d", seq_len(m)),
    age = round(stats::runif(m, 25, 90)),
    pigmentation = pigmentation,
    resp_rate = round(pmin(40, pmax(10, ifelse(hypox_group == 1, stats::rnorm(m, 24, 4), stats::rnorm(m, 18, 3))))),
    heart_rate = round(pmin(160, pmax(45, ifelse(hypox_group == 1, stats::rnorm(m, 102, 14), stats::rnorm(m, 88, 12))))),
    sao2 = sao2
  )
  others$spo2 <- round(pmin(100, others$sao2 + oximeter_bias(others$sao2, others$pigmentation) +
                              stats::rnorm(m, 0, 1.5)))
  cohort <- rbind(case_index_patient(), others)
  cohort$hypoxaemia <- as.integer(cohort$sao2 < 88)                    # reference: arterial blood gas
  cohort$score <- early_warning_score(cohort$spo2, cohort$resp_rate, cohort$heart_rate, cohort$age)
  cohort$triage <- case_triage(cohort$score)
  # Training label of the score: transfer to intensive care. It depends on hypoxaemia and on the
  # triage the patient received, so it records care decisions as well as illness (assumption).
  p_icu <- stats::plogis(-3.0 + 3.2 * cohort$hypoxaemia + 0.8 * (cohort$triage == "high") +
                           0.02 * (cohort$age - 60))
  cohort$icu_transfer <- stats::rbinom(n, 1, p_icu)
  cohort
}
