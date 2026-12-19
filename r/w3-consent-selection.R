# Lab W3 · Who is missing when only those who consent are in the data
# Data, Algorithms, Responsibility · Course, workshop W3 (teaching unit 11)
# All data are synthetic. Risks and consent probabilities are teaching assumptions;
# no number describes a real hospital, a real study or a real consent process.
# Run in a fresh session from the repository root:  Rscript r/w3-consent-selection.R
# Stand-alone runs write figures and tables to ./output (or to the folder in DAR_OUTPUT).

## ---- w3-setup ----
# Locate the folder with style.R and course.R, whatever the working directory
script_dir <- local({
  arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  here <- if (length(arg) == 1) dirname(gsub("~+~", " ", sub("^--file=", "", arg), fixed = TRUE)) else "."
  candidates <- c(here, "r", ".", "../r")
  candidates[file.exists(file.path(candidates, "style.R"))][1]
})
source(file.path(script_dir, "style.R"))
source(file.path(script_dir, "course.R"))

## ---- w3-packages ----
library(ggplot2)

## ---- w3-population ----
# Part A (unit 11): a synthetic emergency department population of 5,000 adults.
# The research extract for developing the early-warning score contains only people
# who signed a broad consent during their stay.
set.seed(20261113)
n <- 5000
population <- data.frame(id = sprintf("P%04d", seq_len(n)))
population$age <- round(pmin(95, pmax(18, rnorm(n, 62, 17))))                  # years
population$age_group <- factor(ifelse(population$age >= 65, "65 and older", "18 to 64"),
                               levels = c("18 to 64", "65 and older"))
# Severity score at arrival, 0 to 14 points; older people arrive somewhat sicker (assumption)
population$severity <- pmin(14, rpois(n, 2.4 + 0.04 * pmax(0, population$age - 50)))
population$severity_band <- cut(population$severity, c(-1, 2, 4, 6, 14),
                                labels = c("0-2", "3-4", "5-6", "7 or more"))
# Outcome: deterioration within 24 hours; risk rises steeply with severity (assumption)
p_event <- plogis(-3.4 + 0.02 * (population$age - 60) + 0.05 * population$severity +
                    0.05 * population$severity^2)
population$deterioration <- rbinom(n, 1, p_event)
# Consent (assumption): sicker and older people are less often able to sign, or are not
# asked before they are transferred or discharged; there is no proxy consent
p_consent <- plogis(1.8 - 0.30 * population$severity - 0.03 * (population$age - 60))
population$consent <- rbinom(n, 1, p_consent)
consenters <- population[population$consent == 1, ]

overview <- data.frame(
  group = c("Full population", "Consenters (extract)", "Not consenting"),
  people = c(n, nrow(consenters), n - nrow(consenters)),
  events = c(sum(population$deterioration), sum(consenters$deterioration),
             sum(population$deterioration[population$consent == 0])),
  mean_age = c(mean(population$age), mean(consenters$age), mean(population$age[population$consent == 0])),
  mean_severity = c(mean(population$severity), mean(consenters$severity),
                    mean(population$severity[population$consent == 0]))
)
overview$deterioration <- mapply(format_prop, overview$events, overview$people)
print(data.frame(group = overview$group, deterioration = overview$deterioration,
                 mean_age = round(overview$mean_age, 1), mean_severity = round(overview$mean_severity, 2)),
      row.names = FALSE)

rate_population <- mean(population$deterioration)
rate_consenters <- mean(consenters$deterioration)
# Target values of the synthetic population (seed 20261113)
stopifnot(
  nrow(population) == 5000,
  nrow(consenters) == 3367,
  sum(population$deterioration) == 418,
  sum(consenters$deterioration) == 199,
  rate_consenters < rate_population                 # consenters have fewer events
)

## ---- w3-who-consents ----
# Consent by severity band and by age group, each with its denominator and exact 95% interval
by_band <- do.call(rbind, lapply(split(population, population$severity_band), function(d) {
  data.frame(severity = d$severity_band[1], people = nrow(d),
             consented = format_prop(sum(d$consent), nrow(d)),
             events_all = sum(d$deterioration), events_kept = sum(d$deterioration[d$consent == 1]))
}))
print(by_band, row.names = FALSE)
by_age <- do.call(rbind, lapply(split(population, population$age_group), function(d) {
  data.frame(age_group = d$age_group[1], people = nrow(d),
             consented = format_prop(sum(d$consent), nrow(d)))
}))
print(by_age, row.names = FALSE)

consent_share <- tapply(population$consent, population$severity_band, mean)
stopifnot(consent_share[["7 or more"]] < consent_share[["0-2"]] / 2,
          identical(by_band$events_all, c(64L, 116L, 128L, 110L)),
          identical(by_band$events_kept, c(52L, 71L, 48L, 28L)))

## ---- fig-w3-consent ----
consent_plot_data <- do.call(rbind, lapply(
  split(population, list(population$severity_band, population$age_group)), function(d) {
    ci <- prop_ci(sum(d$consent), nrow(d))
    data.frame(severity_band = d$severity_band[1], age_group = d$age_group[1], n = nrow(d),
               share = ci[["estimate"]], lower = ci[["lower"]], upper = ci[["upper"]])
  }))
p_consent_plot <- ggplot(consent_plot_data,
                         aes(severity_band, share, colour = age_group, shape = age_group, group = age_group)) +
  geom_line(aes(linetype = age_group), position = position_dodge(width = 0.3)) +
  geom_pointrange(aes(ymin = lower, ymax = upper), position = position_dodge(width = 0.3)) +
  scale_colour_manual(values = unname(dar_colours[c("blue", "orange")])) +
  scale_shape_manual(values = dar_shapes[1:2]) +
  scale_linetype_manual(values = dar_linetypes[1:2]) +
  scale_y_continuous(labels = function(x) dar_percent(x, 0), limits = c(0, 1)) +
  labs(x = "Severity score at arrival (points)", y = "Share who signed the consent (95% CI)",
       colour = NULL, shape = NULL, linetype = NULL,
       caption = "Synthetic population, n = 5,000; consent probabilities are a teaching assumption.") +
  theme_dar()
show_figure(p_consent_plot, "w3-consent-by-severity.png")

## ---- w3-models ----
# Part B (unit 11): the same simple logistic model (age and severity, linear), trained once on the
# consenters and once on the full population. Deployment meets the full population.
fit_consenters <- glm(deterioration ~ age + severity, family = binomial, data = consenters)
fit_population <- glm(deterioration ~ age + severity, family = binomial, data = population)
population$risk_consenter_model  <- predict(fit_consenters, newdata = population, type = "response")
population$risk_population_model <- predict(fit_population, newdata = population, type = "response")

# Calibration-in-the-large: mean predicted risk against observed event rate, and the calibration
# intercept (0 = ideal; above 0 means the model underestimates risk)
calibration_intercept <- function(p, y) unname(coef(glm(y ~ offset(qlogis(p)), family = binomial))[1])
evaluate <- function(label, trained_on, evaluated_on, p, y) {
  data.frame(model = label, trained_on = trained_on, evaluated_on = evaluated_on,
             n_eval = length(y), events_eval = sum(y), auc = auc_rank(p, y),
             mean_predicted = mean(p), observed = mean(y),
             difference_pp = 100 * (mean(p) - mean(y)), calib_intercept = calibration_intercept(p, y))
}
in_extract <- population$consent == 1
results <- rbind(
  evaluate("A", "Full population", "Full population",
           population$risk_population_model, population$deterioration),
  evaluate("B", "Consenters", "Consenters (what the project reports)",
           population$risk_consenter_model[in_extract], population$deterioration[in_extract]),
  evaluate("C", "Consenters", "Full population (what deployment meets)",
           population$risk_consenter_model, population$deterioration)
)
print(data.frame(row = results$model, trained_on = c("population", "consenters", "consenters"),
                 evaluated_on = c("population", "consenters", "population"), n = results$n_eval,
                 events = results$events_eval, auc = sprintf("%.3f", results$auc),
                 predicted = dar_percent(results$mean_predicted), observed = dar_percent(results$observed),
                 intercept = sprintf("%.2f", results$calib_intercept)), row.names = FALSE)

stopifnot(
  abs(results$auc[3] - results$auc[1]) < 0.005,       # ranking in the full population barely changes
  results$auc[2] < results$auc[1] - 0.04,              # the extract under-reports discrimination
  results$mean_predicted[3] < results$observed[3],     # the consenter model underestimates risk
  identical(sprintf("%.3f", results$auc), c("0.792", "0.729", "0.792")),
  identical(dar_percent(results$mean_predicted), c("8.4%", "5.9%", "7.8%"))
)

## ---- w3-by-band ----
# Where does the underestimation fall? Predicted against observed risk per severity band
calibration_by_band <- do.call(rbind, lapply(split(population, population$severity_band), function(d) {
  data.frame(severity = d$severity_band[1], people = nrow(d),
             observed = format_prop(sum(d$deterioration), nrow(d)),
             model_A = dar_percent(mean(d$risk_population_model)),
             model_C = dar_percent(mean(d$risk_consenter_model)))
}))
print(calibration_by_band, row.names = FALSE)
severe <- population$severity_band == "7 or more"
gap_severe_pp <- 100 * (mean(population$deterioration[severe]) - mean(population$risk_consenter_model[severe]))
stopifnot(gap_severe_pp > 10,   # the shortfall is concentrated where risk is highest
          identical(dar_percent(mean(population$risk_consenter_model[severe])), "39.7%"),
          identical(dar_percent(mean(population$risk_population_model[severe])), "49.1%"))

## ---- fig-w3-calibration ----
band_summary <- do.call(rbind, lapply(split(population, population$severity_band), function(d) {
  ci <- prop_ci(sum(d$deterioration), nrow(d))
  rbind(
    data.frame(severity_band = d$severity_band[1], series = "Observed (95% CI)", value = ci[["estimate"]],
               lower = ci[["lower"]], upper = ci[["upper"]]),
    data.frame(severity_band = d$severity_band[1], series = "Predicted, trained on consenters",
               value = mean(d$risk_consenter_model), lower = NA, upper = NA),
    data.frame(severity_band = d$severity_band[1], series = "Predicted, trained on full population",
               value = mean(d$risk_population_model), lower = NA, upper = NA))
}))
band_summary$series <- factor(band_summary$series, levels = c("Observed (95% CI)",
  "Predicted, trained on full population", "Predicted, trained on consenters"))
p_calibration <- ggplot(band_summary, aes(severity_band, value, colour = series, shape = series, group = series)) +
  geom_line(aes(linetype = series)) +
  geom_point(size = 2.4) +
  geom_errorbar(aes(ymin = lower, ymax = upper), width = 0.15, na.rm = TRUE) +
  scale_colour_manual(values = unname(dar_colours[c("grey", "blue", "orange")])) +
  scale_shape_manual(values = dar_shapes[c(3, 1, 2)]) +
  scale_linetype_manual(values = dar_linetypes[c(4, 1, 2)]) +
  scale_y_continuous(labels = function(x) dar_percent(x, 0), limits = c(0, 1)) +
  labs(x = "Severity score at arrival (points)", y = "Deterioration within 24 hours",
       colour = NULL, shape = NULL, linetype = NULL,
       caption = "Synthetic population, n = 5,000; both models: logistic regression on age and severity.") +
  theme_dar() +
  guides(colour = guide_legend(nrow = 2, byrow = TRUE), shape = guide_legend(nrow = 2, byrow = TRUE),
         linetype = guide_legend(nrow = 2, byrow = TRUE))
show_figure(p_calibration, "w3-calibration-by-severity.png")

## ---- w3-countercheck ----
# Counter-check: consent depends on the outcome itself. People who deteriorate soon after arrival
# are rarely asked (assumption); age and severity no longer matter for consent.
set.seed(20261130)
population$consent_outcome <- rbinom(n, 1, plogis(1.0 - 1.6 * population$deterioration))
extract_outcome <- population[population$consent_outcome == 1, ]
fit_outcome <- glm(deterioration ~ age + severity, family = binomial, data = extract_outcome)
risk_outcome_model <- predict(fit_outcome, newdata = population, type = "response")
countercheck <- rbind(
  results[1, ],
  evaluate("D", "Consenters, consent depends on outcome", "Full population",
           risk_outcome_model, population$deterioration)
)
countercheck$extract_size <- c(n, nrow(extract_outcome))
countercheck$extract_events <- c(sum(population$deterioration), sum(extract_outcome$deterioration))
print(data.frame(row = countercheck$model, selection = c("none", "on outcome"),
                 extract = countercheck$extract_size, events = countercheck$extract_events,
                 auc = sprintf("%.3f", countercheck$auc), predicted = dar_percent(countercheck$mean_predicted),
                 observed = dar_percent(countercheck$observed),
                 intercept = sprintf("%.2f", countercheck$calib_intercept)), row.names = FALSE)
stopifnot(
  nrow(extract_outcome) == 3523, sum(extract_outcome$deterioration) == 154,
  abs(countercheck$auc[2] - countercheck$auc[1]) < 0.01,   # ranking is almost untouched ...
  countercheck$calib_intercept[2] > 0.5,                   # ... but risks are far too low
  countercheck$mean_predicted[2] < 0.6 * countercheck$observed[2],
  identical(dar_percent(countercheck$mean_predicted[2]), "4.7%")
)

## ---- w3-save ----
save_csv(population[, c("id", "age", "age_group", "severity", "severity_band", "deterioration", "consent",
                        "consent_outcome")], "w3-consent-population.csv")
save_csv(rbind(results, countercheck[2, names(results)]), "w3-consent-models.csv")
