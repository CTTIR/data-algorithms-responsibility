# Lab W9 · Drift and monitoring
# Data, Algorithms, Responsibility · Responsible Data Science in R, workshop W9 (teaching unit 36)
# All data are synthetic. Twelve monthly cohorts of the shared teaching case (r/case.R); from month 7 a
# replacement pulse oximeter with 1.8 times the error of the original (assumption). The trigger rule is
# written down before month 1 (pre-specified) and is not changed after the data arrive.
# Run in a fresh session from the repository root:  Rscript r/w9-drift-monitoring.R
# Stand-alone runs write figures and tables to ./output (or to the folder in DAR_OUTPUT).

## ---- w9-setup ----
# Locate the folder with style.R, course.R and case.R, whatever the working directory
script_dir <- local({
  arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  here <- if (length(arg) == 1) dirname(gsub("~+~", " ", sub("^--file=", "", arg), fixed = TRUE)) else "."
  candidates <- c(here, "r", ".", "../r")
  candidates[file.exists(file.path(candidates, "style.R"))][1]
})
source(file.path(script_dir, "style.R"))
source(file.path(script_dir, "course.R"))
source(file.path(script_dir, "case.R"))

## ---- w9-packages ----
library(ggplot2)

## ---- w9-plan ----
# Part A (unit 36): the monitoring plan, fixed before the first month is observed
plan <- data.frame(
  item = c("Metric", "Reference standard", "Denominator", "Frequency", "Trigger",
           "Who acts on the trigger", "Who is informed", "Restart criterion"),
  entry = c("Sensitivity of high triage for hypoxaemia, exact 95% CI",
            "Arterial blood gas, SaO2 below 88%",
            "Patients with hypoxaemia among 400 monitored a month",
            "Calendar month, report in the first week",
            "Sensitivity below 80% in two consecutive months",
            "Clinical lead, emergency department (operator)",
            "Manufacturer (post-market surveillance)",
            "Written in Part C, before the score is used again")
)
cat(sprintf("%-25s%s", plan$item, plan$entry), sep = "\n")

trigger_threshold <- 0.80   # pre-specified
trigger_months    <- 2      # pre-specified: consecutive months below the threshold

# TRUE in month m if month m and the (trigger_months - 1) months before it are all below the threshold
trigger_fires <- function(sensitivity, threshold = trigger_threshold, k = trigger_months) {
  below <- sensitivity < threshold
  vapply(seq_along(below), function(m) m >= k && all(below[(m - k + 1):m]), logical(1))
}

## ---- w9-baseline ----
# One synthetic month: make_case_cohort() puts the index patient in row 1. She belongs to the index
# case, not to the monitoring stream, so each month draws 401 rows and drops her: 400 patients.
make_month <- function(month) {
  d <- make_case_cohort(n = 401, seed = 20261200 + month)
  d <- d[d$id != "INDEX", ]
  d$id <- sprintf("M%02d-%s", month, d$id)
  d$month <- month
  d$oximeter <- "original"
  d
}

# Monthly summary: sensitivity with exact interval, calibration-in-the-large for the training target
# (ICU transfer: observed count against the sum of predicted risks) and ICU transfers after low triage
summarise_month <- function(d) {
  hyp  <- d$hypoxaemia == 1
  high <- d$triage == "high"
  ci <- prop_ci(sum(hyp & high), sum(hyp))
  data.frame(month = d$month[1], oximeter = d$oximeter[1], patients = nrow(d),
             hypoxaemia = sum(hyp), detected = sum(hyp & high), missed = sum(hyp & !high),
             sensitivity = ci[["estimate"]], lower = ci[["lower"]], upper = ci[["upper"]],
             high_triage = sum(high), icu_observed = sum(d$icu_transfer),
             icu_expected = sum(d$score), late_icu = sum(d$icu_transfer == 1 & !high))
}
monthly_table <- function(stream) {
  out <- do.call(rbind, lapply(split(stream, stream$month), summarise_month))
  out$o_e <- out$icu_observed / out$icu_expected
  out$below <- out$sensitivity < trigger_threshold
  out$trigger <- trigger_fires(out$sensitivity)
  rownames(out) <- NULL
  out
}
show_sensitivity <- function(tab) {
  data.frame(month = tab$month, oximeter = tab$oximeter, patients = tab$patients,
             detected_of_hypoxaemia = mapply(format_prop, tab$detected, tab$hypoxaemia),
             below_80 = ifelse(tab$below, "yes", "no"), trigger = ifelse(tab$trigger, "FIRES", "-"))
}

baseline <- do.call(rbind, lapply(1:6, make_month))
monthly_baseline <- monthly_table(baseline)
print(show_sensitivity(monthly_baseline), right = FALSE, row.names = FALSE)

stopifnot(
  nrow(baseline) == 6 * 400,
  all(monthly_baseline$patients == 400),
  !any(monthly_baseline$trigger),                                  # no trigger in months 1-6
  identical(monthly_baseline$hypoxaemia, c(88L, 55L, 65L, 66L, 80L, 67L)),
  identical(monthly_baseline$detected, c(79L, 52L, 59L, 61L, 72L, 61L)),
  sum(monthly_baseline$detected) == 384, sum(monthly_baseline$hypoxaemia) == 421,
  min(monthly_baseline$sensitivity) > 0.89
)

## ---- w9-replacement ----
# Part B (unit 36): from month 7 the emergency department uses a replacement oximeter whose error is
# 1.8 times the error in r/case.R (assumption). SpO2, score, triage and the ICU label are recomputed.
device_change_month <- 7
bias_factor_new <- 1.8

# Probability of ICU transfer: the same label model as in make_case_cohort() (r/case.R). It depends on
# hypoxaemia and on the triage received, so it changes when triage changes.
icu_risk <- function(hypoxaemia, triage, age) {
  stats::plogis(-3.0 + 3.2 * hypoxaemia + 0.8 * (triage == "high") + 0.02 * (age - 60))
}

make_month_replacement <- function(month) {
  d <- make_month(month)
  set.seed(20261300 + month)
  d$oximeter <- "replacement"
  d$spo2 <- round(pmin(100, d$sao2 + bias_factor_new * oximeter_bias(d$sao2, d$pigmentation) +
                         rnorm(nrow(d), 0, 1.5)))
  d$score  <- early_warning_score(d$spo2, d$resp_rate, d$heart_rate, d$age)
  d$triage <- case_triage(d$score)
  d$icu_transfer <- rbinom(nrow(d), 1, icu_risk(d$hypoxaemia, d$triage, d$age))
  d
}

stream <- rbind(baseline, do.call(rbind, lapply(device_change_month:12, make_month_replacement)))
# Mean SpO2 reading among patients with hypoxaemia, by oximeter and pigmentation
round(tapply(stream$spo2[stream$hypoxaemia == 1],
             list(oximeter = stream$oximeter[stream$hypoxaemia == 1],
                  pigmentation = stream$pigmentation[stream$hypoxaemia == 1]), mean), 1)

## ---- w9-monitor ----
monthly <- monthly_table(stream)
print(show_sensitivity(monthly), right = FALSE, row.names = FALSE)
first_fire <- which(monthly$trigger)[1]
cat(sprintf("The pre-specified trigger first fires in month %d,\nthe second month with the replacement oximeter.\n",
            first_fire))

stopifnot(
  nrow(stream) == 12 * 400,
  !any(monthly$trigger[1:6]),                                       # not in months 1-6
  any(monthly$trigger[7:9]),                                        # fires by month 9
  first_fire == 8,
  identical(monthly$detected[7:12], c(40L, 43L, 46L, 41L, 46L, 54L)),
  identical(monthly$hypoxaemia[7:12], c(72L, 62L, 68L, 71L, 63L, 70L)),
  all(monthly$below[7:12]),
  sum(monthly$detected[7:12]) == 270, sum(monthly$hypoxaemia[7:12]) == 406
)

## ---- fig-w9-sensitivity ----
monthly$status <- factor(ifelse(monthly$below, "Below 80%", "80% or above"),
                         levels = c("80% or above", "Below 80%"))
p_sens <- ggplot(monthly, aes(month, sensitivity)) +
  geom_vline(xintercept = device_change_month - 0.5, linetype = "13", colour = dar_colours[["grey"]]) +
  geom_hline(yintercept = trigger_threshold, linetype = "22", colour = dar_colours[["red"]]) +
  geom_line(colour = dar_colours[["grey"]]) +
  geom_pointrange(aes(ymin = lower, ymax = upper, colour = status, shape = status)) +
  annotate("text", x = device_change_month - 0.4, y = 0.42, hjust = 0, size = 3.4,
           label = "Replacement oximeter from month 7") +
  annotate("text", x = 0.6, y = trigger_threshold - 0.025, hjust = 0, size = 3.4,
           label = "Trigger line: 80% (two consecutive months below)") +
  annotate("label", x = first_fire, y = monthly$upper[first_fire] + 0.06, size = 3.4,
           label = paste("Trigger fires, month", first_fire)) +
  scale_colour_manual(values = c("80% or above" = dar_colours[["blue"]], "Below 80%" = dar_colours[["red"]])) +
  scale_shape_manual(values = c("80% or above" = dar_shapes[1], "Below 80%" = dar_shapes[2])) +
  scale_x_continuous(breaks = 1:12) +
  scale_y_continuous(labels = function(x) dar_percent(x, 0), limits = c(0.4, 1.02)) +
  labs(x = "Month", y = "Sensitivity for hypoxaemia (95% CI)", colour = NULL, shape = NULL,
       caption = paste0("Synthetic monitoring stream, 400 patients per month (", min(monthly$hypoxaemia), " to ",
                        max(monthly$hypoxaemia), " with hypoxaemia).\n",
                        "The size of the replacement oximeter's error is an assumption.")) +
  theme_dar()
show_figure(p_sens, "w9-sensitivity.png")

## ---- w9-countercheck ----
# Counter-check: what if only 100 of the 400 patients per month had a blood gas for monitoring?
# 1,000 repetitions, each drawing 100 patients per month at random.
set.seed(20261336)
small_runs <- t(replicate(1000, {
  sens <- vapply(split(stream, stream$month), function(d) {
    s <- d[sample(nrow(d), 100), ]
    sum(s$hypoxaemia == 1 & s$triage == "high") / sum(s$hypoxaemia == 1)
  }, numeric(1))
  fires <- trigger_fires(sens)
  c(false_alarm = any(fires[1:6]), by_month_9 = any(fires[7:9]),
    first = if (any(fires[7:12])) 6 + which(fires[7:12])[1] else NA)
}))
countercheck <- data.frame(
  per_month = c(400, 100),
  runs = c(1, 1000),
  false_1_to_6 = c(dar_percent(as.numeric(any(monthly$trigger[1:6]))),
                   dar_percent(mean(small_runs[, "false_alarm"]))),
  fires_by_9 = c(dar_percent(as.numeric(any(monthly$trigger[7:9]))),
                 dar_percent(mean(small_runs[, "by_month_9"]))),
  median_first = c(first_fire, stats::median(small_runs[, "first"], na.rm = TRUE))
)
print(countercheck, row.names = FALSE)
small_false <- mean(small_runs[, "false_alarm"])
small_by_9  <- mean(small_runs[, "by_month_9"])
stopifnot(
  isTRUE(all.equal(small_false, 0.004)),     # 4 of 1,000 runs fire falsely in months 1-6
  isTRUE(all.equal(small_by_9, 0.839)),      # 839 of 1,000 runs fire by month 9
  stats::median(small_runs[, "first"], na.rm = TRUE) == 8
)

## ---- w9-groups ----
# Part C (unit 36): sensitivity by skin pigmentation, before and after the device change
stream$period <- factor(ifelse(stream$month < device_change_month, "1-6, original", "7-12, replacement"),
                        levels = c("1-6, original", "7-12, replacement"))
group_table <- do.call(rbind, lapply(split(stream, list(stream$pigmentation, stream$period)), function(d) {
  hyp <- d$hypoxaemia == 1
  data.frame(period = d$period[1], pigmentation = d$pigmentation[1], patients = nrow(d),
             hypoxaemia = sum(hyp), detected = sum(hyp & d$triage == "high"),
             sensitivity = format_prop(sum(hyp & d$triage == "high"), sum(hyp)))
}))
rownames(group_table) <- NULL
print(group_table[, c("period", "pigmentation", "patients", "sensitivity")], right = FALSE, row.names = FALSE)

# The same pre-specified rule applied to the group with darker pigmentation alone
monthly_groups <- do.call(rbind, lapply(split(stream, list(stream$month, stream$pigmentation)), function(d) {
  hyp <- d$hypoxaemia == 1
  ci <- prop_ci(sum(hyp & d$triage == "high"), sum(hyp))
  data.frame(month = d$month[1], pigmentation = d$pigmentation[1], hypoxaemia = sum(hyp),
             detected = sum(hyp & d$triage == "high"),
             sensitivity = ci[["estimate"]], lower = ci[["lower"]], upper = ci[["upper"]])
}))
monthly_groups <- monthly_groups[order(monthly_groups$pigmentation, monthly_groups$month), ]
rownames(monthly_groups) <- NULL
darker <- monthly_groups[monthly_groups$pigmentation == "darker", ]
first_fire_darker <- which(trigger_fires(darker$sensitivity))[1]
cat(sprintf("Applied to darker pigmentation alone, the same rule first fires in month %d\n(denominators: %d and %d patients with hypoxaemia in months 1 and 2).\n",
            first_fire_darker, darker$hypoxaemia[1], darker$hypoxaemia[2]))

g <- function(period, pig, col) group_table[group_table$period == period & group_table$pigmentation == pig, col]
stopifnot(
  g("1-6, original", "darker", "detected") == 86, g("1-6, original", "darker", "hypoxaemia") == 119,
  g("1-6, original", "lighter", "detected") == 298, g("1-6, original", "lighter", "hypoxaemia") == 302,
  g("7-12, replacement", "darker", "detected") == 5, g("7-12, replacement", "darker", "hypoxaemia") == 129,
  g("7-12, replacement", "lighter", "detected") == 265, g("7-12, replacement", "lighter", "hypoxaemia") == 277,
  first_fire_darker == 2
)

## ---- fig-w9-groups ----
p_groups <- ggplot(monthly_groups, aes(month, sensitivity, colour = pigmentation, shape = pigmentation)) +
  geom_vline(xintercept = device_change_month - 0.5, linetype = "13", colour = dar_colours[["grey"]]) +
  geom_hline(yintercept = trigger_threshold, linetype = "22", colour = "grey20") +
  geom_line(aes(linetype = pigmentation), position = position_dodge(width = 0.4)) +
  geom_pointrange(aes(ymin = lower, ymax = upper), linetype = "solid", position = position_dodge(width = 0.4)) +
  annotate("text", x = device_change_month - 0.4, y = 0.55, hjust = 0, size = 3.4,
           label = "Replacement oximeter from month 7") +
  scale_colour_manual(values = c(lighter = dar_colours[["blue"]], darker = dar_colours[["orange"]]),
                      labels = c(lighter = "Lighter skin pigmentation", darker = "Darker skin pigmentation")) +
  scale_shape_manual(values = c(lighter = dar_shapes[1], darker = dar_shapes[2]),
                     labels = c(lighter = "Lighter skin pigmentation", darker = "Darker skin pigmentation")) +
  scale_linetype_manual(values = c(lighter = dar_linetypes[1], darker = dar_linetypes[2]),
                        labels = c(lighter = "Lighter skin pigmentation", darker = "Darker skin pigmentation")) +
  scale_x_continuous(breaks = 1:12) +
  scale_y_continuous(labels = function(x) dar_percent(x, 0), limits = c(0, 1)) +
  labs(x = "Month", y = "Sensitivity for hypoxaemia (95% CI)",
       colour = NULL, shape = NULL, linetype = NULL,
       caption = paste0("Synthetic monitoring stream, 400 patients per month; dashed line = trigger threshold of 80%.\n",
                        "Patients with hypoxaemia per month: ", min(darker$hypoxaemia), " to ", max(darker$hypoxaemia),
                        " with darker, ",
                        min(monthly_groups$hypoxaemia[monthly_groups$pigmentation == "lighter"]), " to ",
                        max(monthly_groups$hypoxaemia[monthly_groups$pigmentation == "lighter"]),
                        " with lighter skin pigmentation.")) +
  theme_dar()
show_figure(p_groups, "w9-groups.png")

## ---- w9-routine-signals ----
# Signals that need no blood gas: high-priority ratings per month, calibration-in-the-large of the score
# for its training target (icu_obs / icu_exp = observed ICU transfers / sum of predicted risks;
# 1 = calibrated in the large) and ICU transfers after a low triage rating ("late" transfers)
routine <- data.frame(month = monthly$month, oximeter = monthly$oximeter, high_triage = monthly$high_triage,
                      icu_obs = monthly$icu_observed, icu_exp = round(monthly$icu_expected, 1),
                      o_e = round(monthly$o_e, 2), icu_after_low = monthly$late_icu)
print(routine, row.names = FALSE)
period_signals <- do.call(rbind, lapply(split(monthly, monthly$month >= device_change_month), function(d) {
  data.frame(months = paste(range(d$month), collapse = "-"), high_triage = sum(d$high_triage),
             icu_obs = sum(d$icu_observed), icu_exp = round(sum(d$icu_expected), 1),
             o_e = round(sum(d$icu_observed) / sum(d$icu_expected), 2),
             icu_after_low = sum(d$late_icu),
             per_month = paste(range(d$late_icu), collapse = " to "))
}))
rownames(period_signals) <- NULL
print(period_signals, row.names = FALSE)
oe_before <- sum(monthly$icu_observed[1:6]) / sum(monthly$icu_expected[1:6])
oe_after  <- sum(monthly$icu_observed[7:12]) / sum(monthly$icu_expected[7:12])
stopifnot(
  oe_after > oe_before,                                  # the score underestimates more after the change
  sprintf("%.2f", oe_before) == "1.08", sprintf("%.2f", oe_after) == "1.27",
  sum(monthly$high_triage[1:6]) == 487, sum(monthly$high_triage[7:12]) == 347,   # fewer high ratings
  sum(monthly$late_icu[7:12]) == 152, sum(monthly$late_icu[1:6]) == 124,
  identical(range(monthly$late_icu[1:6]), c(16L, 25L)),
  monthly$late_icu[12] == 32, monthly$late_icu[9] == 32
)

## ---- w9-restart ----
# A restart criterion that includes both groups: sensitivity at least 85% overall and at least 80% in each
# pigmentation group, pooled over two consecutive months. Would the original oximeter (months 1-6) meet it?
restart_required <- c(overall = 0.85, darker = 0.80, lighter = 0.80)
restart_check <- do.call(rbind, lapply(seq(1, 5, by = 2), function(m) {
  d <- stream[stream$month %in% c(m, m + 1) & stream$hypoxaemia == 1, ]
  rows <- list(overall = rep(TRUE, nrow(d)), darker = d$pigmentation == "darker",
               lighter = d$pigmentation == "lighter")
  do.call(rbind, lapply(names(rows), function(gr) {
    x <- sum(d$triage[rows[[gr]]] == "high")
    n <- sum(rows[[gr]])
    data.frame(months = paste0(m, "-", m + 1), group = gr, sensitivity = format_prop(x, n),
               required = dar_percent(restart_required[[gr]], 0),
               met = ifelse(x / n >= restart_required[[gr]], "yes", "no"))
  }))
}))
print(restart_check, right = FALSE, row.names = FALSE)
restart_met <- tapply(restart_check$met == "yes", restart_check$months, all)
print(data.frame(months = names(restart_met), all_three_met = ifelse(restart_met, "yes", "no")),
      row.names = FALSE)
stopifnot(!any(restart_met),                               # going back to the original device is not enough
          all(restart_check$met[restart_check$group != "darker"] == "yes"))

## ---- w9-save ----
save_csv(monthly[, c("month", "oximeter", "patients", "hypoxaemia", "detected", "missed", "sensitivity",
                     "lower", "upper", "below", "trigger", "high_triage", "icu_observed", "icu_expected",
                     "o_e", "late_icu")], "w9-monthly-monitoring.csv")
save_csv(stream[, c("id", "month", "oximeter", "age", "pigmentation", "resp_rate", "heart_rate", "sao2",
                    "spo2", "hypoxaemia", "score", "triage", "icu_transfer")], "w9-monitoring-stream.csv")
