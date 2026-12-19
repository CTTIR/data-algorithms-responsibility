# Lab W6 · Screening, decision curves and reference intervals
# Data, Algorithms, Responsibility · Course, workshop W6 (teaching units 21-24)
# All data are synthetic. Sensitivity, specificity, prevalence, the risk formula of the marker and
# the distributions of marker X are teaching assumptions; marker X and condition D are fictitious.
# Part D uses the shared teaching case (r/case.R): a fictitious emergency department.
# Run in a fresh session from the repository root:  Rscript r/w6-screening-reference.R
# Stand-alone runs write figures and tables to ./output (or to the folder in DAR_OUTPUT).

## ---- w6-setup ----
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

## ---- w6-packages ----
library(ggplot2)

## ---- w6-two-by-two ----
# Part A (unit 21): a laboratory screening test for the fictitious condition D, 1,000 people screened
# in each of two settings. Sensitivity 95% and specificity 90% are assumptions, equal in both settings.
screening <- data.frame(
  setting     = c("Prevalence 2%", "Prevalence 10%"),
  n           = c(1000, 1000),
  prevalence  = c(0.02, 0.10),
  sensitivity = c(0.95, 0.95),
  specificity = c(0.90, 0.90)
)
screening$condition    <- screening$n * screening$prevalence
screening$no_condition <- screening$n - screening$condition
screening$tp <- screening$sensitivity * screening$condition         # true positives
screening$fn <- screening$condition - screening$tp                  # missed cases
screening$tn <- screening$specificity * screening$no_condition      # correct all-clear
screening$fp <- screening$no_condition - screening$tn               # false alarms
screening$positives <- screening$tp + screening$fp
screening$ppv <- screening$tp / screening$positives                 # share of positives with condition D
screening$npv <- screening$tn / (screening$tn + screening$fn)       # share of negatives without it
screening$false_per_true <- screening$fp / screening$tp             # false alarms per detected case
screening$ppv_text <- sprintf("%d/%d = %s", screening$tp, screening$positives, dar_percent(screening$ppv))
print(screening[, c("setting", "tp", "fp", "fn", "tn", "positives", "ppv_text")], row.names = FALSE)
print(screening[, c("setting", "npv", "false_per_true")], digits = 3, row.names = FALSE)

# Target values: TP/FP/FN/TN = 19/98/1/882 and 95/90/5/810; PPV 19/117 = 16.2% and 95/185 = 51.4%
stopifnot(
  isTRUE(all.equal(screening$tp, c(19, 95))),
  isTRUE(all.equal(screening$fp, c(98, 90))),
  isTRUE(all.equal(screening$fn, c(1, 5))),
  isTRUE(all.equal(screening$tn, c(882, 810))),
  isTRUE(all.equal(screening$positives, c(117, 185))),
  identical(screening$ppv_text, c("19/117 = 16.2%", "95/185 = 51.4%"))
)

## ---- fig-w6-screening ----
# 1,000 people per setting, one square per person
cell_levels <- c("True positive", "False positive (false alarm)", "False negative (missed case)",
                 "True negative")
grid <- do.call(rbind, lapply(seq_len(nrow(screening)), function(i) {
  s <- screening[i, ]
  cell <- rep(cell_levels, c(s$tp, s$fp, s$fn, s$tn))
  data.frame(setting = s$setting, person = seq_along(cell),
             column = (seq_along(cell) - 1) %/% 25, row = (seq_along(cell) - 1) %% 25,
             cell = factor(cell, levels = cell_levels))
}))
grid$setting <- factor(grid$setting, levels = screening$setting)
p_screening <- ggplot(grid, aes(column, row, fill = cell)) +
  geom_tile(colour = "white", linewidth = 0.3) +
  facet_wrap(~ setting, ncol = 1) +
  scale_fill_manual(values = c("True positive" = dar_colours[["blue"]],
                               "False positive (false alarm)" = dar_colours[["orange"]],
                               "False negative (missed case)" = dar_colours[["red"]],
                               "True negative" = "grey88")) +
  coord_equal() +
  guides(fill = guide_legend(nrow = 2)) +
  labs(x = NULL, y = NULL, fill = NULL,
       caption = paste0("One square per person screened, n = 1,000 per setting. Synthetic; sensitivity 95%\n",
                        "and specificity 90% are assumptions.")) +
  theme_dar() +
  theme(axis.text = element_blank(), panel.grid = element_blank())
show_figure(p_screening, "w6-screening.png", width = 7, height = 6.5)

## ---- w6-countercheck-specificity ----
# Counter-check: specificity rises from 90% to 99% at 2% prevalence, sensitivity stays at 95%
fp_99  <- (1 - 0.99) * 980
ppv_99 <- 19 / (19 + fp_99)
cat("False alarms per 1,000:", fp_99, " PPV:", dar_percent(ppv_99), "\n")
stopifnot(isTRUE(all.equal(fp_99, 9.8)), identical(dar_percent(ppv_99), "66.0%"))

## ---- w6-marker-cohort ----
# Part B (unit 22): 2,000 synthetic people, a screening marker and the risk formula delivered with the
# test (assumption: the formula is well calibrated in this population, so outcomes are drawn from it)
set.seed(20261126)
n_marker <- 2000
marker_cohort <- data.frame(id = sprintf("S%04d", seq_len(n_marker)), marker = round(rnorm(n_marker), 2))
marker_cohort$risk <- plogis(-2.9 + 1.4 * marker_cohort$marker)
marker_cohort$condition <- rbinom(n_marker, 1, marker_cohort$risk)
prevalence_b <- mean(marker_cohort$condition)
cat("People:", n_marker, " with condition D:", sum(marker_cohort$condition),
    "(", dar_percent(prevalence_b), ")\n")
summary(marker_cohort$risk)

## ---- w6-net-benefit ----
# Net benefit at threshold probability pt: TP/n - FP/n * pt / (1 - pt)   (Vickers and Elkin 2006)
net_benefit <- function(risk, outcome, pt) {
  act <- risk >= pt
  n <- length(outcome)
  sum(act & outcome == 1) / n - sum(act & outcome == 0) / n * pt / (1 - pt)
}
net_benefit_all <- function(outcome, pt) mean(outcome) - (1 - mean(outcome)) * pt / (1 - pt)

# Hand calculation at pt = 10%: count, then apply the formula by hand
pt_example <- 0.10
act_example <- marker_cohort$risk >= pt_example
tp_example <- sum(act_example & marker_cohort$condition == 1)
fp_example <- sum(act_example & marker_cohort$condition == 0)
nb_hand <- tp_example / n_marker - fp_example / n_marker * pt_example / (1 - pt_example)
cat("At pt = 10%:", sum(act_example), "examinations,", tp_example, "true positives,", fp_example,
    "false positives, n =", n_marker, "\n")
cat("Net benefit by hand:", tp_example, "/", n_marker, "-", fp_example, "/", n_marker, "x 0.10/0.90 =",
    sprintf("%.4f", nb_hand), "\n")
stopifnot(isTRUE(all.equal(nb_hand, net_benefit(marker_cohort$risk, marker_cohort$condition, pt_example))))

# Decision curve over thresholds from 1% to 50%
thresholds <- round(seq(0.01, 0.50, by = 0.01), 2)
decision_curve <- data.frame(
  threshold  = thresholds,
  marker     = sapply(thresholds, function(t) net_benefit(marker_cohort$risk, marker_cohort$condition, t)),
  treat_all  = sapply(thresholds, function(t) net_benefit_all(marker_cohort$condition, t)),
  treat_none = 0
)
decision_curve$false_per_true_accepted <- (1 - thresholds) / thresholds   # exchange rate of the threshold
useful <- decision_curve$threshold[decision_curve$marker > pmax(decision_curve$treat_all, 0)]
example_row <- decision_curve[abs(decision_curve$threshold - pt_example) < 1e-9, ]
print(decision_curve[decision_curve$threshold %in% c(0.02, 0.05, 0.10, 0.20, 0.30, 0.50),
                     c("threshold", "marker", "treat_all", "false_per_true_accepted")],
      digits = 3, row.names = FALSE)
cat("The marker beats both default strategies for thresholds from", dar_percent(min(useful), 0), "to",
    dar_percent(max(useful), 0), "\n")
cat("At 10%: net benefit", sprintf("%.4f", example_row$marker), "=",
    sprintf("%.1f", 1000 * example_row$marker), "true positives per 1,000 without any false alarm;",
    "treat all:", sprintf("%.4f", example_row$treat_all), "\n")
stopifnot(
  example_row$marker > example_row$treat_all, example_row$marker > 0,
  pt_example >= min(useful), pt_example <= max(useful),
  isTRUE(all.equal(example_row$false_per_true_accepted, 9))
)

## ---- fig-w6-decision-curve ----
curve_long <- data.frame(
  threshold = rep(decision_curve$threshold, 3),
  strategy  = factor(rep(c("Examine by marker risk", "Examine everyone", "Examine no one"),
                         each = nrow(decision_curve)),
                     levels = c("Examine by marker risk", "Examine everyone", "Examine no one")),
  net_benefit = c(decision_curve$marker, decision_curve$treat_all, decision_curve$treat_none)
)
p_curve <- ggplot(curve_long, aes(threshold, net_benefit, colour = strategy, linetype = strategy)) +
  geom_vline(xintercept = pt_example, colour = "grey60", linetype = "dotted") +
  geom_line(linewidth = 0.9) +
  scale_colour_manual(values = c(dar_colours[["blue"]], dar_colours[["orange"]], dar_colours[["grey"]])) +
  scale_linetype_manual(values = dar_linetypes[1:3]) +
  scale_x_continuous(labels = function(x) dar_percent(x, 0), breaks = seq(0, 0.5, 0.1)) +
  coord_cartesian(ylim = c(-0.02, 0.12)) +
  labs(x = "Threshold probability (pt)", y = "Net benefit", colour = NULL, linetype = NULL,
       caption = paste0("Synthetic cohort, n = 2,000; risk formula is an assumption. ",
                        "Dotted line: pt = 10%,\naccepting 9 unnecessary examinations per detected case.")) +
  guides(colour = guide_legend(nrow = 2)) +
  theme_dar()
show_figure(p_curve, "w6-decision-curve.png")

## ---- w6-reference-intervals ----
# Part C (unit 23): fictitious marker X; healthy group F ~ N(13.5, 1.0), healthy group M ~ N(15.5, 1.0)
groups <- data.frame(group = c("F", "M"), mean = c(13.5, 15.5), sd = c(1.0, 1.0))
# Pooled reference interval: 2.5th and 97.5th percentile of the 50:50 mixture of both healthy groups
mixture_cdf <- function(x, share_f = 0.5) {
  share_f * pnorm(x, groups$mean[1], groups$sd[1]) + (1 - share_f) * pnorm(x, groups$mean[2], groups$sd[2])
}
mixture_quantile <- function(q, share_f = 0.5) {
  uniroot(function(x) mixture_cdf(x, share_f) - q, interval = c(5, 25), tol = 1e-10)$root
}
pooled <- c(lower = mixture_quantile(0.025), upper = mixture_quantile(0.975))
# Group-specific intervals: 2.5th and 97.5th percentile within each healthy group
specific <- t(sapply(seq_len(nrow(groups)), function(i) {
  qnorm(c(lower = 0.025, upper = 0.975), groups$mean[i], groups$sd[i])
}))

# Flags among healthy people, expected number per 1,000 healthy people of each group
flags <- function(lower, upper, i) {
  c(low  = round(1000 * pnorm(unname(lower), groups$mean[i], groups$sd[i])),
    high = round(1000 * (1 - pnorm(unname(upper), groups$mean[i], groups$sd[i]))))
}
reference_table <- do.call(rbind, lapply(seq_len(nrow(groups)), function(i) {
  rbind(data.frame(interval = "Pooled", group = groups$group[i],
                   lower = pooled[["lower"]], upper = pooled[["upper"]],
                   t(flags(pooled[["lower"]], pooled[["upper"]], i))),
        data.frame(interval = "Group-specific", group = groups$group[i],
                   lower = specific[i, 1], upper = specific[i, 2],
                   t(flags(specific[i, 1], specific[i, 2], i))))
}))
reference_table$flagged <- reference_table$low + reference_table$high
reference_table$healthy <- 1000
reference_table$limits <- sprintf("%.2f-%.2f", reference_table$lower, reference_table$upper)
reference_table$flagged_text <- sprintf("%d/%s low, %d/%s high", reference_table$low,
                                        dar_number(reference_table$healthy), reference_table$high,
                                        dar_number(reference_table$healthy))
reference_table <- reference_table[order(reference_table$interval != "Pooled"), ]
print(reference_table[, c("interval", "group", "limits", "flagged_text", "flagged")], row.names = FALSE)

# Fixed target values of the teaching case
stopifnot(
  identical(sprintf("%.2f", pooled), c("11.85", "17.15")),
  identical(sprintf("%.2f", specific[1, ]), c("11.54", "15.46")),
  identical(sprintf("%.2f", specific[2, ]), c("13.54", "17.46")),
  identical(unname(flags(pooled[["lower"]], pooled[["upper"]], 1)), c(50, 0)),      # F: 50 low, 0 high
  identical(unname(flags(pooled[["lower"]], pooled[["upper"]], 2)), c(0, 50)),      # M: 0 low, 50 high
  identical(unname(flags(specific[1, 1], specific[1, 2], 1)), c(25, 25)),           # F: 25 / 25
  identical(unname(flags(specific[2, 1], specific[2, 2], 2)), c(25, 25)),           # M: 25 / 25
  all(reference_table$flagged == 50)                    # both variants flag 50 of 1,000 healthy people
)

## ---- fig-w6-reference ----
x_grid <- seq(10, 19, by = 0.02)
densities <- data.frame(
  x = rep(x_grid, 2),
  group = rep(c("Healthy group F", "Healthy group M"), each = length(x_grid)),
  density = c(dnorm(x_grid, 13.5, 1), dnorm(x_grid, 15.5, 1))
)
limit_lines <- data.frame(
  x = c(pooled, specific[1, ], specific[2, ]),
  group = c(NA, NA, "Healthy group F", "Healthy group F", "Healthy group M", "Healthy group M"),
  type = c("Pooled limits", "Pooled limits", rep("Group-specific limits", 4))
)
p_reference <- ggplot(densities, aes(x, density, colour = group)) +
  geom_line(linewidth = 0.9) +
  geom_vline(data = limit_lines[limit_lines$type == "Pooled limits", ], aes(xintercept = x),
             colour = "black", linetype = "22") +
  geom_vline(data = limit_lines[limit_lines$type == "Group-specific limits", ],
             aes(xintercept = x, colour = group), linetype = "solid", alpha = 0.6) +
  annotate("point", x = 12.8, y = 0, shape = 17, size = 3.5, colour = dar_colours[["orange"]]) +
  annotate("text", x = 12.8, y = 0.035, label = "12.8 in M", colour = "black", size = 3.5) +
  scale_colour_manual(values = c("Healthy group F" = dar_colours[["purple"]],
                                 "Healthy group M" = dar_colours[["green"]])) +
  scale_x_continuous(breaks = 10:19) +
  labs(x = "Marker X (fictitious units)", y = "Density among healthy people", colour = NULL,
       caption = paste0("Assumption: F ~ N(13.5, 1.0), M ~ N(15.5, 1.0), equal size. Dashed black: pooled limits ",
                        "11.85 and 17.15;\nsolid coloured: group-specific limits.")) +
  theme_dar()
show_figure(p_reference, "w6-reference-intervals.png")

## ---- w6-single-value ----
# A value of 12.8 in a person from group M, and a value of 16.0 in a person from group F
judge <- function(value, lower, upper) ifelse(value < lower, "flagged low",
                                              ifelse(value > upper, "flagged high", "unremarkable"))
single_values <- data.frame(
  person = c("12.8 in group M", "16.0 in group F"),
  pooled = c(judge(12.8, pooled[["lower"]], pooled[["upper"]]),
             judge(16.0, pooled[["lower"]], pooled[["upper"]])),
  group_specific = c(judge(12.8, specific[2, 1], specific[2, 2]),
                     judge(16.0, specific[1, 1], specific[1, 2]))
)
print(single_values, row.names = FALSE)
stopifnot(identical(single_values$pooled, c("unremarkable", "unremarkable")),
          identical(single_values$group_specific, c("flagged low", "flagged high")))

## ---- w6-countercheck-reference-population ----
# Counter-check: the healthy reference sample consists of 20% F and 80% M instead of 50:50
pooled_20_80 <- c(lower = mixture_quantile(0.025, share_f = 0.2), upper = mixture_quantile(0.975, share_f = 0.2))
flags_20_80 <- rbind(F = flags(pooled_20_80[["lower"]], pooled_20_80[["upper"]], 1),
                     M = flags(pooled_20_80[["lower"]], pooled_20_80[["upper"]], 2))
cat("Pooled limits with 20% F / 80% M:", sprintf("%.2f-%.2f", pooled_20_80[["lower"]], pooled_20_80[["upper"]]), "\n")
print(cbind(flags_20_80, flagged_per_1000_healthy = rowSums(flags_20_80)))
stopifnot(identical(sprintf("%.2f", pooled_20_80), c("12.33", "17.36")),
          identical(unname(rowSums(flags_20_80)), c(122, 32)))

## ---- w6-case-cohort ----
# Part D (unit 24): the shared teaching case, 200 synthetic patients, row 1 = index patient
cohort <- make_case_cohort()
index <- cohort[1, ]
score_spo2 <- index$score
score_sao2 <- early_warning_score(index$sao2, index$resp_rate, index$heart_rate, index$age)
print(index[, c("id", "age", "pigmentation", "resp_rate", "heart_rate", "spo2", "sao2", "score", "triage")],
      digits = 3, row.names = FALSE)
cat("Score with the oximeter reading (SpO2 94%):", sprintf("%.3f", score_spo2), "->", as.character(index$triage), "\n")
cat("Score with the blood gas value (SaO2 86%):  ", sprintf("%.3f", score_sao2), "->",
    as.character(case_triage(score_sao2)), "\n")
stopifnot(
  identical(sprintf("%.3f", score_spo2), "0.168"), index$triage == "low",
  identical(sprintf("%.3f", score_sao2), "0.769"), case_triage(score_sao2) == "high",
  sum(cohort$hypoxaemia) == 25
)

## ---- w6-occult-hypoxaemia ----
# Occult hypoxaemia: SaO2 < 88% (hypoxaemia) although the oximeter shows SpO2 >= 92%
cohort$occult <- cohort$hypoxaemia == 1 & cohort$spo2 >= 92
cohort$missed <- cohort$hypoxaemia == 1 & cohort$triage == "low"
hyp <- cohort[cohort$hypoxaemia == 1, ]
occult_table <- do.call(rbind, lapply(c("darker", "lighter"), function(g) {
  d <- hyp[hyp$pigmentation == g, ]
  data.frame(pigmentation = g, patients = sum(cohort$pigmentation == g), hypoxaemic = nrow(d),
             mean_overestimate = mean(d$spo2 - d$sao2),
             occult_n = sum(d$occult), missed_n = sum(d$missed),
             occult = format_prop(sum(d$occult), nrow(d)),
             missed = format_prop(sum(d$missed), nrow(d)))
}))
print(occult_table[, c("pigmentation", "patients", "hypoxaemic", "mean_overestimate")], digits = 3, row.names = FALSE)
print(occult_table[, c("pigmentation", "occult", "missed")], row.names = FALSE)
stopifnot(
  identical(occult_table$occult_n, c(5L, 1L)), identical(occult_table$hypoxaemic, c(8L, 17L)),
  identical(occult_table$missed_n, c(3L, 0L)),
  occult_table$mean_overestimate[1] > occult_table$mean_overestimate[2]
)
# Small denominators: the exact intervals overlap, so this cohort alone could not establish the gap
ci_darker  <- prop_ci(5, 8)
ci_lighter <- prop_ci(1, 17)
stopifnot(ci_darker[["lower"]] < ci_lighter[["upper"]])

## ---- fig-w6-oximetry ----
cohort$label <- ifelse(cohort$id == "INDEX", "INDEX", "")
p_oximetry <- ggplot(cohort, aes(sao2, spo2, colour = pigmentation, shape = pigmentation)) +
  annotate("rect", xmin = -Inf, xmax = 88, ymin = 92, ymax = Inf, fill = dar_colours[["red"]], alpha = 0.10) +
  annotate("text", x = 76.5, y = 99.5, label = "occult hypoxaemia", hjust = 0, size = 3.5) +
  geom_abline(slope = 1, intercept = 0, colour = "grey50", linetype = "22") +
  geom_vline(xintercept = 88, colour = "grey40", linetype = "dotted") +
  geom_hline(yintercept = 92, colour = "grey40", linetype = "dotted") +
  geom_point(size = 2, alpha = 0.7) +
  geom_text(aes(label = label), colour = "black", nudge_x = 1.2, size = 3.5, show.legend = FALSE) +
  scale_colour_manual(values = c(lighter = dar_colours[["skyblue"]], darker = dar_colours[["purple"]]),
                      labels = c(lighter = "Lighter skin pigmentation", darker = "Darker skin pigmentation")) +
  scale_shape_manual(values = c(lighter = dar_shapes[1], darker = dar_shapes[2]),
                     labels = c(lighter = "Lighter skin pigmentation", darker = "Darker skin pigmentation")) +
  labs(x = "SaO2 in the arterial blood gas (%)", y = "SpO2 on the pulse oximeter (%)", colour = NULL, shape = NULL,
       caption = paste0("Synthetic teaching case, n = 200 (8 hypoxaemic with darker, 17 with lighter pigmentation).\n",
                        "Dashed: SpO2 = SaO2; dotted: SaO2 88% and SpO2 92%. Oximeter error is an assumption\n",
                        "whose direction follows Sjoding et al. (2020).")) +
  theme_dar()
show_figure(p_oximetry, "w6-oximetry.png")

## ---- w6-chain ----
# From measurement error to decision: one row per link of the chain, with the evidence in this cohort
changed <- sum(case_triage(early_warning_score(cohort$sao2, cohort$resp_rate, cohort$heart_rate, cohort$age)) !=
                 cohort$triage)
chain <- data.frame(
  link = c("1 Sensor", "2 Reading", "3 Record", "4 Model", "5 Output", "6 Action", "7 Affected person"),
  artefact = c("Pulse oximeter", "SpO2 shown on the monitor", "Vital signs in the record",
               "Early-warning score", "Triage rating", "Triage nurse follows the rating", "Index patient"),
  evidence = c(
    sprintf("Mean SpO2 minus SaO2 in hypoxaemia: darker %.1f, lighter %.1f percentage points",
            occult_table$mean_overestimate[1], occult_table$mean_overestimate[2]),
    sprintf("Occult hypoxaemia: darker %s; lighter %s", occult_table$occult[1], occult_table$occult[2]),
    "SpO2 stored without device type and without a flag for possible pigmentation bias",
    sprintf("Index score %.3f with SpO2 vs %.3f with SaO2; threshold %.2f", score_spo2, score_sao2,
            case_triage_threshold),
    sprintf("Missed hypoxaemia (low triage): darker %s; lighter %s", occult_table$missed[1], occult_table$missed[2]),
    sprintf("%d of %d triage decisions change if the oximeter read SaO2 exactly", changed, nrow(cohort)),
    "SaO2 86% found three hours later"
  )
)
cat(paste0(chain$link, " (", chain$artefact, "): ", chain$evidence), sep = "\n")
stopifnot(changed == 7)

## ---- w6-save ----
save_csv(screening[, c("setting", "n", "prevalence", "sensitivity", "specificity", "tp", "fp", "fn", "tn",
                       "positives", "ppv", "npv")], "w6-two-by-two.csv")
save_csv(marker_cohort, "w6-marker-cohort.csv")
save_csv(decision_curve, "w6-decision-curve.csv")
save_csv(reference_table[, c("interval", "group", "lower", "upper", "low", "high", "flagged", "healthy")],
         "w6-reference-intervals.csv")
save_csv(occult_table[, c("pigmentation", "patients", "hypoxaemic", "mean_overestimate", "occult_n", "missed_n")],
         "w6-occult-hypoxaemia.csv")
save_csv(cohort[, c("id", "age", "pigmentation", "resp_rate", "heart_rate", "sao2", "spo2", "hypoxaemia",
                    "score", "triage", "occult", "missed")], "w6-case-cohort.csv")
