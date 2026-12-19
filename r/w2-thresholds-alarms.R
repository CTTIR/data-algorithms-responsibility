# Lab W2 · Thresholds and alarms
# Data, Algorithms, Responsibility · Course, workshop W2 (teaching units 06-07)
# All data are synthetic. The cohort comes from the shared teaching case in r/case.R; the cost ratio,
# the duty limit, the monitor, the alarm limits and the response model are teaching assumptions.
# No real device, monitor, score or hospital is described.
# Run in a fresh session from the repository root:  Rscript r/w2-thresholds-alarms.R
# Stand-alone runs write figures and tables to ./output (or to the folder in DAR_OUTPUT).

## ---- w2-setup ----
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

## ---- w2-packages ----
library(ggplot2)

## ---- w2-cohort ----
# Part A (unit 06): a larger cohort of the shared case, 4,000 patients, seed 20261112
cohort <- make_case_cohort(n = 4000, seed = 20261112)
hyp <- cohort$hypoxaemia == 1
darker <- cohort$pigmentation == "darker"
print(addmargins(table(pigmentation = cohort$pigmentation,
                       blood_gas = factor(cohort$hypoxaemia, levels = c(1, 0),
                                          labels = c("hypoxaemia", "no hypoxaemia")))))
stopifnot(nrow(cohort) == 4000, sum(hyp) == 643, sum(hyp & darker) == 192, sum(hyp & !darker) == 451)

## ---- w2-threshold-grid ----
# Two value assumptions, stated before any number is computed
cost_missed      <- 10    # assumption: one missed hypoxaemia weighs as much as ten unnecessary high triages
cost_unnecessary <- 1     # one high-priority triage without hypoxaemia
duty_limit       <- 0.10  # duty: at most 10% of hypoxaemic patients missed in EACH pigmentation group
per_1000 <- 1000 / nrow(cohort)

thresholds <- round(seq(0.05, 0.50, by = 0.01), 2)
grid <- do.call(rbind, lapply(thresholds, function(t) {
  high <- cohort$score >= t
  data.frame(threshold = t, high = sum(high), missed = sum(!high & hyp), unnecessary = sum(high & !hyp),
             missed_darker = sum(!high & hyp & darker), missed_lighter = sum(!high & hyp & !darker))
}))
grid$miss_rate_darker  <- grid$missed_darker / sum(hyp & darker)
grid$miss_rate_lighter <- grid$missed_lighter / sum(hyp & !darker)
grid$duty_met <- grid$miss_rate_darker <= duty_limit & grid$miss_rate_lighter <= duty_limit
grid$harm <- cost_missed * grid$missed + cost_unnecessary * grid$unnecessary
grid$harm_per_1000 <- grid$harm * per_1000

shown <- grid$threshold %in% c(0.05, 0.10, 0.11, 0.12, 0.13, 0.15, 0.20, 0.30, 0.40, 0.50)
cat("Counts among 4,000 patients; missed share by pigmentation; harm per 1,000\n")
print(data.frame(threshold = grid$threshold, high = grid$high, missed = grid$missed,
                 unnecessary = grid$unnecessary,
                 darker = dar_percent(grid$miss_rate_darker),
                 lighter = dar_percent(grid$miss_rate_lighter),
                 duty = grid$duty_met, harm = grid$harm_per_1000)[shown, ], row.names = FALSE)
stopifnot(all(diff(grid$missed) >= 0), all(diff(grid$unnecessary) <= 0))   # the trade-off is monotone

## ---- w2-two-thresholds ----
pick_unconstrained <- function(harm) grid[which.min(harm), ]
pick_constrained   <- function(harm) grid[grid$duty_met, ][which.min(harm[grid$duty_met]), ]
t_harm <- pick_unconstrained(grid$harm)       # expected-harm reasoning
t_duty <- pick_constrained(grid$harm)         # the same, under the duty constraint
t_deployed <- grid[grid$threshold == case_triage_threshold, ]

describe <- function(rule, x) {
  data.frame(rule = rule, threshold = x$threshold,
             missed_per_1000 = x$missed * per_1000, high_per_1000 = x$high * per_1000,
             unnecessary_per_1000 = x$unnecessary * per_1000, harm_per_1000 = x$harm_per_1000,
             missed_darker = format_prop(x$missed_darker, sum(hyp & darker)),
             missed_lighter = format_prop(x$missed_lighter, sum(hyp & !darker)))
}
two_thresholds <- rbind(describe("harm only", t_harm),
                        describe("harm with duty", t_duty),
                        describe("as deployed", t_deployed))
cat("Per 1,000 patients\n")
print(data.frame(rule = two_thresholds$rule, threshold = two_thresholds$threshold,
                 missed = two_thresholds$missed_per_1000, high = two_thresholds$high_per_1000,
                 unnecessary = two_thresholds$unnecessary_per_1000, harm = two_thresholds$harm_per_1000),
      row.names = FALSE)
cat("Missed hypoxaemia by pigmentation\n")
print(data.frame(rule = two_thresholds$rule, darker = two_thresholds$missed_darker,
                 lighter = two_thresholds$missed_lighter), row.names = FALSE)

fewer_missed_per_1000 <- (t_harm$missed - t_duty$missed) * per_1000
extra_high_per_1000   <- (t_duty$high - t_harm$high) * per_1000
cat("Duty minus harm-only threshold:", t_duty$threshold - t_harm$threshold, "\n",
    " per 1,000: fewer missed", fewer_missed_per_1000, "| extra high triages", extra_high_per_1000, "\n")
cat("Deployed 0.20 against", t_duty$threshold, "per 1,000:\n",
    " missed", t_deployed$missed * per_1000, "vs", t_duty$missed * per_1000,
    "| high triages", t_deployed$high * per_1000, "vs", t_duty$high * per_1000, "\n")

stopifnot(
  t_duty$threshold <= t_harm$threshold,              # the duty never asks for a higher threshold
  isTRUE(all.equal(t_harm$threshold, 0.12)), isTRUE(all.equal(t_duty$threshold, 0.12)),
  fewer_missed_per_1000 == 0, extra_high_per_1000 == 0,
  t_harm$missed_darker == 16, t_harm$missed_lighter == 2,
  t_deployed$missed_darker == 54, t_deployed$missed_lighter == 6, !t_deployed$duty_met,
  isTRUE(all.equal(t_deployed$missed * per_1000, 15)), isTRUE(all.equal(t_duty$missed * per_1000, 4.5)),
  isTRUE(all.equal(t_deployed$high * per_1000, 184.5)), isTRUE(all.equal(t_duty$high * per_1000, 240.75))
)

## ---- fig-w2-thresholds ----
miss_long <- data.frame(
  threshold = rep(grid$threshold, 2),
  group = factor(rep(c("darker pigmentation", "lighter pigmentation"), each = nrow(grid)),
                 levels = c("lighter pigmentation", "darker pigmentation")),
  miss_rate = c(grid$miss_rate_darker, grid$miss_rate_lighter)
)
marks <- data.frame(threshold = c(t_harm$threshold, case_triage_threshold), y = c(0.92, 0.80),
                    label = c("minimum expected harm\n(cost ratio 10), also\nmeets the duty", "as deployed"))
p_thr <- ggplot(miss_long, aes(threshold, miss_rate, colour = group, linetype = group)) +
  geom_hline(yintercept = duty_limit, colour = unname(dar_colours["red"]), linewidth = 0.6) +
  annotate("text", x = 0.215, y = duty_limit + 0.025, hjust = 0, size = 3.3, colour = unname(dar_colours["red"]),
           label = "duty: at most 10% missed in each group") +
  geom_vline(data = marks, aes(xintercept = threshold), colour = "grey40", linetype = "22") +
  geom_text(data = marks, aes(x = threshold + 0.005, y = y, label = label), inherit.aes = FALSE,
            hjust = 0, vjust = 1, size = 3.1, colour = "grey25") +
  geom_step(linewidth = 0.8) +
  scale_colour_manual(values = unname(dar_colours[c("blue", "orange")])) +
  scale_linetype_manual(values = dar_linetypes[1:2]) +
  scale_y_continuous(labels = function(x) dar_percent(x, 0), limits = c(0, 0.92)) +
  labs(x = "Score threshold for high triage priority", y = "Hypoxaemic patients missed",
       colour = NULL, linetype = NULL,
       caption = paste0("Synthetic teaching cohort, n = 4,000 patients, 643 with hypoxaemia (192 darker, ",
                        "451 lighter pigmentation).\nCost ratio and duty limit are assumptions.")) +
  theme_dar()
show_figure(p_thr, "w2-thresholds.png")

## ---- w2-cost-ratios ----
# Counter-check: the cost ratio is a value assumption. Repeat the choice for other ratios.
cost_ratio_table <- do.call(rbind, lapply(c(1, 2, 3, 5, 10, 20), function(r) {
  harm <- r * grid$missed + grid$unnecessary
  u <- pick_unconstrained(harm)
  k <- pick_constrained(harm)
  data.frame(cost_ratio = r, harm_threshold = u$threshold, duty_met = u$duty_met, duty_threshold = k$threshold,
             fewer_missed_per_1000 = (u$missed - k$missed) * per_1000,
             extra_high_per_1000 = (k$high - u$high) * per_1000)
}))
cat("Thresholds for other cost ratios; differences per 1,000 patients (duty minus harm-only)\n")
print(data.frame(ratio = cost_ratio_table$cost_ratio, harm_only = cost_ratio_table$harm_threshold,
                 duty_met = cost_ratio_table$duty_met, with_duty = cost_ratio_table$duty_threshold,
                 fewer_missed = cost_ratio_table$fewer_missed_per_1000,
                 extra_high = cost_ratio_table$extra_high_per_1000), row.names = FALSE)

# Which cost ratios make the deployed threshold 0.20 the harm-minimising choice?
ratio_scan <- seq(0.5, 20, by = 0.05)
best_at <- vapply(ratio_scan, function(r) grid$threshold[which.min(r * grid$missed + grid$unnecessary)], numeric(1))
implied <- range(ratio_scan[abs(best_at - case_triage_threshold) < 1e-9])
cat("The deployed threshold 0.20 minimises expected harm for cost ratios from", implied[1], "to", implied[2], "\n")

r3 <- cost_ratio_table[cost_ratio_table$cost_ratio == 3, ]
stopifnot(
  all(cost_ratio_table$duty_threshold <= cost_ratio_table$harm_threshold),
  isTRUE(all.equal(r3$harm_threshold, 0.19)), isTRUE(all.equal(r3$duty_threshold, 0.12)), !r3$duty_met,
  isTRUE(all.equal(r3$fewer_missed_per_1000, 9)), isTRUE(all.equal(r3$extra_high_per_1000, 50.5)),
  isTRUE(all.equal(cost_ratio_table$harm_threshold[cost_ratio_table$cost_ratio == 2], 0.20)),
  isTRUE(all.equal(implied, c(1.65, 2.8)))
)

## ---- w2-alarm-simulation ----
# Part B (unit 07): a fictitious bedside monitor. One nurse watches the central screen for several
# continuously monitored patients during a 12-hour shift; SpO2 is shown once per minute (seed 20261119).
set.seed(20261119)
n_patient_shifts <- 2520          # divisible by 1 to 10 and 12, so patient-shifts group into nurse shifts
minutes <- 720
pig <- factor(ifelse(runif(n_patient_shifts) < 0.30, "darker", "lighter"), levels = c("lighter", "darker"))
baseline <- runif(n_patient_shifts, 93, 98)                  # true saturation at rest (assumption)
wander <- matrix(as.numeric(stats::filter(matrix(rnorm(minutes * n_patient_shifts, 0, 0.6),
                                                 minutes, n_patient_shifts), 0.8, method = "recursive")),
                 minutes, n_patient_shifts)                 # slow physiological variation

# True desaturation events (assumption): about 0.15 per patient and shift, 6-20 minutes, nadir 80-86%
n_events <- rpois(n_patient_shifts, 0.15)
events <- data.frame(ps = rep(seq_len(n_patient_shifts), n_events))
events$start <- sample.int(minutes - 30, nrow(events), replace = TRUE)
events$length <- sample(6:20, nrow(events), replace = TRUE)
events$nadir <- runif(nrow(events), 80, 86)
dip <- matrix(0, minutes, n_patient_shifts)
for (k in seq_len(nrow(events))) {
  at <- events$start[k] + 0:(events$length[k] + 3)
  shape <- c(0.5, rep(1, events$length[k]), 0.66, 0.33, 0)
  dip[at, events$ps[k]] <- pmax(dip[at, events$ps[k]], (baseline[events$ps[k]] - events$nadir[k]) * shape)
}
sao2 <- sweep(wander - dip, 2, baseline, "+")
sao2 <- pmin(pmax(sao2, 70), 100)

# Artefacts (assumption): about 6 per patient and shift, 1-3 minutes, the reading drops by 4-14 points
n_artefacts <- rpois(n_patient_shifts, 6)
artefacts <- data.frame(ps = rep(seq_len(n_patient_shifts), n_artefacts))
artefacts$start <- sample.int(minutes - 3, nrow(artefacts), replace = TRUE)
artefacts$length <- sample(1:3, nrow(artefacts), replace = TRUE)
artefacts$drop <- runif(nrow(artefacts), 4, 14)
artefact <- matrix(0, minutes, n_patient_shifts)
for (k in seq_len(nrow(artefacts))) {
  at <- artefacts$start[k] + seq_len(artefacts$length[k]) - 1
  artefact[at, artefacts$ps[k]] <- artefacts$drop[k]
}

# Displayed SpO2: true saturation + oximeter error of the shared case + artefact + small noise, integer
pig_matrix <- matrix(rep(as.character(pig), each = minutes), minutes, n_patient_shifts)
spo2 <- round(pmin(sao2 + oximeter_bias(sao2, pig_matrix) - artefact +
                     matrix(rnorm(minutes * n_patient_shifts, 0, 0.5), minutes, n_patient_shifts), 100))
dim(spo2) <- c(minutes, n_patient_shifts)
cat("Patient-shifts:", n_patient_shifts, "| true desaturation events:", nrow(events),
    "| artefacts:", nrow(artefacts), "\n")
stopifnot(nrow(events) == 369, all(events$nadir < 88))

## ---- fig-w2-trace ----
# One patient-shift per pigmentation group with a deep true event (nadir below 84%)
pick <- vapply(c("lighter", "darker"), function(g) {
  events$ps[which(pig[events$ps] == g & events$nadir < 84)[1]]
}, numeric(1))
trace <- do.call(rbind, lapply(names(pick), function(g) {
  data.frame(patient = paste("Patient with", g, "pigmentation"), minute = rep(seq_len(minutes), 2),
             series = rep(c("displayed SpO2", "true SaO2"), each = minutes),
             value = c(spo2[, pick[[g]]], sao2[, pick[[g]]]))
}))
trace$patient <- factor(trace$patient, levels = paste("Patient with", c("lighter", "darker"), "pigmentation"))
p_trace <- ggplot(trace, aes(minute / 60, value, colour = series, linetype = series)) +
  geom_hline(yintercept = 92, colour = unname(dar_colours["orange"]), linewidth = 0.6) +
  geom_hline(yintercept = 88, colour = unname(dar_colours["red"]), linewidth = 0.6) +
  geom_text(data = data.frame(x = 0.1, y = c(91.1, 87.1), label = c("sensitive limit 92%", "conservative limit 88%")),
            aes(x = x, y = y, label = label), inherit.aes = FALSE, hjust = 0, size = 3) +
  geom_line(linewidth = 0.4) +
  facet_wrap(~ patient, ncol = 1) +
  scale_colour_manual(values = c("displayed SpO2" = unname(dar_colours["blue"]), "true SaO2" = "grey35")) +
  scale_linetype_manual(values = c("displayed SpO2" = "solid", "true SaO2" = "22")) +
  scale_x_continuous(breaks = seq(0, 12, 2)) +
  labs(x = "Hours into the shift", y = "Saturation (%)", colour = NULL, linetype = NULL,
       caption = paste0("Synthetic monitor traces, two of ", dar_number(n_patient_shifts), " patient-shifts. ",
                        "Dips without a grey dip are artefacts.\nOximeter error as in the shared case ",
                        "(teaching assumption).")) +
  theme_dar()
show_figure(p_trace, "w2-trace.png", height = 5.5)

## ---- w2-alarm-defaults ----
# An alarm starts whenever the displayed SpO2 falls below the limit L after being at or above it.
# A true event is detected if the display is below L at least once during the event.
alarm_limits <- 84:94
per_patient_shift <- lapply(alarm_limits, function(L) {
  below <- spo2 < L
  onset <- below & rbind(FALSE, !below[-minutes, , drop = FALSE])
  detected <- vapply(seq_len(nrow(events)), function(k) {
    any(below[events$start[k] + 0:(events$length[k] + 3), events$ps[k]])
  }, logical(1))
  list(limit = L, alarms = colSums(onset), detected = detected)
})

# Response model (assumption): the nurse answers an alarm with probability p = 1 / (1 + A / 20),
# where A is the number of alarms the nurse hears in the shift. Each true event needs one answer.
respond <- function(alarms_per_shift) 1 / (1 + alarms_per_shift / 20)
nurse_view <- function(patients_per_nurse) {
  nurse <- (seq_len(n_patient_shifts) - 1) %/% patients_per_nurse
  do.call(rbind, lapply(per_patient_shift, function(x) {
    A <- tapply(x$alarms, nurse, sum)
    p <- respond(A)
    p_event <- p[as.character(nurse[events$ps])]
    answered <- x$detected * p_event
    ev_darker <- pig[events$ps] == "darker"
    data.frame(patients_per_nurse = patients_per_nurse, limit = x$limit,
               alarms_per_shift = mean(A), response = mean(p),
               events_per_shift = nrow(events) / length(A),
               detected_per_shift = sum(x$detected) / length(A),
               answered_per_shift = sum(answered) / length(A),
               share_answered = sum(answered) / nrow(events),
               answered_darker = sum(answered[ev_darker]) / sum(ev_darker),
               answered_lighter = sum(answered[!ev_darker]) / sum(!ev_darker),
               detected_darker = mean(x$detected[ev_darker]), detected_lighter = mean(x$detected[!ev_darker]))
  }))
}
patients_per_nurse <- 8                               # assumption for the observation area of the case
defaults <- c(sensitive = 92, conservative = 88)
alarm_table <- do.call(rbind, lapply(c(1:10, 12), nurse_view))
at_load <- alarm_table[alarm_table$patients_per_nurse == patients_per_nurse & alarm_table$limit %in% defaults, ]
at_load$default <- names(defaults)[match(at_load$limit, defaults)]
print(data.frame(default = at_load$default, limit = at_load$limit,
                 alarms_per_shift = round(at_load$alarms_per_shift, 1), response = round(at_load$response, 2),
                 events = round(at_load$events_per_shift, 2), detected = round(at_load$detected_per_shift, 2),
                 answered = round(at_load$answered_per_shift, 3)), row.names = FALSE)

sens <- at_load[at_load$default == "sensitive", ]
cons <- at_load[at_load$default == "conservative", ]
answered_per_100_sens <- 100 * sens$answered_per_shift
answered_per_100_cons <- 100 * cons$answered_per_shift
cat("Per 100 nurse shifts:", round(100 * sens$events_per_shift), "true events\n",
    " answered:", round(answered_per_100_sens, 1), "(sensitive) and", round(answered_per_100_cons, 1),
    "(conservative default)\n")
stopifnot(
  sens$alarms_per_shift > cons$alarms_per_shift,          # more alarms ...
  sens$detected_per_shift > cons$detected_per_shift,      # ... more true events detected ...
  sens$answered_per_shift < cons$answered_per_shift       # ... but fewer answered under this assumption
)

## ---- fig-w2-crossover ----
cross <- alarm_table[alarm_table$limit %in% defaults, ]
cross$default <- factor(ifelse(cross$limit == 92, "sensitive default (92%)", "conservative default (88%)"),
                        levels = c("sensitive default (92%)", "conservative default (88%)"))
cross_long <- data.frame(
  patients_per_nurse = rep(cross$patients_per_nurse, 3), default = rep(cross$default, 3),
  panel = factor(rep(c("All monitored patients", "Lighter pigmentation", "Darker pigmentation"),
                     each = nrow(cross)),
                 levels = c("All monitored patients", "Lighter pigmentation", "Darker pigmentation")),
  share = c(cross$share_answered, cross$answered_lighter, cross$answered_darker)
)
overall_s <- cross$share_answered[cross$limit == 92]
overall_c <- cross$share_answered[cross$limit == 88]
loads <- cross$patients_per_nurse[cross$limit == 92]
crossover_load <- min(loads[overall_s < overall_c])     # first load at which the sensitive default loses
p_cross <- ggplot(cross_long, aes(patients_per_nurse, share, colour = default, shape = default,
                                  linetype = default)) +
  geom_vline(xintercept = patients_per_nurse, colour = "grey60", linetype = "22") +
  geom_line() + geom_point(size = 2) +
  facet_wrap(~ panel, nrow = 1) +
  scale_colour_manual(values = unname(dar_colours[c("orange", "blue")])) +
  scale_shape_manual(values = dar_shapes[1:2]) +
  scale_linetype_manual(values = dar_linetypes[1:2]) +
  scale_x_continuous(breaks = c(1, 4, 8, 12)) +
  scale_y_continuous(labels = function(x) dar_percent(x, 0), limits = c(0, NA)) +
  labs(x = "Monitored patients per nurse", y = "True events answered",
       colour = NULL, shape = NULL, linetype = NULL,
       caption = paste0("Synthetic monitor data, ", dar_number(n_patient_shifts), " patient-shifts of 12 hours, ",
                        nrow(events), " true desaturation events.\nResponse p = 1 / (1 + alarms per shift / 20) ",
                        "(assumption). Dashed line: ", patients_per_nurse, " patients per nurse (assumption).")) +
  theme_dar()
show_figure(p_cross, "w2-crossover.png", width = 8, height = 4.5)
cat("The sensitive default answers fewer true events from", crossover_load, "monitored patients per nurse on\n")
stopifnot(overall_s[loads == 1] > overall_c[loads == 1],     # with one patient, sensitivity pays off
          crossover_load == 5, crossover_load <= patients_per_nurse,
          all(overall_s[loads >= crossover_load] < overall_c[loads >= crossover_load]))

## ---- w2-alarm-groups ----
# Counter-check: the same two defaults, split by the pigmentation of the monitored patient
print(data.frame(default = at_load$default,
                 detected_lighter = dar_percent(at_load$detected_lighter),
                 detected_darker = dar_percent(at_load$detected_darker),
                 answered_lighter = dar_percent(at_load$answered_lighter),
                 answered_darker = dar_percent(at_load$answered_darker)), row.names = FALSE)
stopifnot(
  sens$answered_lighter < cons$answered_lighter,          # for lighter pigmentation the conservative default wins
  sens$answered_darker > cons$answered_darker,            # for darker pigmentation it loses
  cons$detected_darker < 0.25, cons$detected_lighter == 1, sens$detected_lighter == 1
)

## ---- w2-save ----
save_csv(grid, "w2-thresholds.csv")
save_csv(cost_ratio_table, "w2-cost-ratios.csv")
save_csv(alarm_table, "w2-alarm-defaults.csv")
