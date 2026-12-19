# Lab W1 · Following the chain
# Data, Algorithms, Responsibility · Course, workshop W1 (teaching units 03-04)
# All data are synthetic and come from the shared teaching case in r/case.R. The score coefficients,
# the oximeter error and the blood-gas policy are teaching assumptions; no real device, score or
# hospital is described.
# Run in a fresh session from the repository root:  Rscript r/w1-chain.R
# Stand-alone runs write figures and tables to ./output (or to the folder in DAR_OUTPUT).

## ---- w1-setup ----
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

## ---- w1-packages ----
library(ggplot2)

## ---- w1-cohort ----
# Part A (unit 03): the shared teaching cohort, 200 patients, seed 20261111; row 1 is the index patient
cohort <- make_case_cohort()
index <- cohort[1, ]
print(index[, c("id", "age", "pigmentation", "resp_rate", "heart_rate", "spo2", "sao2", "score", "triage")],
      row.names = FALSE, digits = 3)

# The same score, once with the oximeter reading and once with the blood-gas value three hours later
index_score <- round(index$score, 3)
index_score_sao2 <- round(early_warning_score(index$sao2, index$resp_rate, index$heart_rate, index$age), 3)
index_triage_sao2 <- as.character(case_triage(index_score_sao2))
cat("With SpO2 ", index$spo2, "%: score ", index_score, " -> ", as.character(index$triage), " triage\n",
    "With SaO2 ", index$sao2, "%: score ", index_score_sao2, " -> ", index_triage_sao2, " triage\n", sep = "")

stopifnot(
  index$id == "INDEX", index$spo2 == 94, index$sao2 == 86,
  isTRUE(all.equal(index_score, 0.168)), index$triage == "low",
  isTRUE(all.equal(index_score_sao2, 0.769)), index_triage_sao2 == "high"
)

## ---- fig-w1-oximeter ----
oxi <- cohort
oxi$group <- factor(paste(oxi$pigmentation, "pigmentation"),
                    levels = c("lighter pigmentation", "darker pigmentation"))
p_oxi <- ggplot(oxi, aes(sao2, spo2, colour = group, shape = group)) +
  annotate("rect", xmin = -Inf, xmax = 88, ymin = 92, ymax = Inf, fill = unname(dar_colours["yellow"]),
           alpha = 0.25) +
  annotate("text", x = 76.5, y = 99.5, hjust = 0, vjust = 1, size = 3.3,
           label = "Occult hypoxaemia:\nSaO2 below 88%,\nSpO2 92% or more") +
  geom_vline(xintercept = 88, linetype = "22", colour = "grey40") +
  geom_hline(yintercept = 92, linetype = "22", colour = "grey40") +
  geom_abline(slope = 1, intercept = 0, colour = "grey70") +
  geom_point(alpha = 0.75, size = 2, position = position_jitter(width = 0, height = 0.15, seed = 1)) +
  annotate("point", x = index$sao2, y = index$spo2, shape = 21, size = 5, stroke = 1.2, colour = "black") +
  annotate("segment", x = index$sao2 + 0.4, y = index$spo2 + 0.4, xend = 88.7, yend = 97.4,
           colour = "black", linewidth = 0.4) +
  annotate("text", x = 88.8, y = 97.6, hjust = 0, vjust = 0, size = 3.3,
           label = "Index patient\nSaO2 86%, SpO2 94%") +
  scale_colour_manual(values = unname(dar_colours[c("blue", "orange")])) +
  scale_shape_manual(values = dar_shapes[1:2]) +
  scale_x_continuous(limits = c(76, 100.5)) +
  scale_y_continuous(limits = c(80, 101.5)) +
  labs(x = "Arterial saturation SaO2 in the blood gas (%)", y = "Oximeter reading SpO2 (%)",
       colour = NULL, shape = NULL,
       caption = paste0("Synthetic teaching cohort, n = 200 patients; grey line = reading equals blood gas.\n",
                        "The oximeter error is a teaching assumption (direction as in Sjoding et al. 2020).")) +
  theme_dar()
show_figure(p_oxi, "w1-oximeter.png")

## ---- w1-triage-table ----
# Triage received against the reference (hypoxaemia = SaO2 below 88% in the blood gas)
hyp <- cohort$hypoxaemia == 1
darker <- cohort$pigmentation == "darker"
triage_table <- table(triage = cohort$triage,
                      blood_gas = factor(cohort$hypoxaemia, levels = c(1, 0),
                                         labels = c("hypoxaemia", "no hypoxaemia")))
print(addmargins(triage_table))

occult <- hyp & cohort$spo2 >= 92                 # hypoxaemia that the reading hides
missed <- hyp & cohort$triage == "low"            # hypoxaemia with low triage priority
group_table <- data.frame(
  group      = c("darker", "lighter"),
  patients   = c(sum(darker), sum(!darker)),
  hypoxaemic = c(sum(hyp & darker), sum(hyp & !darker)),
  occult     = c(format_prop(sum(occult & darker), sum(hyp & darker)),
                 format_prop(sum(occult & !darker), sum(hyp & !darker))),
  missed     = c(format_prop(sum(missed & darker), sum(hyp & darker)),
                 format_prop(sum(missed & !darker), sum(hyp & !darker)))
)
print(group_table[, c("group", "patients", "hypoxaemic")], row.names = FALSE)
print(group_table[, c("group", "occult", "missed")], row.names = FALSE)

# Target values of the shared case
stopifnot(
  nrow(cohort) == 200, sum(hyp) == 25,
  sum(hyp & darker) == 8, sum(hyp & !darker) == 17,
  sum(occult & darker) == 5, sum(occult & !darker) == 1,
  sum(missed & darker) == 3, sum(missed & !darker) == 0,
  sum(cohort$triage == "high") == 30
)

## ---- w1-scenarios ----
# Part B (unit 03): repair exactly one link at a time and count the triage decisions that change.
# S4 needs a score without the SpO2 term. It is not refitted: the SpO2 coefficient is set to 0 and the
# intercept is re-centred so that the mean score in the cohort stays the same.
b <- case_score_coefficients
m <- case_score_centres
lp_without_spo2 <- b[["resp_rate"]] * (cohort$resp_rate - m[["resp_rate"]]) +
  b[["heart_rate"]] * (cohort$heart_rate - m[["heart_rate"]]) +
  b[["age"]] * (cohort$age - m[["age"]])
intercept_without_spo2 <- uniroot(function(a) mean(plogis(a + lp_without_spo2)) - mean(cohort$score),
                                  interval = c(-10, 10), tol = 1e-10)$root
score_without_spo2 <- plogis(intercept_without_spo2 + lp_without_spo2)
stopifnot(abs(mean(score_without_spo2) - mean(cohort$score)) < 1e-8)

triage_by_scenario <- list(
  "S0 as deployed"    = cohort$triage,
  "S1 exact reading"  = case_triage(early_warning_score(cohort$sao2, cohort$resp_rate,   # oximeter shows SaO2
                                                        cohort$heart_rate, cohort$age)),
  "S2 RR rule"        = factor(ifelse(cohort$triage == "high" | cohort$resp_rate >= 24,  # nurse: RR >= 24 -> high
                                      "high", "low"), levels = c("high", "low")),
  "S3 threshold 0.15" = case_triage(cohort$score, threshold = 0.15),
  "S4 no SpO2 term"   = case_triage(score_without_spo2)
)
link_repaired <- c("none", "sensor/reading", "action", "output", "model")

deployed_high <- cohort$triage == "high"
scenario_table <- do.call(rbind, lapply(seq_along(triage_by_scenario), function(k) {
  high <- triage_by_scenario[[k]] == "high"
  data.frame(
    scenario         = names(triage_by_scenario)[k],
    link             = link_repaired[k],
    changed          = sum(high != deployed_high),
    up               = sum(high & !deployed_high),        # low -> high
    down             = sum(!high & deployed_high),        # high -> low
    index            = ifelse(high[1], "high", "low"),     # triage of the index patient
    high             = sum(high),
    extra_high       = sum(high) - sum(deployed_high),     # net change in high-priority workload
    unnecessary      = sum(high & !hyp),                   # high priority without hypoxaemia
    missed_darker_n  = sum(!high & hyp & darker),
    missed_lighter_n = sum(!high & hyp & !darker),
    darker           = format_prop(sum(!high & hyp & darker), sum(hyp & darker)),
    lighter          = format_prop(sum(!high & hyp & !darker), sum(hyp & !darker))
  )
}))
cat("Changed triage decisions (n = 200) and the index patient\n")
print(scenario_table[, c("scenario", "link", "changed", "up", "down", "index")], row.names = FALSE)
cat("\nWorkload: high-priority triages\n")
print(scenario_table[, c("scenario", "high", "extra_high", "unnecessary")], row.names = FALSE)
cat("\nMissed hypoxaemia (low triage) by pigmentation\n")
print(scenario_table[, c("scenario", "darker", "lighter")], row.names = FALSE)

# Target value of the shared case (7 changes for the sensor) and the derived values of the other links
stopifnot(
  scenario_table$changed[2] == 7,
  identical(scenario_table$changed, c(0L, 7L, 5L, 10L, 19L)),
  identical(scenario_table$high, c(30L, 33L, 35L, 40L, 25L)),
  identical(scenario_table$unnecessary, c(8L, 8L, 12L, 15L, 11L)),
  identical(scenario_table$missed_darker_n, c(3L, 0L, 2L, 0L, 4L)),
  identical(scenario_table$missed_lighter_n, c(0L, 0L, 0L, 0L, 7L)),
  identical(scenario_table$index, c("low", "high", "low", "high", "high"))
)

## ---- fig-w1-links ----
links_long <- data.frame(
  scenario = factor(rep(scenario_table$scenario, 2), levels = rev(scenario_table$scenario)),
  group    = factor(rep(c("darker pigmentation", "lighter pigmentation"), each = nrow(scenario_table)),
                    levels = c("lighter pigmentation", "darker pigmentation")),
  missed   = c(scenario_table$missed_darker_n, scenario_table$missed_lighter_n),
  label    = c(sprintf("%d/%d", scenario_table$missed_darker_n, sum(hyp & darker)),
               sprintf("%d/%d", scenario_table$missed_lighter_n, sum(hyp & !darker)))
)
p_links <- ggplot(links_long, aes(x = scenario, y = missed, fill = group)) +
  geom_col(position = position_dodge(width = 0.75), width = 0.7) +
  geom_text(aes(label = label), position = position_dodge(width = 0.75), hjust = -0.2, size = 3.3) +
  coord_flip() +
  scale_fill_manual(values = unname(dar_colours[c("blue", "orange")]),
                    guide = guide_legend(reverse = TRUE)) +
  scale_y_continuous(limits = c(0, 8.5), breaks = 0:8) +
  labs(x = NULL, y = "Hypoxaemic patients with low triage priority (missed)", fill = NULL,
       caption = paste0("Synthetic teaching cohort, n = 200 patients, 25 with hypoxaemia\n",
                        "(8 darker, 17 lighter pigmentation). One link repaired per scenario.")) +
  theme_dar()
show_figure(p_links, "w1-links.png")

## ---- w1-moved ----
# Look again at S1: who moves when the oximeter reads exactly, and in which direction?
sensor_high <- triage_by_scenario[["S1 exact reading"]] == "high"
moved <- cohort[sensor_high != deployed_high, c("id", "pigmentation", "spo2", "sao2", "hypoxaemia", "triage")]
moved$with_sao2 <- ifelse(sensor_high[sensor_high != deployed_high], "high", "low")
print(moved, row.names = FALSE)
stopifnot(nrow(moved) == 7,
          sum(moved$with_sao2 == "high") == 5, sum(moved$with_sao2 == "low") == 2,
          sum(moved$hypoxaemia[moved$with_sao2 == "high"]) == 3,
          all(moved$hypoxaemia[moved$with_sao2 == "low"] == 0))

## ---- w1-feedback ----
# Part C (unit 04): a feedback loop over three rounds of 1,000 patients (n = 3,000, seed 20261121).
# Variant "routine": only patients rated high receive a blood gas, so the label "hypoxaemia" exists only
# for them. After each round the data science team refits a logistic score on all patients labelled so
# far and uses it in the next round (threshold 0.20). Variant "control": in addition, a random 10% of
# patients receive a blood gas whatever their rating (the same random draw in both variants, seed 20261122).
loop_cohort <- make_case_cohort(n = 3000, seed = 20261121)
loop_cohort$round <- rep(1:3, each = 1000)
set.seed(20261122)
control_draw <- runif(nrow(loop_cohort)) < 0.10

run_loop <- function(with_control) {
  d <- loop_cohort
  d$rated_high <- NA
  d$blood_gas <- NA
  fit <- NULL
  for (r in 1:3) {
    now <- d$round == r
    risk <- if (is.null(fit)) d$score[now] else predict(fit, newdata = d[now, ], type = "response")
    d$rated_high[now] <- risk >= case_triage_threshold
    d$blood_gas[now] <- d$rated_high[now] | (with_control & control_draw[now])
    labelled <- d[d$round <= r & d$blood_gas, ]          # the only patients with a known label
    fit <- glm(hypoxaemia ~ spo2 + resp_rate + heart_rate + age, family = binomial, data = labelled)
  }
  d$variant <- if (with_control) "control" else "routine"
  d
}
loop_runs <- rbind(run_loop(FALSE), run_loop(TRUE))

feedback_table <- do.call(rbind, lapply(split(loop_runs, list(loop_runs$pigmentation, loop_runs$round,
                                                              loop_runs$variant)), function(s) {
  h <- s$hypoxaemia == 1
  data.frame(
    variant = s$variant[1], round = s$round[1], group = as.character(s$pigmentation[1]),
    patients = nrow(s), blood_gas = sum(s$blood_gas), share_tested = mean(s$blood_gas),
    hypoxaemic = sum(h), hyp_tested = sum(s$blood_gas & h), share_hyp_tested = mean(s$blood_gas[h]),
    missed = sum(h & !s$rated_high),                     # hypoxaemia with low priority (true number)
    seen = sum(h & !s$rated_high & s$blood_gas),         # ... of which visible in the labels
    extra_tests = sum(s$blood_gas & !s$rated_high)       # blood gases from the control sample
  )
}))
feedback_table <- feedback_table[order(feedback_table$variant != "routine", feedback_table$round,
                                       feedback_table$group), ]
rownames(feedback_table) <- NULL

for (v in c("routine", "control")) {
  x <- feedback_table[feedback_table$variant == v, ]
  cat(if (v == "routine") "\nVariant 'routine': blood gas only after high triage\n"
      else "\nVariant 'control': high triage plus a random 10% control sample\n")
  print(data.frame(round = x$round, group = x$group,
                   blood_gas = sprintf("%d/%d = %s", x$blood_gas, x$patients, dar_percent(x$share_tested)),
                   extra_tests = x$extra_tests), row.names = FALSE)
  print(data.frame(round = x$round, group = x$group,
                   hyp_tested = mapply(format_prop, x$hyp_tested, x$hypoxaemic),
                   missed = x$missed, seen = x$seen), row.names = FALSE)
}

# Direction asserted for every round and both variants: patients with darker pigmentation receive a
# blood gas less often, both among all patients and among those who really are hypoxaemic.
by_cell <- split(feedback_table, list(feedback_table$variant, feedback_table$round))
stopifnot(
  nrow(loop_cohort) == 3000, length(by_cell) == 6,
  all(vapply(by_cell, function(x) x$share_tested[x$group == "darker"] <
               x$share_tested[x$group == "lighter"], logical(1))),
  all(vapply(by_cell, function(x) x$share_hyp_tested[x$group == "darker"] <
               x$share_hyp_tested[x$group == "lighter"], logical(1)))
)
routine <- feedback_table[feedback_table$variant == "routine", ]
controlled <- feedback_table[feedback_table$variant == "control", ]
# Without a control sample the labels never show a missed case (apparent sensitivity 100%),
# although hypoxaemia is missed in every round
stopifnot(all(routine$seen == 0), all(tapply(routine$missed, routine$round, sum) > 0),
          sum(controlled$seen) >= 1,
          sum(controlled$seen[controlled$group == "darker"]) >= sum(controlled$seen[controlled$group == "lighter"]))
# Derived values of these seeds, pinned
stopifnot(
  identical(routine$hyp_tested[routine$group == "darker"], c(43L, 33L, 35L)),
  identical(routine$hypoxaemic[routine$group == "darker"], c(60L, 35L, 46L)),
  identical(routine$missed[routine$group == "darker"], c(17L, 2L, 11L)),
  identical(routine$missed[routine$group == "lighter"], c(1L, 0L, 1L)),
  identical(controlled$seen[controlled$group == "darker"], c(2L, 0L, 0L)),
  identical(controlled$seen[controlled$group == "lighter"], c(0L, 0L, 0L)),
  sum(controlled$extra_tests) == 228, sum(loop_cohort$hypoxaemia) == 502
)
routine_tests <- tapply(routine$blood_gas, routine$round, sum)
missed_darker_routine <- sum(routine$missed[routine$group == "darker"])
missed_lighter_routine <- sum(routine$missed[routine$group == "lighter"])
extra_tests_total <- sum(controlled$extra_tests)
seen_control <- sum(controlled$seen)
cat("\nRoutine variant: blood gases per round", routine_tests, "\n",
    " missed hypoxaemia", missed_darker_routine, "(darker) and", missed_lighter_routine,
    "(lighter); seen in the labels: 0\n")
cat("Control variant:", extra_tests_total, "extra blood gases;", seen_control, "missed hypoxaemia made visible\n")

## ---- fig-w1-feedback ----
fb <- feedback_table
ci <- t(mapply(prop_ci, fb$hyp_tested, fb$hypoxaemic))
fb$lower <- ci[, "lower"]
fb$upper <- ci[, "upper"]
fb$group <- factor(paste(fb$group, "pigmentation"), levels = c("lighter pigmentation", "darker pigmentation"))
fb$variant <- factor(fb$variant, levels = c("routine", "control"),
                     labels = c("Blood gas only after high triage", "Plus random 10% control sample"))
p_fb <- ggplot(fb, aes(x = round, y = share_hyp_tested, colour = group, shape = group, linetype = group)) +
  geom_line(position = position_dodge(width = 0.25)) +
  geom_pointrange(aes(ymin = lower, ymax = upper), position = position_dodge(width = 0.25)) +
  facet_wrap(~ variant) +
  scale_colour_manual(values = unname(dar_colours[c("blue", "orange")])) +
  scale_shape_manual(values = dar_shapes[1:2]) +
  scale_linetype_manual(values = dar_linetypes[1:2]) +
  scale_x_continuous(breaks = 1:3, labels = paste("Round", 1:3)) +
  scale_y_continuous(labels = function(x) dar_percent(x, 0), limits = c(0.4, 1)) +
  labs(x = NULL, y = "Hypoxaemic patients with a blood gas",
       colour = NULL, shape = NULL, linetype = NULL,
       caption = paste0("Synthetic teaching cohort, n = 3,000 patients in three rounds of 1,000; ",
                        sum(loop_cohort$hypoxaemia), " with hypoxaemia.\n",
                        "Bars: exact 95% intervals. Blood-gas policy and refit are teaching assumptions.")) +
  theme_dar()
show_figure(p_fb, "w1-feedback.png")

## ---- w1-save ----
save_csv(cohort, "w1-case-cohort.csv")
save_csv(scenario_table, "w1-chain-scenarios.csv")
save_csv(feedback_table, "w1-feedback-rounds.csv")
