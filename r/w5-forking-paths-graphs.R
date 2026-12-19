# Lab W5 · Forking paths and honest graphs
# Data, Algorithms, Responsibility · Course, workshop W5 (teaching units 18-19)
# All data are synthetic. In Part A no outcome differs between the arms, so every "significant"
# result is a false positive by construction. The counts in Part B are synthetic and fixed by design.
# The size of a follow-up study and the axis start of the misleading graph are teaching assumptions.
# Run in a fresh session from the repository root:  Rscript r/w5-forking-paths-graphs.R
# Stand-alone runs write figures and tables to ./output (or to the folder in DAR_OUTPUT).

## ---- w5-setup ----
# Locate the folder with style.R and course.R, whatever the working directory
script_dir <- local({
  arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  here <- if (length(arg) == 1) dirname(gsub("~+~", " ", sub("^--file=", "", arg), fixed = TRUE)) else "."
  candidates <- c(here, "r", ".", "../r")
  candidates[file.exists(file.path(candidates, "style.R"))][1]
})
source(file.path(script_dir, "style.R"))
source(file.path(script_dir, "course.R"))

## ---- w5-packages ----
library(ggplot2)

## ---- w5-simulate ----
# Part A (unit 18): 2,000 two-arm studies, 50 people per arm, 20 outcomes per person.
# The two arms come from the same distribution on every outcome (null outcomes).
set.seed(20261115)
n_studies  <- 2000
n_per_arm  <- 50
n_outcomes <- 20
arm <- rep(c("control", "intervention"), each = n_per_arm)

# One study: a 100 x 20 matrix of standardised outcomes. rho is the correlation between the
# outcomes of the same person (0 = independent outcomes).
simulate_study <- function(rho = 0) {
  shared <- rnorm(2 * n_per_arm)                                   # common part of one person
  own    <- matrix(rnorm(2 * n_per_arm * n_outcomes), ncol = n_outcomes)
  sqrt(rho) * shared + sqrt(1 - rho) * own
}

# Two-sample t-test with equal variances for all 20 columns at once (two-sided p-values)
t_test_p <- function(y) {
  a <- y[arm == "control", , drop = FALSE]
  b <- y[arm == "intervention", , drop = FALSE]
  pooled_var <- (colSums(sweep(a, 2, colMeans(a))^2) + colSums(sweep(b, 2, colMeans(b))^2)) /
    (2 * n_per_arm - 2)
  t <- (colMeans(b) - colMeans(a)) / sqrt(pooled_var * 2 / n_per_arm)
  2 * pt(-abs(t), df = 2 * n_per_arm - 2)
}

# Check on one study: the vectorised test returns exactly what t.test() returns
y_check <- simulate_study()
p_ttest <- apply(y_check, 2, function(v) {
  t.test(v[arm == "intervention"], v[arm == "control"], var.equal = TRUE)$p.value
})
stopifnot(isTRUE(all.equal(t_test_p(y_check), p_ttest)))

# 2,000 studies x 20 p-values
p_independent <- t(replicate(n_studies, t_test_p(simulate_study(rho = 0))))
dim(p_independent)

## ---- w5-example-study ----
# Look at the data: all 20 p-values of the first study with at least one p < 0.05,
# sorted, with the Bonferroni- and Benjamini-Hochberg-adjusted p-values next to them
example_id <- which(apply(p_independent, 1, min) < 0.05)[1]
p_example <- p_independent[example_id, ]
example_study <- data.frame(
  outcome      = seq_len(n_outcomes),
  p            = p_example,
  p_bonferroni = p.adjust(p_example, "bonferroni"),
  p_bh         = p.adjust(p_example, "BH")
)
example_study <- example_study[order(example_study$p), ]
example_hits <- sum(p_example < 0.05)
example_best <- example_study[1, ]
cat("Study", example_id, "of", n_studies, ":", example_hits, "of", n_outcomes,
    "outcomes with p < 0.05; smallest p =", sprintf("%.4f", example_best$p),
    "for outcome", example_best$outcome, "\n")
print(example_study, digits = 3, row.names = FALSE)

## ---- w5-correction ----
# Share of studies that can report at least one "significant" outcome, under four reporting rules
any_below <- function(p, method = "none") apply(p, 1, function(x) any(p.adjust(x, method) < 0.05))
positive_uncorrected <- any_below(p_independent)
positive_primary     <- p_independent[, 1] < 0.05      # outcome 1 fixed in advance as primary outcome
positive_bonferroni  <- any_below(p_independent, "bonferroni")
positive_bh          <- any_below(p_independent, "BH")

rules <- data.frame(
  rule = c("Any of 20 outcomes, no correction",
           "Pre-registered primary outcome only",
           "Any of 20 outcomes, Bonferroni",
           "Any of 20 outcomes, Benjamini-Hochberg"),
  positive = c(sum(positive_uncorrected), sum(positive_primary),
               sum(positive_bonferroni), sum(positive_bh)),
  studies = n_studies
)
rules$share <- rules$positive / rules$studies
rules$false_positive_studies <- mapply(format_prop, rules$positive, rules$studies)

# What the false positives cost (assumption): each positive study is followed by one confirmatory
# study of the same size (2 x 50 participants) that tests an effect which does not exist
follow_up_size <- 2 * n_per_arm
rules$findings_per_100 <- round(100 * rules$share)
rules$participants_per_100 <- rules$findings_per_100 * follow_up_size
print(rules[, c("rule", "false_positive_studies")], row.names = FALSE)
print(rules[, c("rule", "findings_per_100", "participants_per_100")], row.names = FALSE)

theory <- 1 - 0.95^n_outcomes                 # probability of at least one p < 0.05 in 20 null tests
theory_bonferroni <- 1 - (1 - 0.05 / n_outcomes)^n_outcomes
mean_hits <- mean(rowSums(p_independent < 0.05))
cat("Theory, 20 independent null outcomes: 1 - 0.95^20 =", dar_percent(theory),
    "; with Bonferroni:", dar_percent(theory_bonferroni), "\n")
cat("Mean number of outcomes with p < 0.05 per study:", sprintf("%.2f", mean_hits), "\n")

stopifnot(
  identical(dar_percent(theory), "64.2%"),
  rules$share[1] > 0.60, rules$share[1] < 0.68,              # forking paths: about two in three studies
  rules$share[2] > 0.03, rules$share[2] < 0.07,              # one pre-specified outcome: about 5%
  rules$share[3] < 0.07,                                     # Bonferroni
  rules$share[4] < 0.07,                                     # Benjamini-Hochberg
  all(positive_bh[positive_bonferroni]),                     # BH never rejects less than Bonferroni
  abs(mean_hits - 1) < 0.1                                   # 20 x 0.05 = 1 false positive per study
)

## ---- fig-w5-forking ----
# The more outcomes a study looks at, the more likely it finds "something"
k <- seq_len(n_outcomes)
min_p_first <- function(j) apply(p_independent[, seq_len(j), drop = FALSE], 1, min)
forking <- data.frame(
  outcomes = rep(k, 2),
  rule     = factor(rep(c("No correction", "Bonferroni"), each = n_outcomes),
                    levels = c("No correction", "Bonferroni")),
  simulated = c(sapply(k, function(j) mean(min_p_first(j) < 0.05)),
                sapply(k, function(j) mean(min_p_first(j) < 0.05 / j))),
  theory    = c(1 - 0.95^k, 1 - (1 - 0.05 / k)^k)
)
p_forking <- ggplot(forking, aes(outcomes, colour = rule, shape = rule, linetype = rule)) +
  geom_hline(yintercept = 0.05, colour = "grey60", linetype = "dotted") +
  geom_line(aes(y = theory)) +
  geom_point(aes(y = simulated), size = 2) +
  scale_colour_manual(values = unname(dar_colours[c("red", "blue")])) +
  scale_shape_manual(values = dar_shapes[1:2]) +
  scale_linetype_manual(values = dar_linetypes[1:2]) +
  scale_x_continuous(breaks = c(1, 5, 10, 15, 20)) +
  scale_y_continuous(labels = function(x) dar_percent(x, 0), limits = c(0, 0.7)) +
  labs(x = "Number of null outcomes examined per study",
       y = "Studies with at least one p < 0.05", colour = NULL, shape = NULL, linetype = NULL,
       caption = paste0("Synthetic: 2,000 two-arm studies, 50 per arm, no true effect.\n",
                        "Points = simulation, lines = theory; grey dotted line = 5%.")) +
  theme_dar()
show_figure(p_forking, "w5-forking-paths.png")

## ---- w5-countercheck-correlated ----
# Counter-check: the same 2,000 studies, but the 20 outcomes of one person are correlated (rho = 0.6)
set.seed(20261165)
p_correlated <- t(replicate(n_studies, t_test_p(simulate_study(rho = 0.6))))
positive_correlated     <- any_below(p_correlated)
positive_correlated_bon <- any_below(p_correlated, "bonferroni")
correlated <- data.frame(
  outcomes   = rep(c("Independent", "Correlated (rho = 0.6)"), each = 2),
  correction = rep(c("none", "Bonferroni"), 2),
  positive_studies = c(format_prop(sum(positive_uncorrected), n_studies),
                       format_prop(sum(positive_bonferroni), n_studies),
                       format_prop(sum(positive_correlated), n_studies),
                       format_prop(sum(positive_correlated_bon), n_studies))
)
print(correlated, row.names = FALSE)
stopifnot(
  mean(positive_correlated) < mean(positive_uncorrected),   # fewer independent chances ...
  mean(positive_correlated) > 0.20,                         # ... but still far above 5%
  mean(positive_correlated_bon) < 0.05                      # Bonferroni becomes conservative
)

## ---- w5-two-versions ----
# Part B (unit 19): one synthetic comparison of two versions of the early-warning score,
# 1,500 patients each. Outcome: missed deterioration (rated low, intensive care needed within 24 h).
# The counts are fixed by design (60 and 48); only the order of the rows is random.
set.seed(20261125)
n_each <- 1500
patients <- data.frame(
  id      = sprintf("P%04d", seq_len(2 * n_each)),
  version = factor(rep(c("Version 1", "Version 2"), each = n_each)),
  missed  = c(sample(rep(c(1, 0), c(60, n_each - 60))), sample(rep(c(1, 0), c(48, n_each - 48))))
)
two_versions <- data.frame(
  version  = levels(patients$version),
  missed   = as.vector(tapply(patients$missed, patients$version, sum)),
  patients = as.vector(table(patients$version))
)
two_versions$risk <- two_versions$missed / two_versions$patients
risk_ci <- t(mapply(prop_ci, two_versions$missed, two_versions$patients))
two_versions$lower <- risk_ci[, "lower"]
two_versions$upper <- risk_ci[, "upper"]
two_versions$risk_text <- mapply(format_prop, two_versions$missed, two_versions$patients)
print(two_versions[, c("version", "risk_text")], row.names = FALSE)

# Two effect statements from the same four numbers
rr <- two_versions$risk[2] / two_versions$risk[1]                         # relative risk
se_log_rr <- sqrt(1 / two_versions$missed[2] - 1 / two_versions$patients[2] +
                    1 / two_versions$missed[1] - 1 / two_versions$patients[1])
rr_ci <- exp(log(rr) + c(-1, 1) * qnorm(0.975) * se_log_rr)
rd <- two_versions$risk[1] - two_versions$risk[2]                         # absolute difference
two_prop <- prop.test(two_versions$missed, two_versions$patients)          # 95% CI for the difference
rd_ci <- two_prop$conf.int
nnt <- 1 / rd                                                             # patients per event avoided
effects <- data.frame(
  statement = c("Relative (headline)", "Absolute"),
  estimate  = c(sprintf("%s fewer missed deteriorations (relative risk %.2f, 95%% CI %.2f to %.2f)",
                        dar_percent(1 - rr, 0), rr, rr_ci[1], rr_ci[2]),
                sprintf("%.1f percentage points fewer (95%% CI %.1f to %.1f); 1 in %d patients",
                        100 * rd, 100 * rd_ci[1], 100 * rd_ci[2], round(nnt)))
)
cat(paste0(effects$statement, ": ", effects$estimate), sep = "\n")
cat("Two-sample test of proportions: p =", sprintf("%.2f", two_prop$p.value), "\n")

stopifnot(
  identical(two_versions$missed, c(60, 48)),
  isTRUE(all.equal(rr, 0.8)), isTRUE(all.equal(rd, 0.008)), isTRUE(all.equal(nnt, 125)),
  rd_ci[1] < 0, rr_ci[2] > 1,                     # both intervals include "no difference"
  two_prop$p.value > 0.05
)

## ---- fig-w5-misleading ----
# Display 1: bars, axis starting at 3%, relative headline, no denominators, no uncertainty
axis_start <- 0.030
displayed_reduction <- 1 - (two_versions$risk[2] - axis_start) / (two_versions$risk[1] - axis_start)
exaggeration <- displayed_reduction / (1 - rr)
cat("Bar of version 2 is", dar_percent(1 - displayed_reduction, 0), "of the bar of version 1;",
    "the displayed reduction (", dar_percent(displayed_reduction, 0), ") is", exaggeration,
    "times the relative reduction in the data (", dar_percent(1 - rr, 0), ")\n")
stopifnot(isTRUE(all.equal(displayed_reduction, 0.8)), isTRUE(all.equal(exaggeration, 4)))

p_misleading <- ggplot(two_versions, aes(version, risk)) +
  geom_col(fill = dar_colours[["blue"]], width = 0.6) +
  coord_cartesian(ylim = c(axis_start, 0.041), expand = FALSE) +
  scale_y_continuous(labels = function(x) dar_percent(x, 1), breaks = seq(0.030, 0.040, 0.002)) +
  labs(title = "Version 2: 20% fewer missed deteriorations", x = NULL, y = "Missed deteriorations",
       caption = paste0("Deliberately misleading display for teaching: truncated axis, relative headline,\n",
                        "no denominators, no interval. Synthetic data.")) +
  theme_dar()
show_figure(p_misleading, "w5-misleading.png")

## ---- fig-w5-honest ----
# Display 2: the same data as points with exact 95% intervals, axis from 0, absolute difference
p_honest <- ggplot(two_versions, aes(version, risk)) +
  geom_pointrange(aes(ymin = lower, ymax = upper), colour = dar_colours[["blue"]], size = 0.6) +
  geom_text(aes(label = paste0(missed, "/", dar_number(patients))), nudge_x = 0.12, hjust = 0) +
  scale_y_continuous(labels = function(x) dar_percent(x, 0), limits = c(0, 0.06),
                     breaks = seq(0, 0.06, 0.01)) +
  labs(title = sprintf("Version 2: %.1f percentage points fewer (95%% CI %.1f to %.1f)",
                       100 * rd, 100 * rd_ci[1], 100 * rd_ci[2]),
       subtitle = sprintf("One missed deterioration fewer per %d patients; the interval includes no difference",
                          round(nnt)),
       x = NULL, y = "Missed deteriorations (exact 95% CI)",
       caption = "Synthetic comparison, n = 1,500 patients per version.") +
  theme_dar()
show_figure(p_honest, "w5-honest.png")

## ---- w5-countercheck-baseline ----
# Counter-check: the same relative reduction of 20% at three baseline risks
baseline <- c(0.004, 0.04, 0.40)
countercheck <- data.frame(
  per_1000_version_1 = 1000 * baseline,
  per_1000_version_2 = 1000 * baseline * rr,
  fewer_per_1000     = 1000 * baseline * (1 - rr),
  patients_per_event_avoided = 1 / (baseline * (1 - rr))
)
print(countercheck, row.names = FALSE)
stopifnot(isTRUE(all.equal(countercheck$patients_per_event_avoided, c(1250, 125, 12.5))),
          isTRUE(all.equal(countercheck$fewer_per_1000, c(0.8, 8, 80))))

## ---- w5-save ----
studies <- data.frame(
  study                  = seq_len(n_studies),
  min_p                  = apply(p_independent, 1, min),
  outcomes_p_below_0_05  = rowSums(p_independent < 0.05),
  positive_no_correction = positive_uncorrected,
  positive_primary_only  = positive_primary,
  positive_bonferroni    = positive_bonferroni,
  positive_bh            = positive_bh,
  min_p_correlated       = apply(p_correlated, 1, min),
  positive_correlated    = positive_correlated
)
save_csv(studies, "w5-forking-paths-studies.csv")
save_csv(rules[, c("rule", "positive", "studies", "share", "findings_per_100", "participants_per_100")],
         "w5-reporting-rules.csv")
save_csv(two_versions[, c("version", "missed", "patients", "risk", "lower", "upper")],
         "w5-two-versions.csv")
