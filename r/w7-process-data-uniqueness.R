# Lab W7 · Process data, shortcuts and uniqueness
# Data, Algorithms, Responsibility · Course, workshop W7 (teaching units 25-28)
# All data are synthetic. Ordering rules, effect sizes and the population structure are teaching
# assumptions; no number describes a real hospital, a real laboratory or a real register.
# Run in a fresh session from the repository root:  Rscript r/w7-process-data-uniqueness.R
# Stand-alone runs write figures and tables to ./output (or to the folder in DAR_OUTPUT).

## ---- w7-setup ----
# Locate the folder with style.R and course.R, whatever the working directory
script_dir <- local({
  arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  here <- if (length(arg) == 1) dirname(gsub("~+~", " ", sub("^--file=", "", arg), fixed = TRUE)) else "."
  candidates <- c(here, "r", ".", "../r")
  candidates[file.exists(file.path(candidates, "style.R"))][1]
})
source(file.path(script_dir, "style.R"))
source(file.path(script_dir, "course.R"))

## ---- w7-packages ----
library(ggplot2)

## ---- w7-measurements ----
# Part A (unit 26): 500 synthetic emergency patients. A latent severity drives both the lactate level
# and the clinician's suspicion; suspicion decides how often lactate is measured (assumption).
set.seed(20261116)
n_pat <- 500
severity <- rnorm(n_pat)                                    # never recorded; known only in the simulation
patients <- data.frame(id = sprintf("P%03d", seq_len(n_pat)))
patients$age <- round(runif(n_pat, 18, 92))
patients$heart_rate <- round(88 + 9 * severity + rnorm(n_pat, 0, 9))
patients$suspicion <- severity + rnorm(n_pat, 0, 0.4)      # what the clinician perceives at the bedside
patients$lactate_level <- 1.3 * exp(0.55 * severity)        # person's own mean lactate, mmol/L
patients$n_measurements <- 1 + rpois(n_pat, exp(-0.2 + 0.75 * patients$suspicion))   # first 24 hours

# One row per measurement: the person's level with day-to-day variation of the assay and the patient
measurements <- data.frame(id = rep(patients$id, patients$n_measurements))
measurements$lactate <- round(rep(patients$lactate_level, patients$n_measurements) *
                                exp(rnorm(nrow(measurements), 0, 0.15)), 1)
measurements$number <- ave(seq_len(nrow(measurements)), measurements$id, FUN = seq_along)

# Two summaries of "the typical lactate" in the same data
person_means <- tapply(measurements$lactate, measurements$id, mean)
level_summary <- data.frame(
  level = c("Measurement level", "Person level"),
  units = c(nrow(measurements), length(person_means)),
  mean_lactate = c(mean(measurements$lactate), mean(person_means)),
  sd = c(sd(measurements$lactate), sd(person_means))
)
level_summary$ci_low  <- level_summary$mean_lactate - 1.96 * level_summary$sd / sqrt(level_summary$units)
level_summary$ci_high <- level_summary$mean_lactate + 1.96 * level_summary$sd / sqrt(level_summary$units)
print(level_summary, digits = 3, row.names = FALSE)

# Who contributes the measurements? Persons grouped by their own mean lactate
patients$person_mean <- as.numeric(person_means[patients$id])
patients$band <- cut(patients$person_mean, c(0, 2, 4, Inf), right = FALSE,
                     labels = c("below 2 mmol/L", "2 to below 4 mmol/L", "4 mmol/L or more"))
band_table <- data.frame(
  band = levels(patients$band),
  persons = as.vector(table(patients$band)),
  measurements = as.vector(tapply(patients$n_measurements, patients$band, sum, default = 0))
)
band_table$share_persons <- band_table$persons / sum(band_table$persons)
band_table$share_measurements <- band_table$measurements / sum(band_table$measurements)
print(band_table, digits = 3, row.names = FALSE)

mean_meas <- level_summary$mean_lactate[1]
mean_person <- level_summary$mean_lactate[2]
stopifnot(
  nrow(patients) == 500,
  mean_meas > mean_person,                                       # sicker patients are counted more often
  band_table$share_measurements[3] > band_table$share_persons[3],
  diff(level_summary$ci_high - level_summary$ci_low) > 0          # the person-level interval is wider
)

## ---- fig-w7-measurements ----
band_long <- data.frame(
  band = factor(rep(band_table$band, 2), levels = band_table$band),
  basis = factor(rep(c("Share of patients", "Share of measurements"), each = 3),
                 levels = c("Share of patients", "Share of measurements")),
  share = c(band_table$share_persons, band_table$share_measurements)
)
p_meas <- ggplot(band_long, aes(x = band, y = share, fill = basis)) +
  geom_col(position = position_dodge(width = 0.75), width = 0.7) +
  geom_text(aes(label = dar_percent(share, 0)), position = position_dodge(width = 0.75),
            vjust = -0.4, size = 3.6) +
  scale_fill_manual(values = unname(dar_colours[c("grey", "blue")])) +
  scale_y_continuous(labels = function(x) dar_percent(x, 0), limits = c(0, 0.85)) +
  labs(x = "Patient's own mean lactate", y = NULL, fill = NULL,
       caption = sprintf("Synthetic data; n = %d patients with %s lactate measurements in the first 24 hours.",
                         nrow(patients), dar_number(nrow(measurements)))) +
  theme_dar()
show_figure(p_meas, "w7-measurements.png")

## ---- w7-order-shortcut ----
# Part B (unit 26): deterioration within 48 hours. Whether lactate is ordered within 2 hours of arrival
# depends on the clinician's suspicion (assumption). Because the data are synthetic, the first lactate
# value is known for every patient, also for those whose sample was taken later.
patients$ordered_2h <- rbinom(n_pat, 1, plogis(-1.5 + 5.0 * patients$suspicion))
patients$deterioration <- rbinom(n_pat, 1, plogis(-2.5 + 2.5 * severity))
first <- measurements[measurements$number == 1, ]
patients$lactate_first <- first$lactate[match(patients$id, first$id)]

m_order <- glm(deterioration ~ ordered_2h, family = binomial, data = patients)
m_value <- glm(deterioration ~ log(lactate_first), family = binomial, data = patients)
patients$risk_order <- predict(m_order, type = "response")
patients$risk_value <- predict(m_value, type = "response")
auc_order <- auc_rank(patients$risk_order, patients$deterioration)
auc_value <- auc_rank(patients$risk_value, patients$deterioration)

shortcut_table <- data.frame(
  model = c("Order only (lactate ordered within 2 h)", "Value only (first lactate, log)"),
  patients = n_pat, deteriorations = sum(patients$deterioration),
  auc = c(auc_order, auc_value)
)
print(shortcut_table, digits = 3, row.names = FALSE)
print(table(ordered_2h = patients$ordered_2h, deterioration = patients$deterioration))

# The patients a warning model is needed for: deterioration without an early order
missed_by_clinician <- patients[patients$deterioration == 1 & patients$ordered_2h == 0, ]
n_unsuspected <- nrow(missed_by_clinician)
n_unsuspected_high_lactate <- sum(missed_by_clinician$lactate_first >= 2)
cat("Deteriorations without an early order:", n_unsuspected, "of", sum(patients$deterioration),
    "\nRisk given to all of them by the order-only model:", dar_percent(unique(missed_by_clinician$risk_order)),
    "\nOf them with a first lactate of 2 mmol/L or more:", n_unsuspected_high_lactate, "\n")
stopifnot(
  auc_order > 0.7,                       # the order flag alone ranks patients well
  length(unique(missed_by_clinician$risk_order)) == 1,
  n_unsuspected > 0
)

## ---- w7-order-countercheck ----
# Counter-check: a new protocol orders lactate for every patient at arrival. The flag no longer varies.
after_protocol <- patients
after_protocol$ordered_2h <- 1
risk_after <- predict(m_order, newdata = after_protocol, type = "response")
auc_order_after <- auc_rank(risk_after, after_protocol$deterioration)
cat("AUC of the order-only model after the protocol change:", sprintf("%.3f", auc_order_after),
    "\nAUC of the value model (unchanged data):", sprintf("%.3f", auc_value), "\n")
stopifnot(isTRUE(all.equal(auc_order_after, 0.5)))

## ---- w7-population ----
# Part C (unit 27): a register of 10,000 synthetic admissions in one year
set.seed(20261117)
n_pop <- 10000
area_codes <- sprintf("%03d", 100:399)                           # 300 synthetic three-digit postcode areas
area_weights <- rgamma(300, shape = 1.5)                         # areas of very different size (assumption)
population <- data.frame(id = sprintf("R%05d", seq_len(n_pop)))
population$age <- round(18 + 82 * rbeta(n_pop, 2.6, 2.4))
population$birth_year <- 2026 - population$age
population$sex <- sample(c("female", "male"), n_pop, replace = TRUE)
population$postcode_area <- sample(area_codes, n_pop, replace = TRUE, prob = area_weights)
population$admission_date <- as.Date("2026-01-01") + sample(0:364, n_pop, replace = TRUE)
head(population[, c("birth_year", "sex", "postcode_area", "admission_date")], 4)

## ---- w7-uniqueness ----
# Size of the equivalence class of each record: how many records share its combination of values
class_size <- function(d, vars) {
  key <- do.call(paste, c(d[vars], sep = "|"))
  as.vector(table(key)[key])
}
qi_sets <- list(
  "Birth year + sex" = c("birth_year", "sex"),
  "+ postcode area" = c("birth_year", "sex", "postcode_area"),
  "+ admission date" = c("birth_year", "sex", "postcode_area", "admission_date")
)
oldest <- population$age >= 95                                   # the rare group of this register
uniqueness <- do.call(rbind, lapply(names(qi_sets), function(s) {
  k <- class_size(population, qi_sets[[s]])
  data.frame(quasi_identifiers = s, unique_all = sum(k == 1), share_unique_all = mean(k == 1),
             share_k_below_5 = mean(k < 5),
             unique_oldest = sum(k[oldest] == 1), n_oldest = sum(oldest),
             share_unique_oldest = mean(k[oldest] == 1))
}))
print(uniqueness, digits = 3, row.names = FALSE)
stopifnot(
  all(diff(uniqueness$share_unique_all) > 0),                    # every added feature makes more people unique
  uniqueness$share_unique_oldest[1] > uniqueness$share_unique_all[1]
)

## ---- fig-w7-uniqueness ----
uniq_long <- data.frame(
  set = factor(rep(uniqueness$quasi_identifiers, 2), levels = uniqueness$quasi_identifiers),
  group = factor(rep(c("All 10,000 admissions", sprintf("Aged 95 or older (n = %d)", sum(oldest))), each = 3),
                 levels = c("All 10,000 admissions", sprintf("Aged 95 or older (n = %d)", sum(oldest)))),
  share = c(uniqueness$share_unique_all, uniqueness$share_unique_oldest)
)
p_uniq <- ggplot(uniq_long, aes(x = set, y = share, fill = group)) +
  geom_col(position = position_dodge(width = 0.75), width = 0.7) +
  geom_text(aes(label = ifelse(share < 0.01, dar_percent(share, 2), dar_percent(share, 1))),
            position = position_dodge(width = 0.75), vjust = -0.4, size = 3.4) +
  scale_fill_manual(values = unname(dar_colours[c("blue", "orange")])) +
  scale_y_continuous(labels = function(x) dar_percent(x, 0), limits = c(0, 1.08), breaks = seq(0, 1, 0.25)) +
  labs(x = "Quasi-identifiers in the released table", y = "Share of records that are unique", fill = NULL,
       caption = "Synthetic register; n = 10,000 admissions, 300 postcode areas, one calendar year.") +
  theme_dar()
show_figure(p_uniq, "w7-uniqueness.png")

## ---- w7-protection ----
# Two protection steps: top-code the birth year of everyone aged 90 or older, then coarsen the rest
protected <- population
protected$birth_year_top <- ifelse(protected$age >= 90, "1936 or earlier", as.character(protected$birth_year))
protected$birth_5y <- ifelse(protected$age >= 90, "1936 or earlier",
                             as.character(5 * floor(protected$birth_year / 5)))
protected$postcode_2 <- substr(protected$postcode_area, 1, 2)
protected$admission_month <- format(protected$admission_date, "%Y-%m")
protection_steps <- list(
  "As released: birth year, sex, postcode" = c("birth_year", "sex", "postcode_area"),
  "Birth year top-coded at 90+" = c("birth_year_top", "sex", "postcode_area"),
  "5-year band (90+), sex, 2-digit postcode" = c("birth_5y", "sex", "postcode_2"),
  "Same + admission month" = c("birth_5y", "sex", "postcode_2", "admission_month")
)
protection <- do.call(rbind, lapply(names(protection_steps), function(s) {
  k <- class_size(protected, protection_steps[[s]])
  data.frame(release = s, share_unique_all = mean(k == 1), share_k_below_5 = mean(k < 5),
             unique_oldest = sum(k[oldest] == 1), n_oldest = sum(oldest),
             smallest_class = min(k))
}))
print(protection, digits = 3, row.names = FALSE)
stopifnot(
  protection$unique_oldest[2] < protection$unique_oldest[1],    # top-coding protects the rare group
  protection$share_unique_all[3] < protection$share_unique_all[1],
  protection$share_unique_all[4] > protection$share_unique_all[3]
)

## ---- w7-synthetic-copy ----
# Part D (station, unit 28): two synthetic copies of a small table of real records.
# "Real" records: 400 patients from Part A; 100 further patients are held out as a reference for how
# close a genuinely new person usually is to the released records.
set.seed(20261116 + 4)
vars <- c("age", "heart_rate", "log_lactate")
patients$log_lactate <- log(patients$lactate_first)
source_ids <- sample(patients$id, 400)
real <- patients[patients$id %in% source_ids, c(vars, "deterioration")]
holdout <- patients[!patients$id %in% source_ids, c(vars, "deterioration")]
centre <- colMeans(real[vars])
spread <- apply(real[vars], 2, sd)

# Copy 1: every column drawn independently from its own distribution (marginals only)
copy_marginal <- as.data.frame(lapply(real, function(x) sample(x, nrow(real), replace = TRUE)))

# Copy 2: a joint model within each outcome group: draw a real record of the group and add small
# Gaussian noise (a kernel density estimate with bandwidth h standard deviations)
joint_copy <- function(d, h) {
  out <- do.call(rbind, lapply(split(d, d$deterioration), function(g) {
    pick <- g[sample(nrow(g), nrow(g), replace = TRUE), ]
    for (v in vars) pick[[v]] <- pick[[v]] + rnorm(nrow(pick), 0, h * spread[[v]])
    pick
  }))
  rownames(out) <- NULL
  out
}
copy_joint <- joint_copy(real, h = 0.1)

# Distance to the closest real record, in standard deviations of the real table
dcr <- function(d) {
  z_real <- scale(real[vars], centre, spread)
  z_new <- scale(d[vars], centre, spread)
  apply(z_new, 1, function(r) sqrt(min(colSums((t(z_real) - r)^2))))
}
utility_risk <- function(d, label) {
  data.frame(table = label, records = nrow(d),
             cor_hr_lactate = cor(d$heart_rate, d$log_lactate),
             auc_lactate = auc_rank(d$log_lactate, d$deterioration),
             median_dcr = if (label == "Real records (source)") 0 else median(dcr(d)),
             share_dcr_below_0.1 = if (label == "Real records (source)") 1 else mean(dcr(d) < 0.1))
}
synthetic_table <- rbind(
  utility_risk(real, "Real records (source)"),
  utility_risk(holdout, "Held-out real patients"),
  utility_risk(copy_marginal, "Copy 1: independent marginals"),
  utility_risk(copy_joint, "Copy 2: joint per group, h = 0.1")
)
print(synthetic_table, digits = 3, row.names = FALSE)
stopifnot(
  abs(synthetic_table$cor_hr_lactate[3]) < 0.15,                                     # correlation lost
  abs(synthetic_table$cor_hr_lactate[4] - synthetic_table$cor_hr_lactate[1]) < 0.1,  # correlation kept
  synthetic_table$auc_lactate[3] < synthetic_table$auc_lactate[1] - 0.2,           # link to the outcome lost
  synthetic_table$median_dcr[4] < synthetic_table$median_dcr[2],    # closer to real people than a new person
  synthetic_table$median_dcr[3] > synthetic_table$median_dcr[4]
)

## ---- w7-synthetic-countercheck ----
# Counter-check: a wider bandwidth (h = 0.5) for the joint model
copy_joint_wide <- joint_copy(real, h = 0.5)
wide <- utility_risk(copy_joint_wide, "Copy 2b: joint per group, h = 0.5")
print(wide, digits = 3, row.names = FALSE)
stopifnot(wide$median_dcr > synthetic_table$median_dcr[4])
synthetic_table <- rbind(synthetic_table, wide)

## ---- w7-save ----
save_csv(measurements[, c("id", "number", "lactate")], "w7-lactate-measurements.csv")
save_csv(patients[, c("id", "age", "heart_rate", "n_measurements", "person_mean", "ordered_2h",
                      "lactate_first", "deterioration")], "w7-patients.csv")
save_csv(population[, c("id", "birth_year", "sex", "postcode_area", "admission_date")], "w7-register.csv")
save_csv(uniqueness, "w7-uniqueness.csv")
save_csv(synthetic_table, "w7-synthetic-copies.csv")
