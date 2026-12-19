# Lab W4 · How much resolution does the question need?
# Data, Algorithms, Responsibility · Course, workshop W4 (teaching units 14 and 16)
# All data are synthetic. The catchment area, the privacy parameters and the release rules are
# teaching assumptions; no number describes a real hospital, a real register or a real release.
# Run in a fresh session from the repository root:  Rscript r/w4-anonymity-release.R
# Stand-alone runs write figures and tables to ./output (or to the folder in DAR_OUTPUT).

## ---- w4-setup ----
# Locate the folder with style.R and course.R, whatever the working directory
script_dir <- local({
  arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  here <- if (length(arg) == 1) dirname(gsub("~+~", " ", sub("^--file=", "", arg), fixed = TRUE)) else "."
  candidates <- c(here, "r", ".", "../r")
  candidates[file.exists(file.path(candidates, "style.R"))][1]
})
source(file.path(script_dir, "style.R"))
source(file.path(script_dir, "course.R"))

## ---- w4-packages ----
library(ggplot2)

## ---- w4-records ----
# Part A (unit 14): 1,000 synthetic laboratory records from one year of admissions
set.seed(20261114)
n <- 1000
records <- data.frame(id = sprintf("L%04d", seq_len(n)))
records$age <- round(pmin(99, pmax(20, rnorm(n, 61, 18))))                       # years
records$sex <- factor(sample(c("female", "male"), n, replace = TRUE))
# Two-digit postcode region (synthetic). Most patients live in the hospital's home regions 86-89,
# some in the neighbouring regions 80-85 and a few elsewhere (assumption)
home_regions <- c("86", "87", "88", "89")
neighbour_regions <- c("80", "81", "82", "83", "84", "85")
other_regions <- sprintf("%02d", setdiff(0:99, 80:89))
u <- runif(n)
records$postcode2 <- ifelse(u < 0.78, sample(home_regions, n, replace = TRUE, prob = c(0.20, 0.30, 0.35, 0.15)),
                     ifelse(u < 0.94, sample(neighbour_regions, n, replace = TRUE),
                            sample(other_regions, n, replace = TRUE)))
records$residence <- factor(ifelse(records$postcode2 %in% home_regions, "home regions",
                            ifelse(records$postcode2 %in% neighbour_regions, "neighbouring regions", "elsewhere")),
                            levels = c("home regions", "neighbouring regions", "elsewhere"))
records$admission <- as.Date("2025-01-01") + sample(0:364, n, replace = TRUE)
# Three laboratory values: the sensitive content of the table, not quasi-identifiers
records$haemoglobin <- round(rnorm(n, ifelse(records$sex == "female", 12.9, 14.2) - 0.02 * (records$age - 60), 1.5), 1)  # g/dL
records$creatinine  <- round(exp(rnorm(n, log(0.85) + 0.006 * (records$age - 60), 0.30)), 2)                            # mg/dL
records$crp         <- round(exp(rnorm(n, log(6), 1.2)), 1)                                                            # mg/L
records$anaemia <- as.integer(records$haemoglobin < 12.0)   # teaching threshold, the same for everyone
head(records[, c("id", "age", "sex", "postcode2", "admission", "haemoglobin", "creatinine", "crp")], 4)
table(records$residence)
stopifnot(nrow(records) == 1000, length(unique(records$id)) == 1000)

## ---- w4-ladder ----
# Generalisation ladder over the quasi-identifiers age, sex, postcode region and admission date.
# k = size of the smallest equivalence class (records sharing all quasi-identifier values).
age_band <- function(age, width) {
  lower <- floor(age / width) * width
  paste0(lower, "-", lower + width - 1)
}
records$age5 <- age_band(records$age, 5)
records$age10 <- age_band(records$age, 10)
records$postcode1 <- substr(records$postcode2, 1, 1)
records$month <- format(records$admission, "%Y-%m")
records$quarter <- paste0(format(records$admission, "%Y"), "-", quarters(records$admission))

class_size <- function(d, qi) {
  key <- do.call(paste, c(d[qi], sep = " | "))
  as.integer(table(key)[key])
}
ladder_steps <- list(
  list(step = "0 raw",               age = "age",   postcode = "postcode2", date = "admission"),
  list(step = "1 date to month",     age = "age",   postcode = "postcode2", date = "month"),
  list(step = "2 age to 5 years",    age = "age5",  postcode = "postcode2", date = "month"),
  list(step = "3 age to 10 years",   age = "age10", postcode = "postcode2", date = "month"),
  list(step = "4 region to 1 digit", age = "age10", postcode = "postcode1", date = "month"),
  list(step = "5 date to quarter",   age = "age10", postcode = "postcode1", date = "quarter")
)
resolution <- c(age = "1 year", age5 = "5 years", age10 = "10 years", postcode2 = "2 digits",
                postcode1 = "1 digit", admission = "day", month = "month", quarter = "quarter")
ladder <- do.call(rbind, lapply(ladder_steps, function(s) {
  size <- class_size(records, c(s$age, "sex", s$postcode, s$date))
  data.frame(step = s$step, age = resolution[[s$age]], region = resolution[[s$postcode]],
             date = resolution[[s$date]], records = n,
             classes = length(unique(do.call(paste, records[c(s$age, "sex", s$postcode, s$date)]))),
             k = min(size), unique = mean(size == 1), below_5 = mean(size < 5))
}))
# Step 6: generalisation alone leaves small classes, so the records still in classes below 5 are
# suppressed (removed from the release)
final_qi <- c("age10", "sex", "postcode1", "quarter")
records$final_class_size <- class_size(records, final_qi)
records$suppressed <- as.integer(records$final_class_size < 5)
released <- records[records$suppressed == 0, ]
size_released <- class_size(released, final_qi)
ladder <- rbind(ladder, data.frame(
  step = "6 suppress below 5", age = "10 years", region = "1 digit", date = "quarter",
  records = nrow(released), classes = length(unique(do.call(paste, released[final_qi]))),
  k = min(size_released), unique = mean(size_released == 1), below_5 = mean(size_released < 5)))
print(transform(ladder, unique = dar_percent(unique), below_5 = dar_percent(below_5)), row.names = FALSE)

stopifnot(
  all(diff(ladder$k) >= 0),                          # k never decreases along the ladder
  ladder$k[nrow(ladder)] >= 5,                       # final release is 5-anonymous
  all(diff(ladder$unique) <= 0),                     # the share of unique records never rises
  identical(ladder$k, c(1L, 1L, 1L, 1L, 1L, 1L, 5L)),
  identical(dar_percent(ladder$unique), c("99.6%", "89.1%", "60.2%", "43.0%", "7.6%", "5.4%", "0.0%")),
  sum(records$suppressed) == 72
)

## ---- w4-suppressed ----
# Who pays for the release? Suppressed records by place of residence and by age band
suppressed_by_residence <- do.call(rbind, lapply(split(records, records$residence), function(d) {
  data.frame(residence = d$residence[1], records = nrow(d),
             suppressed = format_prop(sum(d$suppressed), nrow(d)))
}))
print(suppressed_by_residence, row.names = FALSE)
suppressed_by_age <- as.data.frame.matrix(table(records$age10, factor(records$suppressed, 0:1,
                                                                      c("released", "suppressed"))))
print(suppressed_by_age)
share_suppressed <- tapply(records$suppressed, records$residence, mean)
stopifnot(share_suppressed[["elsewhere"]] > 10 * share_suppressed[["home regions"]])

## ---- w4-homogeneity ----
# k-anonymity protects against picking out one record, not against learning an attribute:
# in how many released classes do all members share the same anaemia status?
released$final_class <- do.call(paste, c(released[final_qi], sep = " | "))
class_anaemia <- tapply(released$anaemia, released$final_class, mean)
homogeneity <- c(classes = length(class_anaemia), all_without_anaemia = sum(class_anaemia == 0),
                 all_with_anaemia = sum(class_anaemia == 1))
print(homogeneity)
stopifnot(homogeneity[["classes"]] == ladder$classes[nrow(ladder)])

## ---- fig-w4-ladder ----
ladder_long <- rbind(
  data.frame(step = ladder$step, measure = "Records unique (class size 1)", value = ladder$unique),
  data.frame(step = ladder$step, measure = "Records in classes below 5", value = ladder$below_5))
ladder_long$step <- factor(ladder_long$step, levels = ladder$step)
axis_labels <- c("0\nraw", "1\ndate to\nmonth", "2\nage to\n5 years", "3\nage to\n10 years",
                 "4\nregion to\n1 digit", "5\ndate to\nquarter", "6\nsuppress\nbelow 5")
p_ladder <- ggplot(ladder_long, aes(step, value, colour = measure, shape = measure, group = measure)) +
  geom_line(aes(linetype = measure)) +
  geom_point(size = 2.6) +
  scale_colour_manual(values = unname(dar_colours[c("blue", "orange")])) +
  scale_shape_manual(values = dar_shapes[1:2]) +
  scale_linetype_manual(values = dar_linetypes[1:2]) +
  scale_x_discrete(labels = axis_labels) +
  scale_y_continuous(labels = function(x) dar_percent(x, 0), limits = c(0, 1)) +
  labs(x = NULL, y = "Share of records", colour = NULL, shape = NULL, linetype = NULL,
       caption = "Synthetic laboratory table, n = 1,000 records; catchment area is a teaching assumption.") +
  theme_dar()
show_figure(p_ladder, "w4-generalisation-ladder.png", width = 8)

## ---- w4-laplace ----
# Part B (unit 16): releasing counts with the Laplace mechanism. A count changes by at most 1 when
# one person is added or removed (sensitivity 1); the noise scale is sensitivity / epsilon.
set.seed(20261141)
draws <- 10000
rlaplace <- function(m, scale) scale * (rexp(m) - rexp(m))    # difference of two exponentials
release_grid <- expand.grid(group_size = c(1000, 20), epsilon = c(1, 0.5))
relative_errors <- lapply(seq_len(nrow(release_grid)), function(i) {
  rlaplace(draws, 1 / release_grid$epsilon[i]) / release_grid$group_size[i]
})
release <- do.call(rbind, lapply(seq_len(nrow(release_grid)), function(i) {
  abs_rel <- abs(relative_errors[[i]])
  data.frame(epsilon = release_grid$epsilon[i], group_size = release_grid$group_size[i],
             scale = 1 / release_grid$epsilon[i],
             median_abs_error = median(abs_rel) * release_grid$group_size[i],
             median_rel_error = median(abs_rel), p90_rel_error = unname(quantile(abs_rel, 0.9)),
             off_by_10pct = mean(abs_rel > 0.10))
}))
print(data.frame(epsilon = release$epsilon, count = release$group_size, scale = release$scale,
                 median_abs = round(release$median_abs_error, 2),
                 median_rel = dar_percent(release$median_rel_error, 2),
                 p90_rel = dar_percent(release$p90_rel_error, 2),
                 off_by_10pct = dar_percent(release$off_by_10pct)), row.names = FALSE)

ratio <- with(release, median_rel_error[group_size == 20] / median_rel_error[group_size == 1000])
stopifnot(
  all(ratio > 10),                                                   # small group error > 10 x large group error
  all(abs(release$median_abs_error / (release$scale * log(2)) - 1) < 0.05),  # theory: median |noise| = scale x ln 2
  all(release$off_by_10pct[release$group_size == 1000] == 0),
  identical(dar_percent(release$median_rel_error, 2), c("0.07%", "3.44%", "0.14%", "6.93%"))
)

## ---- w4-small-cells ----
# A small cell: a true count of 3 released with noise. How often does the release show 0 or less,
# and how often is it within plus or minus 1 of the truth?
small_cell <- do.call(rbind, lapply(c(1, 0.5), function(eps) {
  noisy <- 3 + rlaplace(draws, 1 / eps)
  data.frame(epsilon = eps, at_or_below_zero = mean(noisy <= 0), within_1 = mean(abs(noisy - 3) <= 1))
}))
print(transform(small_cell, at_or_below_zero = dar_percent(at_or_below_zero), within_1 = dar_percent(within_1)),
      row.names = FALSE)
stopifnot(small_cell$at_or_below_zero[2] > small_cell$at_or_below_zero[1],
          identical(dar_percent(small_cell$at_or_below_zero), c("2.5%", "11.0%")))

## ---- fig-w4-noise ----
release$group <- factor(paste(dar_number(release$group_size), "people"), levels = c("1,000 people", "20 people"))
release$epsilon_label <- factor(paste("epsilon =", release$epsilon), levels = c("epsilon = 1", "epsilon = 0.5"))
p_noise <- ggplot(release, aes(group, median_rel_error, colour = epsilon_label, shape = epsilon_label)) +
  geom_pointrange(aes(ymin = median_rel_error, ymax = p90_rel_error), position = position_dodge(width = 0.4)) +
  scale_colour_manual(values = unname(dar_colours[c("blue", "orange")])) +
  scale_shape_manual(values = dar_shapes[1:2]) +
  scale_y_log10(labels = function(x) ifelse(x < 0.01, dar_percent(x, 2), dar_percent(x, 0)),
                breaks = c(0.0005, 0.001, 0.005, 0.01, 0.05, 0.1, 0.2)) +
  labs(x = "True count released", y = "Absolute relative error (log scale)", colour = NULL, shape = NULL,
       caption = paste0("Laplace mechanism, sensitivity 1, 10,000 draws per point; point = median, line up to\n",
                        "the 90th percentile of the absolute relative error. Epsilon values are assumptions.")) +
  theme_dar()
show_figure(p_noise, "w4-laplace-relative-error.png")

## ---- w4-differencing ----
# Counter-check: two monthly releases differ by one new patient. With exact counts the difference
# reveals whether that patient has the attribute. With noise (epsilon = 1 per release), an attacker
# guesses "has it" when the released difference exceeds 0.5.
attacker <- function(scale) {
  has_it <- rbinom(draws, 1, 0.5)
  before <- 7 + rlaplace(draws, scale)
  after <- 7 + has_it + rlaplace(draws, scale)
  mean(((after - before) > 0.5) == has_it)
}
differencing <- data.frame(release = c("exact counts", "noisy counts, epsilon = 1 each"),
                           attacker_correct = c(1, attacker(1)))
print(transform(differencing, attacker_correct = dar_percent(attacker_correct)), row.names = FALSE)
stopifnot(differencing$attacker_correct[2] < 0.75, differencing$attacker_correct[2] > 0.5,
          identical(dar_percent(differencing$attacker_correct[2]), "61.6%"))

## ---- w4-save ----
save_csv(records[, c("id", "age", "sex", "postcode2", "admission", "haemoglobin", "creatinine", "crp",
                     "age10", "postcode1", "quarter", "final_class_size", "suppressed")],
         "w4-laboratory-records.csv")
save_csv(ladder, "w4-generalisation-ladder.csv")
save_csv(release, "w4-laplace-release.csv")
