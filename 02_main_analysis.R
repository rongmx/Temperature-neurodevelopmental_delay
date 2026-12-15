# -----------------------------------------------------------------------------
# SCRIPT DESCRIPTION
# -----------------------------------------------------------------------------
# Main analyses of temperature and heatwave exposure in relation to suspected
# developmental delay (SDD).
#
# Input: model_dat, prepared by 01_data_preparation.R.
# Output: temperature exposure-response curves, percentile-specific odds ratios
# (ORs), and heatwave-specific ORs with 95% confidence intervals (CIs).
#
# The original models are retained:
#   1. Binomial GAMMs for temperature (kindergarten random intercept).
#   2. Binomial GLMMs and GLMs for heatwave days.
# Each exposure window and each heatwave definition is modeled separately.
# -----------------------------------------------------------------------------

# --- SCRIPT START ---
library(mgcv)
library(nlme)
library(splines)
library(lme4)

# Run from the project directory, after data preparation.
# source("01_data_preparation.R", encoding = "UTF-8")

if (!exists("model_dat")) {
  stop("Run 01_data_preparation.R before running this script.")
}

output_dir <- "results"
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

# Overall SDD and the five ASQ-3 domains for temperature analyses.
temperature_outcomes <- c("SDD", "CM_SDD", "GM_SDD", "FM_SDD",
                          "CG_SDD", "PS_SDD")

# Both methods appear in the original heatwave script.
# Set to FALSE to run only the mixed-effects heatwave models.
run_heatwave_glm <- TRUE

# --- 1. Model specification and data types -----------------------------------

# Covariates common to both temperature and heatwave models.
categorical_covariates <- c(
  "sex", "delivery_mode", "neonatal_ward", "drug", "breastfeeding",
  "birth_season", "maternal_gravidity", "mom_edu", "dad_edu",
  "mom_occupation", "marital_status", "family", "HouseholdIncome",
  "urban", "preg_complications"
)

continuous_covariates <- c("child_age", "BAZ", "birth_weight",
                           "pre_momage", "birth_week")

common_covariates <- c(
  "sex", "child_age", "BAZ", "birth_weight", "delivery_mode",
  "neonatal_ward", "drug", "breastfeeding", "birth_season", "pre_momage",
  "maternal_gravidity", "mom_edu", "dad_edu", "mom_occupation",
  "marital_status", "family", "HouseholdIncome", "urban",
  "birth_week", "preg_complications"
)

# Main exposure: average daily mean temperature.
# Humidity and PM2.5 correspond to the same exposure window.
temperature_spec <- data.frame(
  period = c("pregnancy", "age_0_3_years"),
  exposure = c("preg_avg_tem", "X0_3y_avg_tem"),
  humidity = c("preg_rhu", "X0_3y_rhu"),
  pm25 = c("PM25_preg", "PM25_0_3y"),
  stringsAsFactors = FALSE
)

# The 12 heatwave definitions follow the order in the original heatwave script.
# Heatwave exposure is the recorded number of heatwave days, not a binary
# indicator, a standardized exposure, or the number of heatwave events.
hw_percentile <- rep(c(90, 92.5, 95, 97.5), each = 3)
hw_duration <- rep(2:4, times = 4)
hw_definition <- paste0("HW-P", hw_percentile, "-d", hw_duration)

heatwave_spec <- data.frame(
  period = rep(c("pregnancy", "age_0_3_years"), each = 12),
  exposure = c(paste0("num_hw_preg_", 1:12),
               paste0("num_hw_birth_", 1:12)),
  definition = rep(hw_definition, times = 2),
  threshold_percentile = rep(hw_percentile, times = 2),
  minimum_duration_days = rep(hw_duration, times = 2),
  pm25 = rep(c("PM25_preg", "PM25_0_3y"), each = 12),
  stringsAsFactors = FALSE
)

# Check that the prepared dataset contains all required variables.
# "kindergarden" retains the spelling used in the original model scripts.
numeric_vars <- unique(c(
  continuous_covariates, temperature_spec$exposure,
  temperature_spec$humidity, temperature_spec$pm25,
  heatwave_spec$exposure
))

required_vars <- unique(c(
  temperature_outcomes, "SDD", categorical_covariates, numeric_vars,
  "kindergarden"
))

missing_vars <- setdiff(required_vars, names(model_dat))
if (length(missing_vars) > 0L) {
  stop("Missing variables in model_dat: ", paste(missing_vars, collapse = ", "))
}

# Use a separate analysis dataset to retain the descriptive labels in model_dat.
analysis_dat <- as.data.frame(model_dat[, required_vars, drop = FALSE])

# The preparation script labels overall SDD with levels c("SDD", "Normal").
# A binomial model with this factor order would model Normal as the event.
# Explicitly encode SDD = 1 and no SDD = 0 for all outcomes.
as_sdd01 <- function(x, variable) {
  x <- as.character(x)
  if (variable == "SDD") {
    x[x %in% "SDD"] <- "1"
    x[x %in% "Normal"] <- "0"
  }
  if (any(!is.na(x) & !x %in% c("0", "1"))) {
    stop(variable, " must be coded as 0/1 before modeling.")
  }
  as.integer(x == "1")
}

for (variable in unique(c(temperature_outcomes, "SDD"))) {
  analysis_dat[[variable]] <- as_sdd01(analysis_dat[[variable]], variable)
}

for (variable in c(categorical_covariates, "kindergarden")) {
  analysis_dat[[variable]] <- factor(analysis_dat[[variable]])
}

# Convert numeric variables without replacing factor values by level indices.
as_numeric_checked <- function(x, variable) {
  if (is.factor(x)) x <- as.character(x)
  y <- suppressWarnings(as.numeric(x))
  if (any(!is.na(x) & !is.finite(y))) {
    stop("Invalid numeric value in ", variable)
  }
  y
}

for (variable in numeric_vars) {
  analysis_dat[[variable]] <- as_numeric_checked(analysis_dat[[variable]],
                                                variable)
}

# Model-specific complete cases, keeping predictions and exposure values aligned.
# No additional cohort-level inclusion or exclusion criteria are applied here.
complete_model_data <- function(formula, outcome, random_intercept = FALSE) {
  variables <- all.vars(formula)
  if (random_intercept) variables <- unique(c(variables, "kindergarden"))
  d <- analysis_dat[, variables, drop = FALSE]
  d <- droplevels(d[complete.cases(d), , drop = FALSE])

  if (nrow(d) == 0L || length(unique(d[[outcome]])) < 2L) {
    stop("No usable data or only one outcome level: ", deparse(formula))
  }
  d
}

# --- 2. Temperature-exposure-response relationships --------------------------

# Original specification:
#   s(temperature, k = 3, fx = TRUE, bs = "cr")
#   ns(relative humidity, df = 3)
#   linear PM2.5 and the common covariates
#   kindergarten-level random intercept
#
# A point constraint (pc) is used in the second fit to set the reference
# temperature to the minimum-risk temperature identified in the first fit.

temperature_formula <- function(outcome, exposure, humidity, pm25,
                                reference = NULL) {
  pc_term <- if (is.null(reference)) "" else
    paste0(", pc = ", sprintf("%.17g", reference))

  smooth_term <- paste0("s(", exposure,
                        ", k = 3, fx = TRUE, bs = 'cr'", pc_term, ")")

  reformulate(
    c(smooth_term, paste0("ns(", humidity, ", df = 3)"),
      common_covariates, pm25),
    response = outcome
  )
}

# Predict the temperature smooth alone, holding all other variables constant.
# Extract the term by name, not by its position in the prediction matrix.
predict_temperature_term <- function(gam_fit, d, exposure, values) {
  newdata <- d[rep(1L, length(values)), , drop = FALSE]
  newdata[[exposure]] <- values
  term <- paste0("s(", exposure, ")")

  pred <- predict(gam_fit, newdata = newdata, type = "terms",
                  terms = term, se.fit = TRUE)

  data.frame(
    log_effect = as.numeric(pred$fit[, term]),
    se = as.numeric(pred$se.fit[, term])
  )
}

# Compute the log-odds contrast relative to the reference temperature.
# Using the prediction matrix also accounts for covariance between predictions.
# With the point constraint this targets the same contrast as the original
# reference-centered temperature smooth.
predict_relative_or <- function(gam_fit, d, exposure, values, reference) {
  newdata <- d[rep(1L, length(values) + 1L), , drop = FALSE]
  newdata[[exposure]] <- c(reference, values)

  X <- predict(gam_fit, newdata = newdata, type = "lpmatrix")
  contrast <- sweep(X[-1L, , drop = FALSE], 2L, X[1L, ], FUN = "-")

  log_or <- as.numeric(contrast %*% coef(gam_fit))
  variance <- rowSums((contrast %*% gam_fit$Vp) * contrast)
  se <- sqrt(pmax(variance, 0))

  data.frame(
    OR = exp(log_or),
    CI_lower = exp(log_or - 1.96 * se),
    CI_upper = exp(log_or + 1.96 * se)
  )
}

fit_temperature <- function(outcome, exposure, humidity, pm25, period) {

  # Step 1: Fit the original GAMM.
  formula <- temperature_formula(outcome, exposure, humidity, pm25)
  d <- complete_model_data(formula, outcome, random_intercept = TRUE)

  fit <- gamm(
    formula, data = d, family = binomial(link = "logit"),
    random = list(kindergarden = ~ 1), na.action = na.fail
  )

  # Step 2: Identify the minimum-risk temperature among observed values.
  # unique() preserves the order of first occurrence for ties.
  observed <- unique(d[[exposure]])
  centered <- predict_temperature_term(fit$gam, d, exposure, observed)
  min_temp <- observed[which.min(centered$log_effect)]

  # Percentiles are computed in the complete-case sample for this model.
  percentiles <- quantile(d[[exposure]], probs = c(0.05, 0.15, 0.85, 0.95),
                          names = FALSE, type = 7)
  percentile_labels <- c("P5", "P15", "P85", "P95")

  # Step 3: Refit with the minimum-risk temperature as the reference.
  ref_formula <- temperature_formula(outcome, exposure, humidity, pm25,
                                     reference = min_temp)

  ref_fit <- gamm(
    ref_formula, data = d, family = binomial(link = "logit"),
    random = list(kindergarden = ~ 1), na.action = na.fail
  )

  # Step 4: Estimate ORs and 95% CIs at the four exposure percentiles.
  percentile_or <- predict_relative_or(ref_fit$gam, d, exposure,
                                       percentiles, min_temp)

  percentile_results <- data.frame(
    outcome = outcome, period = period, exposure = exposure,
    percentile = percentile_labels, temperature = percentiles,
    reference_temperature = min_temp, percentile_or,
    n = nrow(d), n_cases = sum(d[[outcome]])
  )

  # Step 5: Estimate the exposure-response curve at observed temperatures.
  curve_or <- predict_relative_or(ref_fit$gam, d, exposure, observed, min_temp)

  curve <- data.frame(
    outcome = outcome, period = period, exposure = exposure,
    temperature = observed, reference_temperature = min_temp, curve_or,
    # Also retain the original exponentiated centered smooth for reproduction
    # of the original plots. This is not an OR relative to a fixed temperature.
    exp_centered_smooth = exp(centered$log_effect),
    centered_CI_lower = exp(centered$log_effect - 1.96 * centered$se),
    centered_CI_upper = exp(centered$log_effect + 1.96 * centered$se),
    n = nrow(d), n_cases = sum(d[[outcome]])
  )
  curve <- curve[order(curve$temperature), , drop = FALSE]

  temperature_summary <- data.frame(
    outcome = outcome, period = period, exposure = exposure,
    P5 = percentiles[1], P15 = percentiles[2],
    P85 = percentiles[3], P95 = percentiles[4],
    minimum_risk_temperature = min_temp,
    minimum_risk_percentile = 100 * mean(d[[exposure]] <= min_temp),
    n = nrow(d), n_cases = sum(d[[outcome]])
  )

  list(curve = curve, percentiles = percentile_results,
       summary = temperature_summary)
}

# Fit separate GAMMs for each outcome and each exposure window.
temperature_results <- list()

for (outcome in temperature_outcomes) {
  for (i in seq_len(nrow(temperature_spec))) {
    spec <- temperature_spec[i, ]
    key <- paste(outcome, spec$exposure, sep = "_")
    message("Temperature GAMM: ", key)

    temperature_results[[key]] <- fit_temperature(
      outcome = outcome, exposure = spec$exposure,
      humidity = spec$humidity, pm25 = spec$pm25, period = spec$period
    )
  }
}

temperature_curves <- do.call(rbind, lapply(temperature_results, `[[`, "curve"))
temperature_percentile_or <- do.call(
  rbind, lapply(temperature_results, `[[`, "percentiles")
)
temperature_summary <- do.call(rbind, lapply(temperature_results, `[[`, "summary"))

write.csv(temperature_curves,
          file.path(output_dir, "temperature_er_curves.csv"), row.names = FALSE)
write.csv(temperature_percentile_or,
          file.path(output_dir, "temperature_percentile_OR.csv"), row.names = FALSE)
write.csv(temperature_summary,
          file.path(output_dir, "temperature_summary.csv"), row.names = FALSE)

# Plot the minimum-risk-referenced exposure-response curves.
# Each outcome and exposure window is shown on a separate page.
plot_temperature_curves <- function(results, file) {
  pdf(file, width = 7, height = 5)
  on.exit(dev.off(), add = TRUE)

  for (result in results) {
    d <- result$curve
    plot(d$temperature, d$OR, type = "n",
         ylim = range(c(d$CI_lower, d$CI_upper, 1), finite = TRUE),
         xlab = "Temperature (degrees C)", ylab = "OR (95% CI)",
         main = paste(d$outcome[1], d$period[1], sep = " - "))

    polygon(c(d$temperature, rev(d$temperature)),
            c(d$CI_lower, rev(d$CI_upper)),
            col = adjustcolor("firebrick", alpha.f = 0.15), border = NA)
    abline(h = 1, lty = 2, col = "grey50")
    abline(v = d$reference_temperature[1], lty = 3, col = "grey50")
    lines(d$temperature, d$OR, col = "firebrick", lwd = 2)
  }
}

plot_temperature_curves(
  temperature_results, file.path(output_dir, "temperature_er_curves.pdf")
)

# --- 3. Heatwave exposure and overall SDD ------------------------------------

# The original heatwave models use a linear term for the number of heatwave
# days, the common covariates, and window-specific PM2.5.
# Relative humidity, mean temperature, Region and ac_count are not added,
# because they are not included in the original overall heatwave models.
# GLMM: kindergarten random intercept; GLM: no random intercept.

fit_heatwave <- function(exposure, pm25, period, definition,
                         threshold_percentile, minimum_duration_days,
                         method = c("GLMM", "GLM")) {
  method <- match.arg(method)

  terms <- c(exposure, common_covariates, pm25)
  if (method == "GLMM") terms <- c(terms, "(1 | kindergarden)")
  formula <- reformulate(terms, response = "SDD")
  d <- complete_model_data(formula, outcome = "SDD")

  if (method == "GLMM") {
    fit <- glmer(
      formula, data = d, family = binomial(link = "logit"),
      na.action = na.fail
    )
  } else {
    fit <- glm(
      formula, data = d, family = binomial(link = "logit"),
      na.action = na.fail
    )
  }

  # Extract the coefficient by exposure name.
  coefficients <- summary(fit)$coefficients
  if (!exposure %in% rownames(coefficients)) {
    stop("Exposure coefficient not estimable: ", exposure)
  }
  est <- coefficients[exposure, ]
  beta <- unname(est["Estimate"])
  se <- unname(est["Std. Error"])

  # OR per one additional recorded heatwave day; no exposure rescaling.
  data.frame(
    outcome = "SDD", period = period, exposure = exposure,
    definition = definition, threshold_percentile = threshold_percentile,
    minimum_duration_days = minimum_duration_days, method = method,
    beta = beta, SE = se, z = unname(est["z value"]),
    p_value = unname(est["Pr(>|z|)"]),
    OR = exp(beta),
    CI_lower = exp(beta - 1.96 * se),
    CI_upper = exp(beta + 1.96 * se),
    n = nrow(d), n_cases = sum(d$SDD),
    singular_fit = if (method == "GLMM") isSingular(fit) else NA
  )
}

# Fit each of the 12 heatwave definitions separately for each exposure window.
heatwave_methods <- if (run_heatwave_glm) c("GLMM", "GLM") else "GLMM"
heatwave_results <- list()

for (method in heatwave_methods) {
  for (i in seq_len(nrow(heatwave_spec))) {
    spec <- heatwave_spec[i, ]
    key <- paste(method, spec$exposure, sep = "_")
    message("Heatwave model: ", key)

    heatwave_results[[key]] <- fit_heatwave(
      exposure = spec$exposure, pm25 = spec$pm25, period = spec$period,
      definition = spec$definition,
      threshold_percentile = spec$threshold_percentile,
      minimum_duration_days = spec$minimum_duration_days,
      method = method
    )
  }
}

heatwave_or <- do.call(rbind, heatwave_results)

# Save results separately to avoid mixing GLMM and GLM estimates.
for (method in heatwave_methods) {
  write.csv(
    heatwave_or[heatwave_or$method == method, , drop = FALSE],
    file.path(output_dir, paste0("heatwave_OR_", method, ".csv")),
    row.names = FALSE
  )
}

# Record the R environment for reproducibility.
capture.output(sessionInfo(), file = file.path(output_dir, "sessionInfo.txt"))

# --- SCRIPT END ---
