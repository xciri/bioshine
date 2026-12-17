#This file will probably end up just being for Poisson type analyses.
#I'll make a folder called statistics/ that houses all the tests when more are added
#Until then this is the only file for stats -aidan

#poisson
fit_poisson_trend <- function(
    data,
    family = poisson(link = "log")
) {
  
  data <- data[order(data$date), ]
  
  data$t <- as.numeric(
    data$date - min(data$date)
  ) / 7
  
  glm(
    cases ~ t,
    family = family,
    data = data
  )
}


#Summaries

summarize_trend <- function(model) {
  
  coefficients <- summary(model)$coefficients
  
  beta <- coefficients["t", "Estimate"]
  se <- coefficients["t", "Std. Error"]
  p <- coefficients["t", 4]
  
  # Appropriate critical value for model family
  critical <- if (
    model$family$family == "quasipoisson"
  ) {
    qt(0.975, df.residual(model))
  } else {
    qnorm(0.975)
  }
  
  lower <- beta - critical * se
  upper <- beta + critical * se
  
  dispersion <- sum(
    residuals(model, type = "pearson")^2
  ) / df.residual(model)
  
  list(
    model_family = model$family$family,
    weekly_change = 100 * expm1(beta),
    lower_ci = 100 * expm1(lower),
    upper_ci = 100 * expm1(upper),
    p_value = p,
    dispersion = dispersion,
    significant = p < 0.05
  )
}


#interpretation
interpret_trend <- function(model) {
  
  stats <- summarize_trend(model)
  
  direction <- if (stats$weekly_change > 0) {
    "increasing"
  } else if (stats$weekly_change < 0) {
    "decreasing"
  } else {
    "flat"
  }
  
  sprintf(
    paste(
      "The fitted model estimates an %s trend",
      "with a weekly change of %+.2f%%",
      "(95%% CI: %.2f%% to %.2f%%; p = %s).",
      "Pearson dispersion is %.2f."
    ),
    direction,
    stats$weekly_change,
    stats$lower_ci,
    stats$upper_ci,
    format.pval(stats$p_value, digits = 3,
                eps = 0),
    stats$dispersion
  )
}

#model diagnostics
diagnose_trend <- function(model, lag = 8) {
  
  res <- residuals(
    model,
    type = "pearson"
  )
  
  dispersion <- sum(res^2) /
    df.residual(model)
  
  lb <- Box.test(
    res,
    lag = lag,
    type = "Ljung-Box"
  )
  
  list(
    observations = nobs(model),
    dispersion = dispersion,
    overdispersion = dispersion > 1.5,
    autocorrelation_statistic =
      unname(lb$statistic),
    autocorrelation_p = lb$p.value,
    autocorrelation_detected =
      lb$p.value < 0.05,
    lag = lag
  )
}

#outlier detection
detect_anomalies <- function(model,
                             threshold = 2) {
  
  phi <- summary(model)$dispersion
  
  observed <- model.response(
    model.frame(model)
  )
  
  expected <- fitted(model)
  
  residual <- (observed - expected) /
    sqrt(phi * expected)
  
  data.frame(
    week = model.frame(model)$t + 1,
    observed = observed,
    expected = expected,
    residual = residual,
    anomaly = abs(residual) > threshold
  )
}
