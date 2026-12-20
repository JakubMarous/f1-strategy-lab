pilot_pace <- function(laps) {
  data <- subset(laps, pace_sample)
  stint_id <- interaction(data$driver, data$stint, drop = TRUE)
  base <- lap_duration ~ driver + compound + lap_number
  age <- update(base, . ~ . + compound:tyre_age_end)
  fit <- lm(age, data)
  # Hold out an entire stint. Other stints of that driver remain available.
  results <- lapply(levels(stint_id), function(id) {
    test <- stint_id == id
    train <- data[!test, ]
    observed <- data$lap_duration[test]
    base_err <- predict(lm(base, train), data[test, ]) - observed
    age_err <- predict(lm(age, train), data[test, ]) - observed
    data.frame(driver = data$driver[test][1], stint = data$stint[test][1],
               n = sum(test), baseline_mae = mean(abs(base_err)),
               tyre_model_mae = mean(abs(age_err)), tyre_model_bias = mean(age_err))
  })
  validation <- do.call(rbind, results)
  stopifnot(!anyNA(coef(fit)), all(is.finite(validation$tyre_model_mae)))
  slopes <- coef(fit)[grepl(":tyre_age_end$", names(coef(fit)))]
  coefficients <- data.frame(compound = sub("^compound(.*):tyre_age_end$", "\\1", names(slopes)),
                             seconds_per_tyre_lap = unname(slopes))
  list(fit = fit, coefficients = coefficients, validation = validation)
}
