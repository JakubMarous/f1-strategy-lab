# Retrospective dry-race scenarios for the same three tyre sets used by Verstappen.
bahrain_windows <- function(laps, model, directory) {
  pace <- as.numeric(predict(model$fit, laps))
  entry <- which(laps$pit_in)
  exit <- entry + 1L
  stopifnot(all(laps$pit_out[exit]), all(laps$driver[entry] == laps$driver[exit]),
            all(laps$lap_number[entry] + 1L == laps$lap_number[exit]))
  pit <- data.frame(driver = laps$driver[entry], lap = laps$lap_number[entry],
                    lane_s = laps$pit_lane_seconds[entry],
                    net_loss_s = (laps$lap_duration - pace)[entry] + (laps$lap_duration - pace)[exit])
  flagged <- with(laps, lap_number == 1L | yellow_overlap | deleted_time)
  pit$unflagged_pair <- !flagged[entry] & !flagged[exit]
  # Estimate a representative green-flag stop independently of the target driver's stops.
  reference <- subset(pit, unflagged_pair & driver != "VER")
  typical <- median(reference$net_loss_s)
  spread <- mad(reference$net_loss_s)
  pit$atypical_loss <- abs(pit$net_loss_s - typical) > 3 * spread
  bounds <- quantile(reference$net_loss_s, c(0.25, 0.75), names = FALSE)

  d <- subset(laps, driver == "VER")
  stops <- d$lap_number[d$pit_in]
  stopifnot(identical(as.integer(stops), c(17L, 37L)), nrow(d) == 57L,
            identical(unique(d$compound), c("SOFT", "HARD")),
            all(d$tyre_age_end[d$pit_out] == 1))
  last_lap <- max(d$lap_number)
  observed <- sum(d$lap_duration)
  windows <- seq(stops[2] - 3L, stops[2] + 3L)
  ages <- tapply(laps$tyre_age_end[laps$pace_sample], laps$compound[laps$pace_sample], mean)
  slopes <- setNames(model$coefficients$seconds_per_tyre_lap, model$coefficients$compound)
  settings <- expand.grid(stop_lap = windows, hard_scale = c(0.75, 1, 1.25),
                          soft_scale = c(0.75, 1, 1.25))
  score <- function(stop_lap, hard_scale, soft_scale) {
    scenario <- d
    after_first <- scenario$lap_number > stops[1]
    after_second <- scenario$lap_number > stop_lap
    scenario$compound[after_first] <- "HARD"
    scenario$compound[after_second] <- "SOFT"
    scenario$tyre_age_end[after_first] <- scenario$lap_number[after_first] - stops[1]
    scenario$tyre_age_end[after_second] <- scenario$lap_number[after_second] - stop_lap
    if (stop_lap == stops[2]) {
      stopifnot(all(scenario$compound == d$compound), all(scenario$tyre_age_end == d$tyre_age_end))
    }
    scales <- c(HARD = hard_scale, SOFT = soft_scale)[scenario$compound]
    adjusted <- predict(model$fit, scenario) + (scales - 1) * slopes[scenario$compound] *
      (scenario$tyre_age_end - ages[scenario$compound])
    # Keep the actual launch lap. The remaining laps use pace plus two typical stop losses.
    d$lap_duration[1] + sum(adjusted[-1L]) + 2 * typical
  }
  settings$total_s <- mapply(score, settings$stop_lap, settings$hard_scale, settings$soft_scale)
  group <- interaction(settings$hard_scale, settings$soft_scale)
  settings$delta_s <- settings$total_s - ave(settings$total_s, group,
    FUN = function(x) rep(x[match(stops[2], windows)], length(x)))
  result <- subset(settings, hard_scale == 1 & soft_scale == 1, select = c(stop_lap, total_s, delta_s))
  by_lap <- split(settings$delta_s, settings$stop_lap)
  result$min_delta_s <- unname(vapply(by_lap, min, numeric(1)))
  result$max_delta_s <- unname(vapply(by_lap, max, numeric(1)))
  result$total_low_pit_s <- result$total_s + 2 * (bounds[1] - typical)
  result$total_high_pit_s <- result$total_s + 2 * (bounds[2] - typical)
  replay <- data.frame(driver = "VER", laps = last_lap, observed_lap_sum_s = observed,
                       reconstructed_s = result$total_s[result$stop_lap == stops[2]],
                       typical_net_stop_loss_s = typical, reference_stops = nrow(reference))
  write.csv(pit, file.path(directory, "Bahrain_2024_pit_loss.csv"), row.names = FALSE)
  write.csv(result, file.path(directory, "Bahrain_2024_VER_windows.csv"), row.names = FALSE)
  write.csv(replay, file.path(directory, "Bahrain_2024_VER_replay.csv"), row.names = FALSE)
  png("06_Outputs/Charts/Bahrain_2024_VER_windows.png", width = 1260, height = 750, res = 140)
  on.exit(dev.off())
  par(mar = c(4, 4.8, 4.5, 1.4), las = 1)
  plot(result$stop_lap, result$delta_s, type = "n", xaxt = "n", bty = "l",
       ylim = range(result$min_delta_s, result$max_delta_s),
       xlab = "Second stop at the end of lap", ylab = "Seconds vs. lap 37")
  abline(h = pretty(range(result$min_delta_s, result$max_delta_s)), col = "#EBEFF3")
  abline(h = 0, col = "#606E7C", lty = 2)
  segments(result$stop_lap, result$min_delta_s, result$stop_lap, result$max_delta_s,
           col = "#86AAC1", lwd = 4)
  lines(result$stop_lap, result$delta_s, col = "#154463", lwd = 2)
  points(result$stop_lap, result$delta_s, pch = 19, col = "#154463")
  axis(1, at = windows)
  title(main = "Bahrain 2024  |  Verstappen's second stop", adj = 0, line = 2.45)
  mtext("Points show the fitted model. Bars vary each tyre-age slope by up to 25%. Lower is faster.",
        side = 3, adj = 0, line = 0.8, cex = 0.86)
  invisible(result)
}
