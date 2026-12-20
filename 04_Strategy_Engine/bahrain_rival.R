# Compare the next two feasible response laps to a nearby rival's final stop.
bahrain_rival <- function(laps, out) {
  cars <- split(laps, laps$driver)
  cars <- Filter(function(d) sum(d$pit_in) == 2L, cars)
  stop_laps <- lapply(cars, function(d) d$lap_number[d$pit_in])
  last_stops <- vapply(stop_laps, max, integer(1))
  clock <- function(d, lap) race_seconds(d$date_start[match(lap, d$lap_number)])
  completed <- race_seconds(laps$date_start) + laps$lap_duration
  results <- list()
  finish_windows <- list()
  for (lap in sort(unique(last_stops))) {
    # Fit the same specification as the pilot with only earlier completed laps.
    # The latest lap used ends before both cars have started the decision lap.
    cutoff <- min(race_seconds(laps$date_start[laps$lap_number == lap]))
    train <- subset(laps, pace_sample & lap_number < lap - 1L & completed < cutoff)
    fit <- lm(lap_duration ~ driver + compound + lap_number + compound:tyre_age_end, train)
    stopifnot(!anyNA(coef(fit)))
    age_centres <- tapply(train$tyre_age_end, train$compound, mean)
    age_limits <- tapply(train$tyre_age_end, train$compound, max)
    slopes <- setNames(coef(fit)[paste0("compound", names(age_centres), ":tyre_age_end")], names(age_centres))
    stopifnot(all(is.finite(slopes)))
    checkpoint <- lap + 3L
    for (rival in names(last_stops)[last_stops == lap]) {
      other <- cars[[rival]]
      for (driver in names(last_stops)[last_stops > lap]) {
        d <- cars[[driver]]
        if (stop_laps[[driver]][1] >= lap) next
        comparison <- lap:checkpoint
        opening <- clock(d, lap) - clock(other, lap)
        if (abs(opening) > 5 || !all(comparison %in% d$lap_number & comparison %in% other$lap_number)) next
        if (any(d$yellow_overlap[d$lap_number %in% comparison]) ||
            any(other$yellow_overlap[other$lap_number %in% comparison])) next
        # Both rivals keep the sets they actually mounted. Use the observed
        # installation age, also when a used tyre set starts above age one.
        predict_run <- function(car, actual_stop, trial_stop) {
          old <- car[car$lap_number == lap, ]
          fresh <- car[car$lap_number == actual_stop + 1L, ]
          seg <- car[car$lap_number >= lap, ]
          new <- seg$lap_number > trial_stop
          seg$compound <- ifelse(new, fresh$compound, old$compound)
          seg$tyre_age_end <- ifelse(new, fresh$tyre_age_end + seg$lap_number - trial_stop - 1L,
                                    old$tyre_age_end + seg$lap_number - lap)
          seg$pace_s <- as.numeric(predict(fit, seg))
          seg
        }
        rival_run <- predict_run(other, lap, lap)
        rival_time <- sum(rival_run$pace_s[rival_run$lap_number <= checkpoint])
        # Both cars stop once by the common checkpoint. Equal green stop
        # costs cancel. The empirical range varies their relative service cost.
        entries <- which(laps$pit_in & laps$lap_number + 1L < lap - 1L &
                         !laps$driver %in% c(driver, rival))
        exits <- entries + 1L
        stopifnot(all(laps$pit_out[exits] & laps$driver[entries] == laps$driver[exits]))
        clean <- !(laps$yellow_overlap | laps$deleted_time | laps$lap_number == 1L)
        entries <- entries[clean[entries] & clean[exits] & completed[exits] < cutoff]
        if (length(entries) < 3L) next
        residual <- function(ix) laps$lap_duration[ix] - predict(fit, laps[ix, ])
        spread <- IQR(residual(entries) + residual(entries + 1L))
        observed_gap <- clock(d, checkpoint + 1L) - clock(other, checkpoint + 1L)
        finish_lap <- max(d$lap_number)
        same_distance <- finish_lap == max(other$lap_number)
        finish_clock <- function(car) tail(race_seconds(car$date_start) + car$lap_duration, 1)
        cover <- predict_run(d, last_stops[driver], lap + 1L)
        # Vary each compound's slope independently, pivoting at its training
        # mean age. Both options use the same slope within a sensitivity run.
        exposure <- function(run) vapply(names(slopes), function(compound) {
          ages <- run$tyre_age_end[run$compound == compound]
          sum(ages - age_centres[compound])
        }, numeric(1))
        cover_exposure <- exposure(cover)
        candidates <- sort(unique(c(lap + 1:5, unname(last_stops[driver]))))
        for (response in candidates[candidates < finish_lap]) {
          run <- predict_run(d, last_stops[driver], response)
          actual <- response == last_stops[driver]
          delta <- sum(run$pace_s - cover$pace_s)
          radius <- 0.25 * sum(abs(slopes * (exposure(run) - cover_exposure)))
          finish_windows[[length(finish_windows) + 1L]] <- data.frame(session_key = 9472L,
            driver, rival, rival_stop = lap, response_lap = response, actual, finish_lap,
            rival_finish_lap = max(other$lap_number), final_stint_laps = finish_lap - response,
            finish_delta_s = delta, low_delta_s = delta - radius, high_delta_s = delta + radius,
            estimated_finish_gap_s = if (same_distance) opening + sum(run$pace_s) - sum(rival_run$pace_s) else NA_real_,
            observed_finish_gap_s = if (actual && same_distance) finish_clock(d) - finish_clock(other) else NA_real_,
            max_age_excess = max(0, run$tyre_age_end - age_limits[run$compound]))
          if (response > lap + 2L) next
          estimate <- opening + sum(run$pace_s[run$lap_number <= checkpoint]) - rival_time
          results[[length(results) + 1L]] <- data.frame(session_key = 9472L, driver, rival,
            rival_stop = lap, response_lap = response, checkpoint, opening_gap_s = opening,
            old_compound = d$compound[d$lap_number == lap],
            next_compound = d$compound[d$lap_number == last_stops[driver] + 1L],
            estimated_gap_s = estimate, low_gap_s = estimate - spread, high_gap_s = estimate + spread,
            reference_stops = length(entries), actual_response_lap = unname(last_stops[driver]),
            observed_gap_s = if (actual) observed_gap else NA_real_)
        }
      }
    }
  }
  result <- do.call(rbind, results)
  stopifnot(all(is.finite(result$estimated_gap_s)), !anyDuplicated(result[c("driver","rival","response_lap")]),
            all(is.finite(result$observed_gap_s[result$response_lap == result$actual_response_lap])))
  write.csv(result, file.path(out, "Bahrain_2024_rival_response.csv"), row.names = FALSE, na = "")
  finish <- do.call(rbind, finish_windows)
  stopifnot(all(finish$finish_delta_s[finish$response_lap == finish$rival_stop + 1L] == 0),
            all(is.na(finish$estimated_finish_gap_s) == (finish$finish_lap != finish$rival_finish_lap)),
            all(finish$low_delta_s <= finish$finish_delta_s & finish$finish_delta_s <= finish$high_delta_s))
  write.csv(finish, file.path(out, "Bahrain_2024_finish_windows.csv"), row.names = FALSE, na = "")
  invisible(result)
}
