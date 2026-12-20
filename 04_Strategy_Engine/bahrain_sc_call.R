# The 2024 replay supplies the tyre sets and pace. Only relative running time
# is needed because every option takes the same number of stops and SC laps.
bahrain_sc_call <- function(laps, model, history, out) {
  matched <- read.csv(file.path(out, "Historical_matched_pit_stops.csv"))
  reference <- subset(history, circuit_short_name == "Sakhir" & year == 2025)$session_key
  stopifnot(length(reference) == 1L)
  matched <- subset(matched, session_key == reference & reason == "included")
  costs <- do.call(rbind, lapply(c("GREEN", "SC"), function(state) {
    x <- matched$estimated_loss_s[matched$state == state]
    stopifnot(length(x) >= 3L, all(is.finite(x)))
    q <- unname(quantile(x, c(.25, .5, .75)))
    data.frame(state, stops = length(x), low = q[1], median = q[2], high = q[3])
  }))
  limits <- with(subset(laps, pace_sample), tapply(tyre_age_end, compound, max))
  calls <- list()
  for (car in split(laps, laps$driver)) {
    stops <- car$lap_number[car$pit_in]
    if (length(stops) != 2L) next
    first <- stops[1]
    actual <- stops[2]
    finish <- max(car$lap_number)
    span <- seq.int(first + 1L, finish)
    seg <- car[match(span, car$lap_number), ]
    old <- seg[1, ]
    fresh <- seg[seg$lap_number == actual + 1L, ]
    stopifnot(nrow(fresh) == 1L, old$pit_out, fresh$pit_out, length(unique(car$compound)) >= 2L)
    # Keep both stints inside ages reached on clean laps at this event.
    candidates <- seq.int(first + 1L, finish - 1L)
    old_end <- old$tyre_age_end + candidates - first - 1L
    fresh_end <- fresh$tyre_age_end + finish - candidates - 1L
    candidates <- candidates[old_end <= limits[old$compound] & fresh_end <= limits[fresh$compound]]
    stopifnot(actual %in% candidates)
    paces <- vapply(candidates, function(pit) {
      run <- seg
      new <- span > pit
      run$compound <- ifelse(new, fresh$compound, old$compound)
      run$tyre_age_end <- ifelse(new, fresh$tyre_age_end + span - pit - 1L,
                                 old$tyre_age_end + span - first - 1L)
      as.numeric(predict(model$fit, run))
    }, numeric(length(span)))
    delta <- paces - paces[, match(actual, candidates)]
    green <- colSums(delta)
    for (lap in seq.int(first + 1L, max(candidates))) {
      for (duration in 0:3) {
        neutral <- span >= lap & span < lap + duration
        # All cars accrue tyre age through the neutralised laps. Compound and
        # age differences contribute to running time only during green laps.
        score <- green - colSums(delta[neutral, , drop = FALSE])
        under_sc <- candidates >= lap & candidates < lap + duration
        bucket <- ifelse(candidates == lap, "pit now", ifelse(under_sc, "wait under SC", "wait for green"))
        eligible <- which(candidates >= lap)
        for (ix in split(eligible, bucket[eligible])) {
          # Break a tie at timing resolution in favour of the earlier lap.
          best <- ix[which.min(round(score[ix], 6))]
          calls[[length(calls) + 1L]] <- data.frame(driver = old$driver, decision = lap, duration,
            action = bucket[best], pit_lap = candidates[best], under_sc = under_sc[best],
            running_delta_s = round(score[best], 6), final_laps = finish - candidates[best],
            final_compound = fresh$compound, first_stop = first, actual_stop = actual,
            first_supported = min(candidates), last_supported = max(candidates))
        }
      }
    }
  }
  calls <- do.call(rbind, calls)
  stopifnot(!anyDuplicated(calls[c("driver", "decision", "duration", "action")]),
            all(calls$pit_lap >= calls$decision))
  write.csv(calls, file.path(out, "Bahrain_2024_SC_calls.csv"), row.names = FALSE)
  write.csv(costs, file.path(out, "Sakhir_2025_SC_reference.csv"), row.names = FALSE)
  invisible(calls)
}
