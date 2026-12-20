# Estimate the time difference over the in/out lap pair relative to nearby cars
# that stayed on track. The underlying per-stop observations support circuit-level use.
matched_pit_loss <- function(l, pit, intervals) {
  key <- function(session, car, lap) paste(session, car, lap, sep = "/")
  lk <- key(l$session_key, l$driver_number, l$lap_number)
  next_ix <- match(key(l$session_key, l$driver_number, l$lap_number + 1L), lk)
  usable <- with(l, lap_number > 1 & is.finite(begin) & is.finite(end) &
                   duration_source %in% "OpenF1" & RED == 0 & RESTART == 0 & UNKNOWN == 0)
  tyres <- l$tyre_family
  pit_out <- as.logical(l$is_pit_out_lap)
  common <- usable & usable[next_ix] & abs(l$end - l$begin[next_ix]) <= 2 &
    tyres %in% c("SLICK","INTERMEDIATE","WET") & tyres == tyres[next_ix] &
    !is.na(l$rain_at_lap_start) & !is.na(l$rain_at_lap_start[next_ix])
  clean <- which(common & l$pit_records == 0 & l$pit_records[next_ix] == 0 &
                   !pit_out & !pit_out[next_ix] & l$stint == l$stint[next_ix])
  group <- paste(l$session_key, l$lap_number, tyres, l$rain_at_lap_start, l$rain_at_lap_start[next_ix])
  peers <- split(clean, group[clean])
  sc <- l$SC / l$lap_duration
  vsc <- l$VSC / l$lap_duration
  times <- l$lap_duration + l$lap_duration[next_ix]
  matched <- function(i, pool) {
    j <- next_ix[i]
    q <- next_ix[pool]
    d <- abs(l$begin[i] - l$begin[pool])
    ok <- pool != i & d <= 30 &
      abs(sc[i] - sc[pool]) <= 0.15 & abs(sc[j] - sc[q]) <= 0.15 &
      abs(vsc[i] - vsc[pool]) <= 0.15 & abs(vsc[j] - vsc[q]) <= 0.15
    head(pool[ok][order(d[ok], l$driver_number[pool[ok]])], 5L)
  }
  entry <- match(key(pit$session_key, pit$driver_number, pit$lap_number), lk)
  stopifnot(!anyNA(entry))
  stamp <- race_seconds(pit$pit_record_utc)
  windows <- split(intervals, intervals$session_key)
  pit$state <- "UNKNOWN"
  pit$reason <- "missing or ineligible lap pair"
  pit$peer_count <- 0L
  pit$peer_cars <- NA_character_
  pit$observed_pair_s <- pit$reference_pair_s <- pit$estimated_loss_s <- NA_real_
  pit$placebo_difference_s <- NA_real_
  for (n in seq_len(nrow(pit))) {
    i <- entry[n]
    j <- next_ix[i]
    w <- windows[[as.character(l$session_key[i])]]
    if (is.finite(stamp[n])) {
      hit <- which(w$start_s <= stamp[n] & w$end_s > stamp[n])
      pit$state[n] <- if (length(hit)) w$state[hit] else "GREEN"
    } else if (isTRUE(common[i])) {
      # Without a pit timestamp only an entirely homogeneous pair identifies its state.
      if (all(sc[c(i,j)] + vsc[c(i,j)] == 0)) pit$state[n] <- "GREEN"
      if (all(sc[c(i,j)] > 0.99999)) pit$state[n] <- "SC"
      if (all(vsc[c(i,j)] > 0.99999)) pit$state[n] <- "VSC"
    }
    if (!isTRUE(common[i])) next
    if (!isTRUE(l$pit_records[i] == 1 & l$pit_records[j] == 0 & !pit_out[i] &
                pit_out[j] & l$stint[j] == l$stint[i] + 1)) {
      pit$reason[n] <- "no isolated tyre change"
      next
    }
    state <- pit$state[n]
    pit$reason[n] <- "uncertain pit regime"
    if (!state %in% c("GREEN","SC","VSC")) next
    if (is.finite(stamp[n])) {
      # Timestamp is a pit record, not a documented entry line. Bracket it on
      # both sides by the lane duration to exclude regime changes near the stop.
      margin <- pit$lane_seconds_openf1[n]
      if (!is.finite(margin) || margin <= 0 || stamp[n] < l$begin[i] || stamp[n] > l$end[j]) next
      near <- which(w$start_s < stamp[n] + margin & w$end_s > stamp[n] - margin)
      if (state == "GREEN" && length(near) > 0) next
      if (state != "GREEN" && !any(w$state[near] == state & w$start_s[near] <= stamp[n] - margin &
                                    w$end_s[near] >= stamp[n] + margin)) next
    }
    pool <- peers[[group[i]]]
    pick <- matched(i, pool)
    pit$peer_count[n] <- length(pick)
    pit$reason[n] <- "fewer than three comparable cars"
    if (length(pick) < 3L) next
    pit$reason[n] <- "included"
    pit$peer_cars[n] <- paste(l$driver_number[pick], collapse = "/")
    pit$observed_pair_s[n] <- times[i]
    pit$reference_pair_s[n] <- median(times[pick])
    pit$estimated_loss_s[n] <- times[i] - pit$reference_pair_s[n]
    # Repeat the match with the nearest non-stopper as a negative control.
    others <- matched(pick[1], pool)
    if (length(others) >= 3L) pit$placebo_difference_s[n] <- times[pick[1]] - median(times[others])
  }
  pit
}

pit_loss_summary <- function(pit, race) {
  x <- pit[is.finite(pit$estimated_loss_s), ]
  x$circuit <- race$circuit_short_name[match(x$session_key, race$session_key)]
  summarize <- function(d, circuit) {
    v <- d$estimated_loss_s
    placebo <- d$placebo_difference_s[is.finite(d$placebo_difference_s)]
    data.frame(circuit, state = d$state[1], stops = nrow(d), races = length(unique(d$session_key)),
               q25_s = unname(quantile(v, .25)), median_s = median(v), q75_s = unname(quantile(v, .75)),
               placebo_pairs = length(placebo), median_placebo_s = median(placebo),
               median_absolute_placebo_s = median(abs(placebo)))
  }
  overall <- lapply(split(x, x$state), summarize, circuit = "All circuits")
  circuit <- lapply(split(x, list(x$circuit, x$state), drop = TRUE), function(d) summarize(d, d$circuit[1]))
  do.call(rbind, c(overall, circuit))
}

within_race_pit_loss <- function(pit, race) {
  keep <- race[c("year","round","session_key","circuit_short_name")]
  rows <- list()
  for (state in c("SC","VSC")) {
    result <- keep
    result$state <- state
    for (flag in c("GREEN", state)) {
      stops <- subset(pit, reason == "included" & pit$state == flag)
      groups <- split(stops$estimated_loss_s, stops$session_key)
      by_session <- groups[as.character(result$session_key)]
      result[[paste0(tolower(flag), "_n")]] <- lengths(by_session)
      result[[paste0(tolower(flag), "_median_s")]] <- vapply(by_session, function(x) {
        if (length(x)) median(x) else NA_real_
      }, numeric(1))
    }
    names(result)[names(result) == paste0(tolower(state), "_n")] <- "intervention_n"
    names(result)[names(result) == paste0(tolower(state), "_median_s")] <- "intervention_median_s"
    result$green_minus_intervention_s <- result$green_median_s - result$intervention_median_s
    result$three_each <- result$green_n >= 3 & result$intervention_n >= 3
    rows[[state]] <- result
  }
  do.call(rbind, rows)
}

plot_pit_loss <- function(summary, paired) {
  pooled <- subset(summary, circuit == "All circuits")
  pooled <- pooled[match(c("VSC","SC","GREEN"), pooled$state), ]
  comparable <- subset(paired, three_each)
  png("06_Outputs/Charts/Historical_pit_loss.png", width = 1450, height = 675, res = 132)
  on.exit(dev.off())
  par(mfrow = c(1,2), mar = c(4,4,4,1), oma = c(1,1,1,0), las = 1, bty = "l")
  plot(NA, xlim = c(0, max(pooled$q75_s) * 1.15), ylim = c(.6,3.55), yaxt = "n",
       xlab = "Estimated time loss (seconds)", ylab = "", main = "Matched pit stops")
  axis(2, at = 1:3, labels = pooled$state, tick = FALSE)
  col <- c("#915B18","#205A80","#297048")
  segments(pooled$q25_s, 1:3, pooled$q75_s, 1:3, col = col, lwd = 6)
  points(pooled$median_s, 1:3, pch = 21, bg = "white", col = col, lwd = 2)
  text(pooled$median_s, (1:3) + .22, sprintf("%.1f s  (%d stops)", pooled$median_s, pooled$stops), cex = .85)
  mtext("Median and middle 50% of stops", side = 3, line = .25, cex = .82)
  plot(NA, xlim = extendrange(c(0, comparable$green_minus_intervention_s), f = .15),
       ylim = c(.55,2.4), yaxt = "n", xlab = "Green minus intervention loss (seconds)",
       ylab = "", main = "Within the same Grand Prix")
  axis(2, at = 1:2, labels = c("VSC","SC"), tick = FALSE)
  abline(v = 0, lty = 2, col = "grey65")
  for (i in 1:2) {
    x <- sort(comparable$green_minus_intervention_s[comparable$state == c("VSC","SC")[i]])
    if (length(x)) {
      points(x, i + seq(-.12,.12,length.out = length(x)), pch = 16, col = col[i])
      text(median(x), i + .25, sprintf("Median %.1f s", median(x)), cex = .85)
    }
  }
  mtext("Each point is a race with at least three stops per regime", side = 3, line = .25, cex = .82)
}

build_pit_conditions <- function(race) {
  processed <- "02_Data/Processed"
  read_data <- function(name) read.csv(file.path(processed, name), na.strings = c("","NA"))
  conditions <- lap_conditions(read_data("Historical_driver_laps.csv"), read_data("Historical_race_control_events.csv"))
  l <- conditions$laps
  w <- conditions$intervals
  # Independent event-specific Dutch replay protects the timestamp join from
  # regressions, especially when an intervention starts halfway through a lap.
  dutch <- l[l$session_key == 9149, ]
  pilot <- read_data("Zandvoort_2023_conditions.csv")
  index <- match(paste(pilot$driver_number, pilot$lap_number), paste(dutch$driver_number, dutch$lap_number))
  stopifnot(!anyNA(index), nrow(dutch) == nrow(pilot))
  columns <- c(SC = "sc_seconds", VSC = "vsc_seconds", RED = "red_seconds", RESTART = "sc_restart_seconds")
  for (state in names(columns)) {
    ref <- pilot[[columns[[state]]]]
    use <- is.finite(ref)
    stopifnot(all(abs(dutch[[state]][index[use]] - ref[use]) < .001))
  }
  pit <- matched_pit_loss(l, read_data("Historical_pit_records.csv"), w)
  summary <- pit_loss_summary(pit, race)
  paired <- within_race_pit_loss(pit, race)
  save_data <- function(x, path) write.csv(x, path, row.names = FALSE, na = "")
  clock <- function(x) format(as.POSIXct(x, origin = "1970-01-01", tz = "UTC"), "%Y-%m-%d %H:%M:%OS3", tz = "UTC")
  w$start_utc <- clock(w$start_s)
  w$end_utc <- clock(w$end_s)
  w$duration_s <- w$end_s - w$start_s
  save_data(w[c("session_key","state","start_utc","end_utc","duration_s","start_basis","end_basis")],
            "06_Outputs/Tables/Historical_interventions.csv")
  states <- c("SC","VSC","RED","RESTART","UNKNOWN")
  out <- l[c("session_key","driver_number","lap_number", states)]
  out$green_s <- pmax(0, l$lap_duration - rowSums(out[states]))
  names(out)[match(states, names(out))] <- paste0(tolower(states), "_s")
  save_data(out, file.path(processed, "Historical_lap_conditions.csv"))
  save_data(pit, "06_Outputs/Tables/Historical_matched_pit_stops.csv")
  save_data(summary, "06_Outputs/Tables/Historical_pit_loss_by_circuit.csv")
  save_data(paired, "06_Outputs/Tables/Historical_pit_loss_within_race.csv")
  plot_pit_loss(summary, paired)
  invisible(subset(summary, circuit == "All circuits"))
}
