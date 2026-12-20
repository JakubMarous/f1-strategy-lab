# Match each driver at most once per lap. Positive differences favour slicks.
wet_pace_pairs <- function(race, lap, tolerance) {
  cars <- race[race$lap_number == lap, ]
  inter <- cars[cars$tyre_family == "INTERMEDIATE", ]
  dry <- cars[cars$tyre_family == "SLICK", ]
  choices <- expand.grid(i = seq_len(nrow(inter)), j = seq_len(nrow(dry)))
  choices$offset <- abs(inter$begin[choices$i] - dry$begin[choices$j])
  choices <- choices[choices$offset <= tolerance &
    inter$rain_at_lap_start[choices$i] == dry$rain_at_lap_start[choices$j], ]
  choices <- choices[order(choices$offset, choices$i, choices$j), ]
  chosen <- list()
  while (nrow(choices)) {
    p <- choices[1, ]
    a <- inter[p$i, ]
    b <- dry[p$j, ]
    prior <- race[race$lap_number >= lap - 8L & race$lap_number < lap, ]
    history <- merge(prior[prior$driver == a$driver, ], prior[prior$driver == b$driver, ],
                     by = "lap_number", suffixes = c("_i","_s"))
    history <- subset(history, tyre_family_i == tyre_family_s &
      abs(begin_i - begin_s) <= tolerance & rain_at_lap_start_i == rain_at_lap_start_s)
    bias <- if (nrow(history) >= 3L) median(history$lap_duration_i - history$lap_duration_s) else NA_real_
    delta <- a$lap_duration - b$lap_duration
    chosen[[length(chosen) + 1L]] <- data.frame(session_key = a$session_key, lap_number = lap,
      inter_driver = a$driver, slick_driver = b$driver, slick_compound = b$compound, start_offset_s = p$offset,
      rainfall = a$rain_at_lap_start, inter_time_s = a$lap_duration, slick_time_s = b$lap_duration,
      inter_minus_slick_s = delta, shared_prior_laps = nrow(history), adjusted_difference_s = delta - bias)
    choices <- choices[choices$i != p$i & choices$j != p$j, ]
  }
  do.call(rbind, chosen)
}

wet_crossover <- function(history) {
  tables <- "06_Outputs/Tables"
  wet <- history[history$intermediate_laps > 0, ]
  read <- function(name) read.csv(file.path("02_Data/Processed", name), na.strings = c("","NA"))
  laps <- read("Historical_driver_laps.csv")
  control <- read("Historical_lap_conditions.csv")
  key <- c("session_key","driver_number","lap_number")
  stopifnot(!anyDuplicated(laps[key]), !anyDuplicated(control[key]))
  l <- merge(laps[laps$session_key %in% wet$session_key, ], control, by = key)
  l$begin <- race_seconds(l$date_start)
  clean <- subset(l, lap_number > 1 & pit_records == 0 & !as.logical(is_pit_out_lap) &
    duration_source == "OpenF1" & is.finite(begin) & lap_duration > 0 & !is.na(rain_at_lap_start) &
    sc_s + vsc_s + red_s + restart_s + unknown_s == 0 & tyre_family %in% c("INTERMEDIATE","SLICK"))
  # Confirm tyre changes from the in-lap and the following out-lap of the same car.
  following <- match(paste(l$session_key,l$driver_number,l$lap_number + 1L),
                     paste(l$session_key,l$driver_number,l$lap_number))
  switch <- which(l$tyre_family == "INTERMEDIATE" & l$tyre_family[following] == "SLICK")
  stops <- l[switch, c(key, "driver","pit_records")]
  stops$exit_confirmed <- as.logical(l$is_pit_out_lap[following[switch]])
  stops$confirmed <- stops$pit_records == 1L & stops$exit_confirmed %in% TRUE
  stops$slick_compound_reported <- l$compound[following[switch]]
  windows <- pairs <- per_lap <- list()
  for (k in wet$session_key) {
    label <- wet[wet$session_key == k, c("session_key","year","circuit_short_name")]
    s <- stops[stops$session_key == k & stops$confirmed, ]
    numbered <- sort(unique(s$lap_number))
    runs <- split(numbered, cumsum(c(TRUE, diff(numbered) > 3L))[seq_along(numbered)])
    if (!length(runs)) runs <- list(integer())
    d <- clean[clean$session_key == k, ]
    for (run in runs) {
      visits <- s[s$lap_number %in% run, ]
      row <- label
      row$first_pit_lap <- if (length(run)) min(run) else NA_integer_
      row$last_pit_lap <- if (length(run)) max(run) else NA_integer_
      row$cars_switching <- length(unique(visits$driver))
      row$median_pit_lap <- median(visits$lap_number)
      row$multi_pair_laps <- row$first_slick_advantage_lap <- row$first_inter_advantage_lap <- NA_integer_
      row$sign_change_from <- row$sign_change_to <- NA_integer_
      if (length(run)) {
        scan <- seq.int(max(2, min(run) - 2L), min(max(l$lap_number[l$session_key == k]), max(run) + 2L))
        # Assign overlapping edge laps to the closest cluster; tie goes to the earlier one.
        nearest <- vapply(scan, function(n) numbered[which.min(abs(numbered - n))], integer(1))
        scan <- scan[nearest %in% run]
        summaries <- list()
        for (n in scan) {
          match30 <- wet_pace_pairs(d, n, 30)
          match15 <- wet_pace_pairs(d, n, 15)
          if (!is.null(match30)) pairs[[length(pairs) + 1L]] <- match30
          delta <- match30$inter_minus_slick_s
          adj <- match30$adjusted_difference_s
          summaries[[length(summaries) + 1L]] <- data.frame(session_key = k, window_first_lap = min(run),
            lap_number = n, pairs = length(delta), median_inter_minus_slick_s = median(as.numeric(delta)),
            pairs_15s = length(match15$inter_minus_slick_s), median_15s = median(as.numeric(match15$inter_minus_slick_s)),
            adjusted_pairs = sum(is.finite(adj)), median_adjusted_s = median(as.numeric(adj), na.rm = TRUE),
            switches = sum(visits$lap_number == n))
        }
        # A directional result needs two disjoint pairs, with the same median sign
        # under the tighter 15-second match and two disjoint pairs there too.
        z <- do.call(rbind, summaries)
        z$supported <- with(z, pairs >= 2 & pairs_15s >= 2 &
                            sign(median_inter_minus_slick_s) == sign(median_15s))
        supported <- z[z$supported %in% TRUE, ]
        pos <- supported$lap_number[supported$median_inter_minus_slick_s > 0]
        neg <- supported$lap_number[supported$median_inter_minus_slick_s < 0]
        row$multi_pair_laps <- nrow(supported)
        if (length(pos)) row$first_slick_advantage_lap <- min(pos)
        if (length(neg)) row$first_inter_advantage_lap <- min(neg)
        # Report only a directly observed reversal on consecutive supported laps.
        turns <- intersect(neg + 1L, pos)
        if (length(turns)) {
          row$sign_change_from <- min(turns) - 1L
          row$sign_change_to <- min(turns)
        }
        per_lap[[length(per_lap) + 1L]] <- z
      }
      windows[[length(windows) + 1L]] <- row
    }
  }
  save <- function(x, file) write.csv(x, file.path(tables,file), row.names = FALSE, na = "")
  coverage <- do.call(rbind, windows)
  timeline <- do.call(rbind, per_lap)
  evidence <- do.call(rbind, pairs)
  stopifnot(!anyDuplicated(timeline[c("session_key","lap_number")]),
            !anyDuplicated(evidence[c("session_key","lap_number","inter_driver")]),
            !anyDuplicated(evidence[c("session_key","lap_number","slick_driver")]),
            sum(timeline$pairs) == nrow(evidence), sum(timeline$switches) == sum(stops$confirmed))
  save(coverage, "Wet_crossover_windows.csv")
  save(timeline, "Wet_crossover_laps.csv")
  save(evidence, "Wet_crossover_pairs.csv")
  save(stops, "Wet_crossover_stops.csv")
  silverstone <- silverstone_switch(l, stops)
  save(silverstone, "Silverstone_2024_crossover.csv")
  plot_wet_crossover(evidence, timeline, silverstone)
  invisible(coverage)
}

silverstone_switch <- function(l, stops) {
  event <- subset(l, session_key == 9558 & driver %in% c("HAM","NOR"))
  visits <- subset(stops, session_key == 9558 & driver %in% c("HAM","NOR") & confirmed)
  stopifnot(nrow(visits) == 2, all(visits$slick_compound_reported == "SOFT"),
            visits$lap_number[visits$driver == "HAM"] == 38, visits$lap_number[visits$driver == "NOR"] == 39)
  # Use recorded starts of the following laps as the shared finish-line checkpoint.
  out <- data.frame(lap_end = 37:40)
  for (driver in c("HAM","NOR")) {
    d <- event[event$driver == driver, ]
    ix <- match(out$lap_end, d$lap_number)
    stopifnot(all(d$sc_s[ix] + d$vsc_s[ix] + d$red_s[ix] + d$restart_s[ix] + d$unknown_s[ix] == 0))
    out[[paste0(driver, "_compound")]] <- d$compound[ix]
    out[[paste0(driver, "_pitted")]] <- d$pit_records[ix] == 1
    out[[paste0(driver, "_crossing_utc")]] <- d$date_start[match(out$lap_end + 1L, d$lap_number)]
  }
  out$ham_minus_nor_s <- race_seconds(out$HAM_crossing_utc) - race_seconds(out$NOR_crossing_utc)
  stopifnot(all(is.finite(out$ham_minus_nor_s)), sum(out$HAM_pitted) == 1, sum(out$NOR_pitted) == 1)
  out
}

plot_wet_crossover <- function(pairs, timeline, silverstone) {
  pairs <- subset(pairs, session_key == 9149)
  timeline <- subset(timeline, session_key == 9149 & pairs > 0)
  png("06_Outputs/Charts/Wet_crossover.png", width = 1450, height = 710, res = 132)
  on.exit(dev.off())
  par(mfrow = c(1,2), mar = c(4,4.6,4,1.3), oma = c(1,0,1,0), las = 1, bty = "l")
  plot(timeline$lap_number, timeline$median_inter_minus_slick_s, type = "n", xaxt = "n",
       xlim = c(6.7,9.3), ylim = c(-4,6), xlab = "Race lap", ylab = "Inter time minus slick time (s)",
       main = "Zandvoort 2023")
  axis(1, at = 7:9)
  abline(h = 0, col = "grey60", lty = 2)
  points(pairs$lap_number, pairs$inter_minus_slick_s, pch = 1, col = "#538FA1")
  points(timeline$lap_number, timeline$median_inter_minus_slick_s, pch = 18, cex = 1.4, col = "#124962")
  text(timeline$lap_number, 5.65, labels = paste0("n = ",timeline$pairs), cex = .85)
  mtext("Circles are paired cars. Diamonds show the median.", side = 3, line = .4, cex = .8)
  plot(silverstone$lap_end, silverstone$ham_minus_nor_s, type = "b", pch = 19,
       col = "#205878", lwd = 2, ylim = c(-7,28), xaxt = "n", xlab = "Completed lap",
       ylab = "Hamilton minus Norris at the line (s)", main = "Silverstone 2024")
  axis(1, at = 37:40)
  abline(h = 0, col = "grey60", lty = 2)
  text(silverstone$lap_end, silverstone$ham_minus_nor_s + 2.8,
       sprintf("%+.1f", silverstone$ham_minus_nor_s), cex = .85)
  mtext("Hamilton stopped on lap 38. Norris stopped on lap 39.", side = 3, line = .4, cex = .8)
}
