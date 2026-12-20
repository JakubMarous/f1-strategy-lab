# Replay actual SC stops using a previous deployment when the archive allows.
sc_replays <- function(history, out = "06_Outputs/Tables") {
  read_table <- function(name) read.csv(file.path(out, paste0(name, ".csv")), na.strings = c("", "NA"))
  stops <- subset(read_table("Historical_matched_pit_stops"), state == "SC" & reason == "included")
  windows <- subset(read_table("Historical_interventions"), state == "SC")
  laps <- read.csv("02_Data/Processed/Historical_driver_laps.csv", na.strings = c("", "NA"))
  pairs <- rejoin_pairs(laps[laps$session_key %in% stops$session_key, ])
  key <- function(x, offset = 0L) paste(x$session_key, x$driver_number, x$lap_number + offset)
  entry <- match(key(stops), key(pairs))
  exit <- match(key(stops, 1L), key(pairs))
  previous <- match(key(stops, -1L), key(pairs))
  stopifnot(!anyNA(entry), !anyNA(exit), !anyDuplicated(key(stops)))
  stops$circuit <- history$circuit_short_name[match(stops$session_key, history$session_key)]
  stops$driver <- pairs$driver[entry]
  stops$family <- pairs$tyre_family[entry]
  stops$weather <- paste(pairs$rain_at_lap_start[entry], pairs$rain_at_lap_start[exit], sep = "/")
  # For stops without a pit timestamp the upstream matcher accepts SC only
  # when both laps were fully behind the SC. An in-lap midpoint then identifies it.
  stamp <- race_seconds(stops$pit_record_utc)
  missing <- !is.finite(stamp)
  stamp[missing] <- (pairs$begin + pairs$lap_duration / 2)[entry[missing]]
  start <- race_seconds(windows$start_utc)
  end <- race_seconds(windows$end_utc)
  stops$deployment <- vapply(seq_len(nrow(stops)), function(i) {
    hit <- which(windows$session_key == stops$session_key[i] & start <= stamp[i] & stamp[i] < end)
    if (length(hit) == 1L) start[hit] else NA_real_
  }, numeric(1))
  audit <- stops[c("session_key","circuit","driver_number","driver","lap_number","family")]
  audit$assessment <- "unresolved SC interval"
  result <- list()
  diagnostics <- list()
  for (i in seq_len(nrow(stops))) {
    s <- stops[i, ]
    if (!is.finite(s$deployment)) next
    field <- subset(pairs, session_key == s$session_key & lap_number == s$lap_number)
    next_lap <- subset(pairs, session_key == s$session_key & lap_number == s$lap_number + 1L)
    # Use cars with a recorded sector or classified out-lap. Require full timing
    # and a contiguous official order so a missing rival cannot inflate the rank.
    field <- field[field$driver_number %in% next_lap$driver_number, ]
    timed <- is.finite(field$sector_crossing) | is.finite(field$observed_lap_rank)
    field <- field[timed, ]
    expected <- next_lap$driver_number[is.finite(next_lap$position_lap_end_jolpica) |
                                         is.finite(next_lap$duration_sector_1)]
    audit$assessment[i] <- "incomplete field at checkpoints"
    if (!s$driver_number %in% field$driver_number || !setequal(expected, field$driver_number) ||
        !all(is.finite(field$sector_crossing) & is.finite(field$lap_crossing)) ||
        !identical(sort(field$observed_lap_rank, na.last = TRUE), seq_len(nrow(field)))) next
    peers <- as.integer(strsplit(s$peer_cars, "/", fixed = TRUE)[[1]])
    audit$assessment[i] <- "fewer than three timed non-stopping peers"
    if (sum(field$driver_number %in% peers & is.finite(field$sector_elapsed) & is.finite(field$pair_elapsed)) < 3L) next
    pool <- subset(stops, circuit == s$circuit & family == s$family & weather == s$weather &
                     is.finite(deployment) & deployment <= s$deployment)
    costs <- rejoin_costs(pairs[pairs$session_key %in% pool$session_key, ], pool, s$driver_number)
    ref <- subset(costs, deployment < s$deployment)
    basis <- "earlier deployments"
    if (nrow(ref) < 3L) {
      ref <- subset(costs, deployment == s$deployment)
      basis <- "same deployment"
    }
    audit$assessment[i] <- "fewer than three comparable reference stops"
    if (nrow(ref) < 3L) next
    base <- no_stop_reference(field, s)
    rows <- lapply(c(0, 2, 5), function(delay) {
      x <- score_rejoin(field, s$driver_number, base, ref, delay)
      x[x$cost_percentile == 50L, ]
    })
    x <- do.call(rbind, rows)
    x$session_key <- s$session_key
    x$driver <- s$driver
    x$driver_number <- s$driver_number
    x$rank_before_inlap <- pairs$position_lap_end_jolpica[previous[i]]
    x$basis <- basis
    x$reference_deployments <- length(unique(ref$deployment))
    # A second out-lap estimate holds the projected first-sector order to the line.
    # The zero-delay replay below is the only one with an observed counterpart.
    x$sector_hold_outlap_rank <- x$projected_rejoin_rank
    target <- field[field$driver_number == s$driver_number, ]
    rivals <- field[field$driver_number != s$driver_number, ]
    zero <- x[x$queue_s == 0, ]
    sector_error <- target$begin + base[1] + zero$sector_loss_s - target$sector_crossing
    end_error <- target$begin + base[2] + zero$pit_loss_s - target$lap_crossing
    clock_rank <- 1L + sum(rivals$lap_crossing < target$lap_crossing)
    release <- end[windows$session_key == s$session_key & start == s$deployment]
    stopifnot(length(release) == 1L)
    phase <- if (release <= target$sector_crossing) "ended by first sector" else
      if (release <= target$lap_crossing) "ended between checkpoints" else "active through out-lap end"
    diagnostics[[length(diagnostics) + 1L]] <- data.frame(session_key = s$session_key,
      driver_number = s$driver_number, driver = s$driver, lap = s$lap_number, basis, phase,
      sector_clock_error_s = sector_error, remaining_traversal_error_s = end_error - sector_error,
      end_clock_error_s = end_error, observed_sector_rank = zero$historical_sector_rank,
      observed_end_clock_rank = clock_rank, official_end_rank = zero$historical_outlap_end_rank,
      time_model_end_rank = zero$projected_outlap_end_rank, sector_hold_end_rank = zero$sector_hold_outlap_rank,
      rival_crossings_between_end_times = abs(zero$projected_outlap_end_rank - clock_rank))
    result[[length(result) + 1L]] <- x
    audit$assessment[i] <- basis
  }
  replay <- do.call(rbind, result)
  diagnostic <- do.call(rbind, diagnostics)
  stopifnot(nrow(diagnostic) == sum(replay$queue_s == 0),
            all(abs(diagnostic$sector_clock_error_s + diagnostic$remaining_traversal_error_s -
                    diagnostic$end_clock_error_s) < 1e-6))
  write.csv(diagnostic, file.path(out, "SC_outlap_diagnostics.csv"), row.names = FALSE, na = "")
  stopifnot(nrow(replay) == 3L * sum(audit$assessment %in% c("earlier deployments", "same deployment")),
            all(replay$stops >= 3), all(is.finite(replay$historical_outlap_end_rank)))
  write.csv(audit, file.path(out, "SC_rejoin_coverage.csv"), row.names = FALSE, na = "")
  write.csv(replay, file.path(out, "SC_rejoin_replays.csv"), row.names = FALSE, na = "")
  checks <- list()
  for (basis in unique(replay$basis)) {
    x <- replay[replay$basis == basis & replay$queue_s == 0 & is.finite(replay$rank_before_inlap), ]
    for (checkpoint in c("first sector", "out-lap end", "out-lap end / hold sector order")) {
      sector <- checkpoint == "first sector"
      observed <- if (sector) x$historical_sector_rank else x$historical_outlap_end_rank
      projected <- if (sector) x$projected_rejoin_rank else x$projected_outlap_end_rank
      if (checkpoint == "out-lap end / hold sector order") projected <- x$sector_hold_outlap_rank
      error <- abs(projected - observed)
      checks[[length(checks) + 1L]] <- data.frame(basis, checkpoint, stops = length(error),
        exact = sum(error == 0), within_one = sum(error <= 1), mean_absolute_error = mean(error),
        unchanged_rank_mae = mean(abs(x$rank_before_inlap - observed)), max_error = max(error))
    }
  }
  write.csv(do.call(rbind, checks), file.path(out, "SC_rejoin_validation.csv"), row.names = FALSE)
  invisible(replay)
}
