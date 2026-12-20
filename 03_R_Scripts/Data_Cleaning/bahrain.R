build_pilot_laps <- function(raw, classification) {
  lap <- raw$laps[c("session_key", "driver_number", "lap_number", "date_start",
                    "lap_duration", "is_pit_out_lap")]
  lap <- lap[order(lap$driver_number, lap$lap_number), ]
  key <- function(driver, lap) paste(driver, lap, sep = "/")
  keys <- key(lap$driver_number, lap$lap_number)
  stopifnot(!anyDuplicated(keys), !anyDuplicated(classification$driver_number),
            !anyDuplicated(raw$drivers$driver_number),
            setequal(classification$driver_number, raw$drivers$driver_number))
  expected <- with(classification, key(rep(driver_number, completed_laps), sequence(completed_laps)))
  stopifnot(setequal(keys, expected))
  lap$driver <- raw$drivers$name_acronym[match(lap$driver_number, raw$drivers$driver_number)]
  lap$finish_position <- classification$position[match(lap$driver_number, classification$driver_number)]
  s <- raw$stints
  idx <- rep(seq_len(nrow(s)), s$lap_end - s$lap_start + 1L)
  stint_laps <- unlist(Map(seq.int, s$lap_start, s$lap_end), use.names = FALSE)
  stint_keys <- key(s$driver_number[idx], stint_laps)
  stopifnot(!anyDuplicated(stint_keys), setequal(keys, stint_keys))
  hit <- idx[match(keys, stint_keys)]
  lap$stint <- s$stint_number[hit]
  lap$compound <- s$compound[hit]
  lap$tyre_age_end <- s$tyre_age_at_start[hit] + lap$lap_number - s$lap_start[hit] + 1L
  stops <- raw$pit
  pit_keys <- key(stops$driver_number, stops$lap_number)
  stopifnot(!anyDuplicated(pit_keys), all(pit_keys %in% keys))
  lap$pit_in <- keys %in% pit_keys
  lap$pit_out <- as.logical(lap$is_pit_out_lap)
  stopifnot(setequal(keys[lap$pit_out], key(stops$driver_number, stops$lap_number + 1L)))
  lap$is_pit_out_lap <- NULL
  lap$pit_lane_seconds <- stops$lane_duration[match(keys, pit_keys)]

  # A local yellow is treated conservatively for each driver whose lap overlaps it.
  rc <- raw$race_control
  seconds <- function(x) as.numeric(as.POSIXct(x, format = "%Y-%m-%d %H:%M:%OS", tz = "UTC"))
  start <- seconds(lap$date_start)
  event <- seconds(rc$date)
  stopifnot(!anyNA(start), !anyNA(event))
  if (any(rc$flag == "RED", na.rm = TRUE) || any(grepl("SAFETY CAR DEPLOYED", rc$message))) {
    stop("Review whole-track neutralisation periods before using the Bahrain pilot filter.")
  }
  lap$yellow_overlap <- FALSE
  for (i in which(rc$flag %in% c("YELLOW", "DOUBLE YELLOW"))) {
    clear <- which(rc$flag == "CLEAR" & rc$sector == rc$sector[i] & event > event[i])
    stopifnot(length(clear) > 0L)
    lap$yellow_overlap <- lap$yellow_overlap | (start < min(event[clear]) &
                                                 start + lap$lap_duration > event[i])
  }
  lap$deleted_time <- FALSE
  for (msg in rc$message[grepl("TIME .* DELETED", rc$message)]) {
    fields <- regmatches(msg, regexec("CAR ([0-9]+).*TIME ([0-9]+):([0-9.]+) DELETED", msg))[[1]]
    stopifnot(length(fields) == 4L)
    duration <- 60 * as.numeric(fields[3]) + as.numeric(fields[4])
    row <- which(lap$driver_number == as.integer(fields[2]) & abs(lap$lap_duration - duration) < 0.0005)
    stopifnot(length(row) == 1L)
    lap$deleted_time[row] <- TRUE
  }
  lap$pace_sample <- with(lap, is.finite(lap_duration) & lap_duration > 0 & lap_number > 1 &
                          !pit_in & !pit_out & !yellow_overlap & !deleted_time)
  lap
}
