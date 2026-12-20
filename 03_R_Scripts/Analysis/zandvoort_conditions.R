# Historical reconstruction of the 2023 Dutch GP. Boundaries below are event-specific.
zandvoort_conditions <- function() {
  get_csv <- function(name) {
    read_openf1_csv(name, "session_key=9149", "02_Data/Raw/Zandvoort_2023", 9149L)
  }
  seconds <- function(x) as.numeric(as.POSIXct(x, format = "%Y-%m-%d %H:%M:%OS", tz = "UTC"))
  rc <- get_csv("race_control")
  laps <- get_csv("laps")
  s <- get_csv("stints")
  pit <- get_csv("pit")
  weather <- get_csv("weather")
  event <- seconds(rc$date)
  when <- function(message, after = -Inf) {
    hits <- which(trimws(rc$message) == message & event > after)
    if (!length(hits)) stop("Missing race-control message: ", message)
    min(event[hits])
  }
  sc <- when("SAFETY CAR DEPLOYED")
  vsc <- when("VIRTUAL SAFETY CAR DEPLOYED")
  red <- when("SESSION ABORTED", vsc)
  restart <- when("SESSION STARTED", red)
  sc_in <- when("SAFETY CAR WILL ENTER PITS: ROLLING START PROCEDURE", restart)
  begin <- seconds(laps$date_start)
  end <- begin + laps$lap_duration
  # With no green release timestamp in the feed, use the leader's next lap crossing.
  release_proxy <- min(begin[laps$driver_number == 1 & begin > sc_in], na.rm = TRUE)
  intervals <- data.frame(state = c("SC", "VSC", "RED", "SC_RESTART"),
    begin = c(sc, vsc, red, restart),
    end = c(when("TRACK CLEAR", when("SAFETY CAR IN THIS LAP", sc)), red, restart, release_proxy))
  stopifnot(all(intervals$end > intervals$begin), all(head(intervals$end, -1) <= tail(intervals$begin, -1)))
  key <- function(driver, lap) paste(driver, lap, sep = "/")
  keys <- key(laps$driver_number, laps$lap_number)
  idx <- rep(seq_len(nrow(s)), s$lap_end - s$lap_start + 1L)
  sk <- key(s$driver_number[idx], unlist(Map(seq.int, s$lap_start, s$lap_end)))
  pk <- key(pit$driver_number, pit$lap_number)
  stopifnot(!anyDuplicated(keys), !anyDuplicated(sk), !anyDuplicated(pk))
  hit <- idx[match(keys, sk)]
  out <- laps[c("session_key","driver_number","lap_number","date_start","lap_duration")]
  out$stint <- s$stint_number[hit]
  out$compound <- s$compound[hit]
  out$pit_entry_record <- keys %in% pk
  out$pit_out <- as.logical(laps$is_pit_out_lap)
  out$lane_seconds <- pit$lane_duration[match(keys, pk)]
  # This is lap-level overlap. In particular a red-flag return is not a normal service stop.
  for (i in seq_len(nrow(intervals))) {
    overlap <- pmin(end, intervals$end[i]) - pmax(begin, intervals$begin[i])
    out[[paste0(tolower(intervals$state[i]), "_seconds")]] <- pmax(0, overlap)
  }
  out$pit_entry_lap_overlaps_red <- out$pit_entry_record & out$red_seconds > 0
  w <- weather[order(seconds(weather$date)), ]
  valid <- is.finite(begin)
  wi <- findInterval(begin[valid], seconds(w$date))
  stopifnot(all(wi > 0L))
  out$rain_at_lap_start <- NA_integer_
  out$rain_at_lap_start[valid] <- w$rainfall[wi]
  out$unrestricted_running <- with(out, is.finite(lap_duration) & is.finite(begin) &
    sc_seconds + vsc_seconds + red_seconds + sc_restart_seconds == 0)
  # This flag covers global interventions only. Local yellows and deleted times need separate checks.
  stopifnot(all(c("WET","INTERMEDIATE") %in% out$compound),
            all(out$compound[out$driver_number == 1 & out$lap_number == 65] == "INTERMEDIATE"),
            all(out$red_seconds[out$driver_number == 1 & out$lap_number == 65] > 2000))
  write.csv(out, "02_Data/Processed/Zandvoort_2023_conditions.csv", row.names = FALSE, na = "")
  table <- data.frame(state = intervals$state,
    start_utc = format(as.POSIXct(intervals$begin, origin = "1970-01-01", tz = "UTC"), "%H:%M:%OS3"),
    end_utc = format(as.POSIXct(intervals$end, origin = "1970-01-01", tz = "UTC"), "%H:%M:%OS3"),
    duration_s = intervals$end - intervals$begin,
    end_basis = c("track clear", "session aborted", "session started", "leader lap crossing proxy"))
  write.csv(table, "06_Outputs/Tables/Zandvoort_2023_race_states.csv", row.names = FALSE)
  out
}
