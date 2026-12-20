# Absolute UTC seconds preserve fractional OpenF1 timestamps on all platforms.
race_seconds <- function(x) as.numeric(as.POSIXct(x, format = "%Y-%m-%d %H:%M:%OS", tz = "UTC"))

race_intervals <- function(events, laps) {
  events$t <- race_seconds(events$date)
  events <- events[order(events$t), ]
  events$message <- trimws(events$message)
  start <- min(events$t[events$message == "SESSION STARTED"])
  finish <- min(events$t[events$message %in% c("CHEQUERED FLAG", "SESSION FINISHED")])
  stopifnot(is.finite(start), is.finite(finish), finish > start)
  events <- events[events$t < finish, ]
  # For paired red/abort messages use the more precise session-status timestamp.
  abort <- events$t[events$message == "SESSION ABORTED"]
  paired <- vapply(events$t, function(t) any(abs(t - abort) <= 2), logical(1))
  events <- events[!(events$message == "RED FLAG" & paired), ]
  state <- "GREEN"
  begin <- NA_real_
  basis <- ""
  release <- Inf
  announced <- FALSE
  rows <- list()
  change <- function(next_state, t, reason) {
    if (state == next_state) return()
    if (state != "GREEN" && t > begin) {
      rows[[length(rows) + 1L]] <<- data.frame(session_key = laps$session_key[1], state,
        start_s = begin, end_s = t, start_basis = basis, end_basis = reason)
    }
    state <<- next_state
    begin <<- t
    basis <<- reason
    release <<- Inf
    announced <<- FALSE
  }
  first <- min(laps$begin, na.rm = TRUE)
  first_red <- events$t[events$message %in% c("RED FLAG","SESSION ABORTED") & events$t < start]
  first_known <- min(c(start, first_red))
  if (first < first_known) {
    change("UNKNOWN", first, "timing before race start")
    change("GREEN", first_known, "start of race-control coverage")
  }
  crossing <- function(t, lap) {
    hits <- laps$begin[laps$lap_number == lap + 1L & is.finite(laps$begin) & laps$begin > t]
    if (length(hits)) min(hits) else Inf
  }
  for (i in seq_len(nrow(events))) {
    msg <- events$message[i]
    t <- events$t[i]
    lap <- events$lap_number[i]
    if (release <= t) change("GREEN", release, "first observed field crossing proxy")
    if (msg %in% c("RED FLAG","SESSION ABORTED")) change("RED", t, msg)
    if (msg == "SESSION STARTED" && state == "RED") {
      last_red <- begin
      change("RESTART", t, msg)
      # Some restarts lack an explicit release. Cover the restart lap conservatively.
      instructions <- events$message[events$t < t & events$t >= last_red]
      next_suspension <- events$t[events$t > t & events$message %in% c("RED FLAG","SESSION ABORTED")]
      horizon <- min(c(finish, next_suspension))
      has_release <- any(events$t > t & events$t < horizon & events$message == "STANDING START")
      if (any(grepl("STANDING START PROCEDURE", instructions)) && !has_release) release <- crossing(t, lap)
    }
    if (msg %in% c("ROLLING START","STANDING START","SAFETY CAR WILL ENTER PITS: ROLLING START PROCEDURE") &&
        state == "RESTART") release <- crossing(t, lap)
    if (msg == "SAFETY CAR DEPLOYED") change("SC", t, msg)
    if (msg == "VIRTUAL SAFETY CAR DEPLOYED") change("VSC", t, msg)
    if ((state == "SC" && msg == "SAFETY CAR IN THIS LAP") ||
        (state == "VSC" && msg == "VIRTUAL SAFETY CAR ENDING")) announced <- TRUE
    if (msg == "TRACK CLEAR" && announced && events$scope[i] %in% "Track") change("GREEN", t, msg)
  }
  if (release < finish) change("GREEN", release, "first observed field crossing proxy")
  if (state != "GREEN") {
    change("UNKNOWN", finish, "winner finish under intervention")
    change("GREEN", max(c(finish, laps$end), na.rm = TRUE) + 1, "end of timing coverage")
  }
  do.call(rbind, rows)
}

lap_conditions <- function(laps, events) {
  laps$begin <- race_seconds(laps$date_start)
  laps$end <- laps$begin + laps$lap_duration
  keys <- unique(laps$session_key)
  intervals <- do.call(rbind, lapply(keys, function(k)
    race_intervals(events[events$session_key == k, ], laps[laps$session_key == k, ])))
  states <- c("SC","VSC","RED","RESTART","UNKNOWN")
  ok <- is.finite(laps$begin) & is.finite(laps$end) & laps$lap_duration > 0
  sec <- matrix(0, nrow(laps), length(states), dimnames = list(NULL, states))
  sec[!ok, ] <- NA_real_
  for (i in seq_len(nrow(intervals))) {
    r <- intervals[i, ]
    ix <- which(laps$session_key == r$session_key & ok & laps$begin < r$end_s & laps$end > r$start_s)
    sec[ix, r$state] <- sec[ix, r$state] + pmin(laps$end[ix], r$end_s) - pmax(laps$begin[ix], r$start_s)
  }
  stopifnot(all(rowSums(sec[ok, , drop = FALSE]) <= laps$lap_duration[ok] + 1e-5))
  list(laps = cbind(laps, as.data.frame(sec)), intervals = intervals)
}
