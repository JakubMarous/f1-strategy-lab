# Complete slick histories for lead-lap finishers in the supplied races.
dry_finishers <- function(laps, races, audit) {
  leaders <- subset(audit, detail == "Finished" & session_key %in% races$session_key)
  cars <- merge(laps, leaders[c("session_key", "driver_number", "laps_completed")],
                by = c("session_key", "driver_number"))
  histories <- split(cars, interaction(cars$session_key, cars$driver_number, drop = TRUE))
  do.call(rbind, lapply(histories, function(car) {
    car <- car[order(car$lap_number), ]
    if (!identical(car$lap_number, seq_len(car$laps_completed[1])) || anyNA(car$stint) ||
        !all(car$tyre_family %in% "SLICK") || !car$compound[1] %in% c("SOFT","MEDIUM","HARD")) return(NULL)
    event <- races[match(car$session_key[1], races$session_key), ]
    data.frame(year = event$year, session_key = event$session_key, circuit = event$circuit_short_name,
               driver = car$driver[1], laps = nrow(car), start = car$compound[1],
               actual_stops = length(unique(car$stint)) - 1L)
  }))
}
