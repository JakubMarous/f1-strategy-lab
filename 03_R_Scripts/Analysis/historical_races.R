# The source manifest records the exact CSV queries and compressed cache paths.
history_inputs <- function() {
  manifest <- read.csv("02_Data/Raw/OpenF1_2023_2025/sources.csv")
  read_type <- function(endpoint, keys = NULL) {
    paths <- manifest$file[manifest$endpoint == endpoint]
    parts <- lapply(paths, function(path) {
      x <- read.csv(path, na.strings = c("", "NA"), encoding = "UTF-8")
      if (!is.null(keys)) x <- x[x$session_key %in% keys, , drop = FALSE]
      x
    })
    do.call(rbind, parts)
  }
  calendar <- read_type("sessions")
  calendar <- subset(calendar, session_name == "Race" & !as.logical(is_cancelled))
  calendar <- calendar[order(calendar$date_start), ]
  calendar$round <- ave(calendar$year, calendar$year, FUN = seq_along)
  stopifnot(!anyDuplicated(calendar$session_key), identical(as.integer(table(calendar$year)), c(22L,24L,24L)))
  endpoints <- setdiff(unique(manifest$endpoint), "sessions")
  c(list(calendar = calendar), lapply(setNames(endpoints, endpoints), read_type, keys = calendar$session_key))
}

# Link both sources through season, round and actual race car number.
jolpica_history <- function(calendar) {
  archive <- "02_Data/Raw/Jolpica/2026-11-17.zip"
  folder <- tempfile()
  dir.create(folder)
  on.exit(unlink(folder, recursive = TRUE))
  read_table <- function(name, columns) {
    member <- paste0("formula_one_", name, ".csv")
    path <- unzip(archive, files = member, exdir = folder)
    header <- names(read.csv(path, nrows = 0))
    stopifnot(all(columns %in% header))
    read.csv(path, colClasses = ifelse(header %in% columns, NA, "NULL"), encoding = "UTF-8")
  }
  seasons <- read_table("season", c("id","year"))
  rounds <- read_table("round", c("id","number","name","season_id","is_cancelled"))
  rounds$year <- seasons$year[match(rounds$season_id, seasons$id)]
  rounds <- subset(rounds, year %in% calendar$year & is_cancelled == "f")
  sessions <- subset(read_table("session", c("id","type","timestamp","round_id")), type == "R")
  races <- merge(rounds, sessions, by.x = "id", by.y = "round_id", suffixes = c("_round","_session"))
  names(races)[names(races) == "id_session"] <- "j_session"
  stopifnot("j_session" %in% names(races))
  races <- merge(calendar, races, by.x = c("year","round"), by.y = c("year","number"))
  offset <- abs(as.numeric(as.Date(races$timestamp) - as.Date(races$date_start)))
  stopifnot(nrow(races) == nrow(calendar), !anyDuplicated(races$session_key), all(offset <= 1))
  entries <- read_table("sessionentry", c("id","session_id","round_entry_id","laps_completed","position","detail"))
  entries <- subset(entries, session_id %in% races$j_session)
  cars <- read_table("roundentry", c("id","car_number"))
  entries$driver_number <- cars$car_number[match(entries$round_entry_id, cars$id)]
  entries$session_key <- races$session_key[match(entries$session_id, races$j_session)]
  pits <- read_table("pitstop", c("lap_id","session_entry_id","number","duration"))
  pits <- subset(pits, session_entry_id %in% entries$id)
  lap_ref <- read_table("lap", c("id","number","session_entry_id","time","position"))
  lap_ref <- subset(lap_ref, session_entry_id %in% entries$id)
  join <- match(pits$lap_id, lap_ref$id)
  stopifnot(!anyNA(join), all(lap_ref$session_entry_id[join] == pits$session_entry_id))
  pits$lap_number <- lap_ref$number[join]
  join <- match(pits$session_entry_id, entries$id)
  pits$driver_number <- entries$driver_number[join]
  pits$session_key <- entries$session_key[join]
  join <- match(lap_ref$session_entry_id, entries$id)
  lap_ref$session_key <- entries$session_key[join]
  lap_ref$driver_number <- entries$driver_number[join]
  lap_ref$lap_number <- lap_ref$number
  # Include only numbered, completed laps inside the classification.
  lap_ref <- lap_ref[which(lap_ref$number >= 1 & lap_ref$number <= entries$laps_completed[join]), ]
  list(entries = entries, pit = pits, races = races, laps = lap_ref)
}

build_history <- function() {
  if (.Platform$OS.type == "windows" && !l10n_info()[["UTF-8"]]) {
    previous <- Sys.getlocale("LC_CTYPE")
    Sys.setlocale("LC_CTYPE", ".UTF-8")
    on.exit(Sys.setlocale("LC_CTYPE", previous))
  }
  raw <- history_inputs()
  ref <- jolpica_history(raw$calendar)
  race <- raw$calendar[c("year","round","session_key","circuit_short_name","date_start")]
  race$grand_prix <- ref$races$name[match(race$session_key, ref$races$session_key)]
  keys <- race$session_key
  by_race <- function(x) tabulate(match(x, keys), nbins = length(keys))
  car_key <- function(x) paste(x$session_key, x$driver_number, sep = "/")
  lap_key <- function(x) paste(car_key(x), x$lap_number, sep = "/")
  l <- raw$laps[c("session_key","driver_number","lap_number","date_start","lap_duration","duration_sector_1","is_pit_out_lap")]
  residual <- with(raw$laps, lap_duration - duration_sector_2 - duration_sector_3)
  fill_sector <- is.na(l$duration_sector_1) & is.finite(residual) & residual > 0
  l$sector_1_source <- ifelse(is.finite(l$duration_sector_1), "measured", NA_character_)
  l$sector_1_source[fill_sector] <- "lap minus sectors 2 and 3"
  l$duration_sector_1[fill_sector] <- residual[fill_sector]
  l$record_source <- "OpenF1"
  l$duration_source <- ifelse(is.finite(l$lap_duration) & l$lap_duration > 0, "OpenF1", NA_character_)
  extra <- ref$laps[!lap_key(ref$laps) %in% lap_key(l), ]
  stopifnot(!anyDuplicated(lap_key(ref$laps)))
  supplement <- extra[c("session_key","driver_number","lap_number")]
  supplement$date_start <- rep(NA_character_, nrow(extra))
  supplement$lap_duration <- rep(NA_real_, nrow(extra))
  supplement$duration_sector_1 <- rep(NA_real_, nrow(extra))
  supplement$sector_1_source <- rep(NA_character_, nrow(extra))
  supplement$is_pit_out_lap <- rep(NA, nrow(extra))
  supplement$record_source <- rep("Jolpica", nrow(extra))
  supplement$duration_source <- rep(NA_character_, nrow(extra))
  l <- rbind(l, supplement)
  j <- match(lap_key(l), lap_key(ref$laps))
  l$position_lap_end_jolpica <- ref$laps$position[j]
  fill <- which(is.na(l$duration_source) & !is.na(ref$laps$time[j]) & nzchar(ref$laps$time[j]))
  duration <- vapply(strsplit(ref$laps$time[j[fill]], ":", fixed = TRUE), function(hms) {
    stopifnot(length(hms) == 3)
    sum(as.numeric(hms) * c(3600,60,1))
  }, numeric(1))
  stopifnot(all(is.finite(duration) & duration > 0))
  l$lap_duration[fill] <- duration
  l$duration_source[fill] <- "Jolpica"
  l <- l[order(l$session_key,l$driver_number,l$lap_number), ]
  stopifnot(!anyDuplicated(lap_key(l)), !anyNA(l$lap_number))
  s <- raw$stints
  span <- s$lap_end - s$lap_start + 1L
  valid_stint <- is.finite(span) & span > 0 & s$lap_start >= 1
  i <- rep(which(valid_stint), span[valid_stint])
  fit <- s[i, ]
  fit$lap_number <- fit$lap_start + sequence(span[valid_stint]) - 1L
  sk <- lap_key(fit)
  lk <- lap_key(l)
  st <- match(lk, sk)
  ambiguous <- lk %in% sk[duplicated(sk)]
  st[ambiguous] <- NA
  l$stint_match <- ifelse(ambiguous, "overlap", ifelse(is.na(st), "missing", "unique"))
  l$compound <- fit$compound[st]
  l$stint <- fit$stint_number[st]
  l$tyre_age_at_lap_start <- fit$tyre_age_at_start[st] + l$lap_number - fit$lap_start[st]
  l$driver <- raw$drivers$name_acronym[match(car_key(l), car_key(raw$drivers))]
  pit <- raw$pit
  fallback <- setdiff(keys, pit$session_key)
  reference_pit <- ref$pit[ref$pit$session_key %in% fallback, ]
  stopifnot(all(fallback %in% reference_pit$session_key))
  pit$source <- "OpenF1"
  reference_pit$source <- rep("Jolpica", nrow(reference_pit))
  pit_cols <- c("session_key","driver_number","lap_number","source")
  p <- rbind(pit[pit_cols], reference_pit[pit_cols])
  p$lane_seconds_openf1 <- c(pit$lane_duration, rep(NA_real_, nrow(reference_pit)))
  p$pit_record_utc <- c(as.character(pit$date), rep(NA_character_, nrow(reference_pit)))
  p$matches_timing_lap <- lap_key(p) %in% lk
  l$pit_records <- as.integer(table(factor(lap_key(p), levels = lk)))
  l <- race_tyre_family(l)
  l$pit_source <- ifelse(l$session_key %in% fallback, "Jolpica", "OpenF1")
  weather <- raw$weather
  utc <- function(x) as.numeric(as.POSIXct(x, format = "%Y-%m-%d %H:%M:%OS", tz = "UTC"))
  l$rain_at_lap_start <- NA_integer_
  for (key in keys) {
    w <- weather[weather$session_key == key, ]
    w <- w[order(utc(w$date)), ]
    ix <- which(l$session_key == key & !is.na(l$date_start))
    t <- utc(l$date_start[ix])
    obs <- findInterval(t, utc(w$date))
    # Weather samples are normally one minute apart. Flag stale samples as missing.
    valid <- obs > 0 & t - utc(w$date)[pmax(obs, 1)] <= 120
    l$rain_at_lap_start[ix[valid]] <- w$rainfall[obs[valid]]
  }
  results <- raw$session_result
  official <- ref$entries
  stopifnot(!anyDuplicated(car_key(results)), !anyDuplicated(car_key(official)))
  audit <- merge(official[c("session_key","driver_number","detail","laps_completed","position")],
                 results[c("session_key","driver_number","number_of_laps","position")],
                 by = c("session_key","driver_number"), all = TRUE, suffixes = c("_jolpica","_openf1"))
  counts <- table(car_key(raw$laps))
  audit$timing_rows <- as.integer(counts[car_key(audit)])
  audit$timing_rows[is.na(audit$timing_rows)] <- 0L
  audit$timing_minus_classified <- audit$timing_rows - audit$laps_completed
  final_counts <- table(car_key(l))
  audit$combined_rows <- as.integer(final_counts[car_key(audit)])
  audit$combined_rows[is.na(audit$combined_rows)] <- 0L
  audit$laps_agree <- with(audit, number_of_laps == laps_completed)
  audit$position_agrees <- with(audit, position_jolpica == position_openf1)
  race$lap_records <- by_race(l$session_key)
  race$openf1_lap_records <- by_race(raw$laps$session_key)
  race$supplemental_laps <- by_race(extra$session_key)
  race$jolpica_durations <- by_race(l$session_key[l$duration_source %in% "Jolpica"])
  race$timed_records <- by_race(l$session_key[is.finite(l$lap_duration) & l$lap_duration > 0])
  race$stints <- by_race(s$session_key)
  race$stints_without_valid_range <- by_race(s$session_key[!valid_stint])
  race$unresolved_stint_laps <- by_race(l$session_key[l$stint_match != "unique"])
  race$source_intermediate_laps <- by_race(l$session_key[l$compound %in% "INTERMEDIATE"])
  race$source_wet_laps <- by_race(l$session_key[l$compound %in% "WET"])
  race$intermediate_laps <- by_race(l$session_key[l$tyre_family %in% "INTERMEDIATE"])
  race$wet_laps <- by_race(l$session_key[l$tyre_family %in% "WET"])
  race$pit_records <- by_race(p$session_key)
  race$pit_source <- ifelse(keys %in% fallback, "Jolpica", "OpenF1")
  race$jolpica_pit_records <- by_race(ref$pit$session_key)
  reference_keys <- ref$pit[ref$pit$session_key %in% pit$session_key, ]
  # Include multiplicity in the comparison if a car has two records on one lap.
  stopifnot(identical(sort(lap_key(pit)), sort(lap_key(reference_keys))))
  race$pit_records_without_lap <- by_race(p$session_key[!lap_key(p) %in% lk])
  rc <- raw$race_control
  messages <- c(sc_deploy = "SAFETY CAR DEPLOYED", vsc_deploy = "VIRTUAL SAFETY CAR DEPLOYED", red_flag = "RED FLAG")
  for (name in names(messages)) race[[name]] <- by_race(rc$session_key[trimws(rc$message) %in% messages[[name]]])
  event_filter <- rc$category %in% c("SafetyCar","SessionStatus") |
    trimws(rc$message) %in% c(unname(messages), "TRACK CLEAR","ROLLING START","STANDING START",
                              "STARTING PROCEDURE SUSPENDED","CHEQUERED FLAG") |
    grepl("^(RACE WILL (START|RESUME)|FORMATION LAP WILL|SAFETY CAR WILL ENTER PITS)", rc$message)
  events <- rc[event_filter, c("session_key","date","lap_number","category","flag","scope","message")]
  # A UTC offset can follow either whole or fractional seconds. Sorting the
  # strings can reverse two messages in the same second in some locales.
  event_time <- utc(events$date)
  stopifnot(!anyNA(event_time))
  events <- events[order(events$session_key, event_time), ]
  race$weather_samples <- by_race(weather$session_key)
  race$race_control_messages <- by_race(rc$session_key)
  race$openf1_results <- by_race(results$session_key)
  race$jolpica_entries <- by_race(official$session_key)
  stopifnot(all(race$lap_records > 0 & race$stints > 0 & race$weather_samples > 0 &
                  race$race_control_messages > 0 & race$openf1_results > 0 & race$jolpica_entries > 0),
            sum(l$pit_records) + sum(race$pit_records_without_lap) == nrow(p))
  save_csv <- function(x, path) write.csv(x, path, row.names = FALSE, na = "", fileEncoding = "UTF-8")
  save_csv(race, "06_Outputs/Tables/Historical_race_summary.csv")
  save_csv(audit, "06_Outputs/Tables/Historical_classification_audit.csv")
  save_csv(l, "02_Data/Processed/Historical_driver_laps.csv")
  save_csv(p, "02_Data/Processed/Historical_pit_records.csv")
  save_csv(events, "02_Data/Processed/Historical_race_control_events.csv")
  historical_wet_chart(race)
  invisible(race)
}

historical_wet_chart <- function(race) {
  wet <- subset(race, intermediate_laps + wet_laps > 0)
  wet <- wet[order(wet$year, wet$round, decreasing = TRUE), ]
  png("06_Outputs/Charts/Historical_wet_tyres.png", width = 1450, height = 750, res = 125)
  on.exit(dev.off())
  par(mfrow = c(1,2), oma = c(2,0,3,1), mar = c(4,11,2,2))
  values <- list(Intermediate = wet$intermediate_laps, `Full wet` = wet$wet_laps)
  labels <- paste(wet$year, sub(" Grand Prix$", "", wet$grand_prix))
  for (i in seq_along(values)) {
    x <- values[[i]]
    y <- barplot(x, horiz = TRUE, names.arg = labels, las = 1, border = NA,
                 col = c("#24744C","#265F9D")[i], xlim = c(0, max(x) * 1.17),
                 main = names(values)[i], xlab = "Driver-lap records")
    text(x, y, labels = x, pos = 4, cex = 0.85)
  }
  mtext("Wet-weather tyre use across the field, 2023-2025", side = 3, outer = TRUE, font = 2)
  mtext("Races with an observed intermediate or full-wet lap. Each panel has its own scale.",
        side = 1, outer = TRUE, cex = 0.85)
}
