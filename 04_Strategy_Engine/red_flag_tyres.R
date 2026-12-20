# The two reviews apply to individual suspensions. A session can have several.
red_flag_tyres <- function(history, out = "06_Outputs/Tables") {
  if (!l10n_info()[["UTF-8"]]) {
    previous <- Sys.getlocale("LC_CTYPE")
    locale <- switch(Sys.info()[["sysname"]], Windows = ".UTF-8", Darwin = "UTF-8", "C.UTF-8")
    stopifnot(nzchar(Sys.setlocale("LC_CTYPE", locale)))
    on.exit(Sys.setlocale("LC_CTYPE", previous))
  }
  intervals <- read.csv(file.path(out, "Historical_interventions.csv"))
  red <- subset(intervals, state == "RED", select = c(session_key, start_utc, end_utc, duration_s))
  red <- merge(red, history[c("session_key", "year", "grand_prix")], by = "session_key")
  red <- red[order(red$start_utc), ]
  red$rule_review <- "pending"
  red$restart_procedure <- red$required_compound <- NA_character_
  red$actual_restarters <- NA_integer_
  manifest <- read.csv("02_Data/Raw/OpenF1_2023_2025/sources.csv")
  choices <- list()
  for (key in c(9149L, 9523L)) {
    idx <- which(red$session_key == key)
    stopifnot(length(idx) == 1L)
    archived <- function(endpoint) {
      path <- manifest$file[manifest$year == red$year[idx] & manifest$endpoint == endpoint]
      stopifnot(length(path) == 1L)
      x <- read.csv(path, encoding = "UTF-8")
      x[x$session_key == key, ]
    }
    rc <- archived("race_control")
    t <- race_seconds(rc$date)
    messages <- trimws(rc$message[t >= race_seconds(red$start_utc[idx]) & t < race_seconds(red$end_utc[idx])])
    order_msg <- grep("^ORDER FOR RESTART:", messages, value = TRUE)
    stopifnot(length(order_msg) >= 1L)
    listed <- as.integer(strsplit(sub("^ORDER FOR RESTART: ", "", tail(order_msg, 1)), ",")[[1]])
    stints <- archived("stints")
    drivers <- archived("drivers")
    monaco <- key == 9523L
    procedure <- if (monaco) "STANDING" else "ROLLING"
    stopifnot(any(grepl(paste0("RACE WILL RESUME.*", procedure, " START PROCEDURE"), messages)))
    mandate <- NA_character_
    if (!monaco) {
      stopifnot("USE OF INTERMEDIATE TYRES IS MANDATORY" %in% messages)
      mandate <- "INTERMEDIATE"
    }
    # Monaco's first start and restart both carry lap 1. In Zandvoort
    # the 17 restart stints begin on lap 65, including the lapped cars.
    restart <- if (monaco) subset(stints, stint_number == 2L) else subset(stints, lap_start == 65L)
    stopifnot(!anyDuplicated(restart$driver_number), all(restart$driver_number %in% listed))
    next_stint <- match(paste(restart$driver_number, restart$stint_number + 1L),
                        paste(stints$driver_number, stints$stint_number))
    red$rule_review[idx] <- "reviewed"
    red$restart_procedure[idx] <- procedure
    red$required_compound[idx] <- mandate
    red$actual_restarters[idx] <- nrow(restart)
    opening <- subset(stints, stint_number == 1L)
    opening <- opening$compound[match(restart$driver_number, opening$driver_number)]
    stopifnot(!anyNA(opening))
    # Independent checks from the published race reports, including the car
    # named in the Monaco restart order which did not actually resume.
    if (monaco) {
      stopifnot(setequal(restart$driver_number, setdiff(listed, 31L)), nrow(restart) == 16L,
                identical(restart$driver_number[restart$compound == opening], 2L))
    } else {
      stopifnot(setequal(restart$driver_number, listed), nrow(restart) == 17L,
                all(restart$compound == mandate))
    }
    candidates <- c("SOFT", "MEDIUM", "HARD")
    if (!monaco) candidates <- c(candidates, "INTERMEDIATE", "WET")
    car <- rep(seq_len(nrow(restart)), each = length(candidates))
    candidate <- rep(candidates, nrow(restart))
    number <- restart$driver_number[car]
    actual <- candidate == restart$compound[car]
    permitted <- if (monaco) rep(TRUE, length(car)) else candidate == mandate
    # Minimum evidence for an available set. The actual restart verifies a
    # usable set retrospectively. A pre-race allocation supplies a separate
    # lower bound for Monaco drivers eliminated before Q3 who started on slicks other than soft.
    supply <- rep("unverified", length(car))
    if (monaco) {
      pre_q3 <- c(31L, 27L, 3L, 18L, 20L, 14L, 2L, 11L, 77L, 24L)
      supply[candidate == "SOFT" & number %in% pre_q3 & opening[car] != "SOFT"] <- "unused soft in pre-race allocation"
    }
    supply[actual] <- "observed at restart"
    outcome <- ifelse(!permitted, "excluded by restart instruction",
                      ifelse(supply == "unverified", "conditional on usable set", "supported"))
    further <- rep(NA_integer_, length(car))
    if (monaco) {
      # Each starter already used a nominated mandatory compound (C3 or C4).
      stopifnot(all(opening %in% c("HARD", "MEDIUM")))
      further <- as.integer(candidate == opening[car])
    } else {
      further[permitted] <- 0L
    }
    choices[[as.character(key)]] <- data.frame(session_key = key, grand_prix = red$grand_prix[idx],
      driver_number = number, driver = drivers$name_acronym[match(number, drivers$driver_number)],
      opening_compound = opening[car], observed_restart_compound = restart$compound[car],
      candidate_compound = candidate, observed = actual, set_evidence = supply,
      restart_assessment = outcome, min_further_changes_for_tyre_rule = further,
      next_observed_stint_lap = ifelse(actual, stints$lap_start[next_stint[car]], NA_integer_),
      next_observed_compound = ifelse(actual, stints$compound[next_stint[car]], NA_character_))
  }
  choices <- do.call(rbind, choices)
  choices <- choices[order(choices$session_key, choices$driver_number), ]
  stopifnot(!anyNA(choices$driver), all(choices$restart_assessment[choices$observed] == "supported"))
  write.csv(red, file.path(out, "Red_flag_suspensions.csv"), row.names = FALSE, na = "", fileEncoding = "UTF-8")
  write.csv(choices, file.path(out, "Restart_tyre_choices.csv"), row.names = FALSE, na = "", fileEncoding = "UTF-8")
  invisible(list(suspensions = red, choices = choices))
}
