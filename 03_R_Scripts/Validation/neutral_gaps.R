# From project root: Rscript 03_R_Scripts/Validation/neutral_gaps.R
# A gap is the crossing time of the following car minus that of the leading car.
tables <- "06_Outputs/Tables"
races <- read.csv(file.path(tables, "Historical_race_summary.csv"))
laps <- read.csv("02_Data/Processed/Historical_driver_laps.csv")
phases <- read.csv("02_Data/Processed/Historical_lap_conditions.csv")
keys <- c("session_key", "driver_number", "lap_number")
stopifnot(!anyDuplicated(laps[keys]), !anyDuplicated(phases[keys]))
previous <- laps[c(keys, "position_lap_end_jolpica")]
previous$lap_number <- previous$lap_number + 1L
names(previous)[4] <- "position_before"
timing <- merge(merge(laps, phases, by = keys), previous, by = keys)
timing <- subset(timing, lap_number > 1 & pit_records == 0 & is_pit_out_lap == "False" &
                   duration_source == "OpenF1" & is.finite(lap_duration) & lap_duration > 0 &
                   tyre_family == "SLICK" & rain_at_lap_start == 0 & is.finite(position_before) &
                   green_s + red_s + restart_s + unknown_s < .001)
timing$flag <- with(timing, ifelse(sc_s > 0 & vsc_s == 0, "SC",
                                   ifelse(vsc_s > 0 & sc_s == 0, "VSC", NA)))
timing <- subset(timing, !is.na(flag) & abs(sc_s + vsc_s - lap_duration) <= .1)
timing$begin <- as.numeric(as.POSIXct(timing$date_start, format = "%Y-%m-%d %H:%M:%OS", tz = "UTC"))
timing$end <- timing$begin + timing$lap_duration
# Pair by the independently recorded order at the start. Keep overtakes in the outcome.
ahead <- timing[c("session_key", "lap_number", "flag", "position_before", "driver", "begin", "end")]
ahead$position_before <- ahead$position_before + 1L
pairs <- merge(timing, ahead, by = c("session_key", "lap_number", "flag", "position_before"),
               suffixes = c("_behind", "_ahead"))
pairs$gap_start_s <- pairs$begin_behind - pairs$begin_ahead
pairs$gap_end_s <- pairs$end_behind - pairs$end_ahead
pairs <- subset(pairs, is.finite(gap_end_s) & gap_start_s > 0 & begin_behind < end_ahead)
pairs$year <- races$year[match(pairs$session_key, races$session_key)]
pairs$circuit <- races$circuit_short_name[match(pairs$session_key, races$session_key)]
stopifnot(!anyDuplicated(pairs[c("session_key", "lap_number", "position_before")]))

# Candidate: predict the next signed gap from the opening gap with a nonnegative
# intercept and slope in [0, 1]. Each race gets equal weight in the absolute-error fit.
fit_sc <- function(history) {
  weights <- 1 / ave(history$gap_end_s, history$session_key, FUN = length)
  objective <- function(persistence) {
    residual <- history$gap_end_s - persistence * history$gap_start_s
    order_r <- order(residual)
    median_r <- residual[order_r][which(cumsum(weights[order_r]) >= sum(weights)/2)[1]]
    intercept <- max(0, median_r)
    c(loss = sum(weights * abs(residual - intercept)), intercept = intercept)
  }
  opt <- optimize(function(p) objective(p)[1], c(0, 1))
  slopes <- c(0, opt$minimum, 1)
  slope <- slopes[which.min(vapply(slopes, function(p) objective(p)[1], numeric(1)))]
  c(intercept = unname(objective(slope)[2]), slope = slope)
}
pairs$sc_rule_s <- with(pairs, pmin(gap_start_s, .7 + .45 * gap_start_s))
pairs$current_s <- with(pairs, ifelse(flag == "SC", sc_rule_s, gap_start_s))
pairs$candidate_s <- NA_real_
for (year in 2024:2025) {
  training <- pairs[pairs$year < year & pairs$flag == "SC", ]
  b <- fit_sc(training)
  i <- which(pairs$year == year & pairs$flag == "SC")
  pairs$candidate_s[i] <- b[1] + b[2] * pairs$gap_start_s[i]
  cat("SC fit through", year-1L, "intercept", b[1], "slope", b[2], "\n")
}
test <- subset(pairs, year >= 2024)
stopifnot(all(is.finite(test$gap_end_s)), all(is.finite(test$current_s)),
          all(is.finite(test$candidate_s[test$flag == "SC"])))
score <- function(x) {
  err <- function(pred) mean(abs(pred - x$gap_end_s))
  c(pairs = nrow(x), races = length(unique(x$session_key)), keep = err(x$gap_start_s),
    current = err(x$current_s), sc_rule = err(x$sc_rule_s), fitted = err(x$candidate_s))
}
print(t(sapply(split(test, interaction(test$year, test$flag, drop = TRUE)), score)))
sc <- subset(test, flag == "SC")
sc$start_band <- ifelse(sc$gap_start_s <= 10, "up to 10 s", "over 10 s")
print(t(sapply(split(sc, interaction(sc$year, sc$start_band)), score)))
race_errors <- aggregate(cbind(held_s = abs(gap_end_s - gap_start_s),
  current_s = abs(gap_end_s - current_s), candidate_s = abs(gap_end_s - candidate_s)) ~
  year + session_key, sc, mean)
print(aggregate(cbind(held_s, current_s, candidate_s) ~ year, race_errors, mean))
columns <- c("year", "session_key", "circuit", "lap_number", "flag", "driver_ahead", "driver_behind",
             "position_before", "gap_start_s", "gap_end_s", "current_s", "sc_rule_s", "candidate_s")
seconds <- c("gap_start_s", "gap_end_s", "current_s", "sc_rule_s", "candidate_s")
test[seconds] <- lapply(test[seconds], round, digits = 3)
write.csv(test[order(test$year, test$session_key, test$lap_number, test$position_before), columns],
          file.path(tables, "Simulator_neutral_gaps.csv"), row.names = FALSE, na = "")
