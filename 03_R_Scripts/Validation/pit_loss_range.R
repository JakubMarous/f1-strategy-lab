# From project root: Rscript 03_R_Scripts/Validation/pit_loss_range.R
source("03_R_Scripts/Models/simulator_profiles.R")
source("03_R_Scripts/Validation/dry_finishers.R")
tables <- "06_Outputs/Tables"
archive <- read.csv(file.path(tables, "Historical_race_summary.csv"))
eligible <- subset(archive, sc_deploy == 0 & vsc_deploy == 0 & red_flag == 0 &
                     intermediate_laps == 0 & wet_laps == 0)
laps <- read.csv("02_Data/Processed/Historical_driver_laps.csv")
audit <- read.csv(file.path(tables, "Historical_classification_audit.csv"))
drivers <- dry_finishers(laps, eligible, audit)
node <- Sys.which("node")
if (!nzchar(node)) node <- file.path(Sys.getenv("ProgramFiles"), "RStudio/resources/app/bin/node/node.exe")
if (!file.exists(node)) stop("Install Node.js or use the Node executable included with RStudio.")

score_season <- function(test_year) {
  tracks <- build_simulator_profiles(training_end = test_year - 1L)
  test <- subset(drivers, year == test_year & circuit %in% tracks$circuit)
  missing <- setdiff(eligible$circuit_short_name[eligible$year == test_year], unique(test$circuit))
  if (length(missing)) message(test_year, " races without a scored field: ", paste(missing, collapse = ", "))
  keys <- c("circuit", "laps", "start")
  inputs <- c(tempfile(), tempfile())
  on.exit(unlink(inputs))
  write.table(tracks, inputs[1], sep = "\t", quote = FALSE, row.names = FALSE)
  write.table(unique(test[keys]), inputs[2], sep = "\t", quote = FALSE, row.names = FALSE)
  stdout <- system2(node, c("03_R_Scripts/Validation/heldout_plans.cjs", shQuote(inputs), "--pit-range"),
                    stdout = TRUE)
  stopifnot(is.null(attr(stdout, "status")))
  forecasts <- read.delim(text = paste(stdout, collapse = "\n"))
  test <- merge(test, forecasts, by = keys)
  test <- merge(test, tracks[c("circuit", "green_pits", "green_pit_races", "green_p25_s", "green_p75_s")],
                by = "circuit")
  test$close <- with(test, !is.na(green_p25_s) & tyre_gain_s >= green_p25_s & tyre_gain_s <= green_p75_s)
  # Prior years only. Give each race the same weight irrespective of finishing field size.
  prior <- subset(drivers, year < test_year)
  race_share <- aggregate(cbind(cars = rep(1, nrow(prior)), one = prior$actual_stops == 1,
                                two = prior$actual_stops == 2) ~ session_key + circuit + laps, prior, sum)
  supported <- subset(race_share, cars >= 3)
  shares <- aggregate(cbind(one = one / cars, two = two / cars) ~ circuit + laps, supported, mean)
  counts <- aggregate(session_key ~ circuit + laps, supported, length)
  names(counts)[3] <- "history_races"
  history <- merge(shares, counts, by = c("circuit", "laps"))
  test <- merge(test, history, by = c("circuit", "laps"), all.x = TRUE)
  test$history_races[is.na(test$history_races)] <- 0L
  test$historical_majority <- with(test, ifelse(one > .5, 1L, ifelse(two > .5, 2L, NA_integer_)))
  use <- with(test, model_stops %in% 1:2 & close & !is.na(historical_majority))
  test$history_rule_stops <- test$model_stops
  test$history_rule_stops[use] <- test$historical_majority[use]
  stopifnot(nrow(test) == sum(drivers$year == test_year & drivers$circuit %in% tracks$circuit),
            !anyDuplicated(test[c("session_key", "driver")]), all(is.finite(test$tyre_gain_s)))
  test
}

scored <- do.call(rbind, lapply(2024:2025, score_season))
original <- read.csv(file.path(tables, "Simulator_2025_heldout_stops.csv"))
check <- merge(subset(scored, year == 2025), original, by = c("circuit", "driver"))
stopifnot(nrow(check) == nrow(original), nrow(check) == sum(scored$year == 2025),
          all(check$model_stops.x == check$model_stops.y & check$actual_stops.x == check$actual_stops.y))
scored <- scored[order(scored$year, scored$circuit, scored$start, scored$driver), ]
write.csv(scored, file.path(tables, "Simulator_pit_loss_replay.csv"), row.names = FALSE, na = "")
summary_by <- function(groups) {
  totals <- data.frame(drivers = 1L, close = scored$close,
                       switched = with(scored, model_stops != history_rule_stops),
                       model = with(scored, model_stops == actual_stops),
                       history_rule = with(scored, history_rule_stops == actual_stops),
                       always_one = scored$actual_stops == 1)
  aggregate(totals, scored[groups], sum)
}
print(summary_by(c("year", "circuit")), row.names = FALSE)
print(summary_by("year"), row.names = FALSE)
