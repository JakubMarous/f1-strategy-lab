dashboard_data <- function(root) {
  read_data <- function(name, folder = "06_Outputs/Tables") {
    path <- file.path(root, folder, paste0(name, ".csv"))
    if (!file.exists(path)) stop("Missing ", name, ". Run main.R from the project root.")
    read.csv(path, encoding = "UTF-8", na.strings = c("", "NA"))
  }
  races <- read_data("Historical_race_summary")
  laps <- read_data("Historical_driver_laps", "02_Data/Processed")
  laps <- laps[order(laps$session_key, laps$driver_number, laps$lap_number), ]
  audit <- read_data("Historical_classification_audit")
  keys <- c("session_key", "driver_number")
  drivers <- merge(audit[c(keys, "position_jolpica", "laps_completed", "detail")],
                   unique(laps[c(keys, "driver")]), by = keys, all = TRUE)
  drivers <- drivers[order(drivers$session_key, drivers$position_jolpica, drivers$driver_number), ]
  # Corrected families can identify a slick without establishing the exact compound.
  tyre <- ifelse(laps$tyre_family == "SLICK" & laps$compound %in% c("SOFT","MEDIUM","HARD"),
                 laps$compound, laps$tyre_family)
  tyre[is.na(tyre)] <- "UNKNOWN"
  following <- seq.int(2L, nrow(laps))
  prior <- following - 1L
  first <- c(1L, following[laps$session_key[following] != laps$session_key[prior] |
    laps$driver_number[following] != laps$driver_number[prior] |
    laps$lap_number[following] != laps$lap_number[prior] + 1L | tyre[following] != tyre[prior]])
  last <- c(first[-1L] - 1L, nrow(laps))
  runs <- data.frame(laps[first, keys], tyre = tyre[first],
                     from = laps$lap_number[first], to = laps$lap_number[last])
  intervals <- read_data("Historical_interventions")
  stops <- read_data("Historical_pit_records", "02_Data/Processed")
  list(races = races[c("session_key", "year", "round", "grand_prix", "circuit_short_name",
                        "lap_records", "pit_records", "intermediate_laps", "wet_laps")],
       simTracks = read_data("Simulator_circuits"), simDrivers = read_data("Simulator_drivers"),
       drivers = drivers, runs = runs, stops = stops[c(keys, "lap_number")],
       intervals = intervals[c("session_key", "state", "start_utc", "duration_s", "end_basis")])
}

# All values are plain text. Reject embedded delimiters before writing inline TSV.
dashboard_tsv <- function(x) {
  columns <- lapply(x, function(col) {
    col <- as.character(col)
    col[is.na(col)] <- ""
    stopifnot(!any(grepl("[\t\r\n<]", col)))
    col
  })
  lines <- if (nrow(x)) do.call(paste, c(unname(columns), sep = "\t")) else character()
  paste(c(paste(names(x), collapse = "\t"), lines), collapse = "\n")
}

race_tables <- c("drivers", "runs", "stops", "intervals")

dashboard_markup <- function(folder, tables) {
  asset <- function(name) paste(readLines(file.path(folder, name), encoding = "UTF-8", warn = FALSE), collapse = "\n")
  blocks <- vapply(names(tables), function(name) {
    sprintf('<script type="text/plain" id="data-%s">%s</script>', name, dashboard_tsv(tables[[name]]))
  }, character(1))
  layout <- sub("<!-- simulator -->", asset("simulator.html"), asset("layout.html"), fixed = TRUE)
  scripts <- c(asset("../04_Strategy_Engine/race_simulator.js"), asset("simulator.js"), asset("dashboard.js"))
  paste(c(paste0("<style>", asset("style.css"), "</style>"), layout,
          blocks, paste0("<script>", scripts, "</script>")), collapse = "\n")
}

export_dashboard <- function(root = ".", destination = file.path(root, "05_Shiny_App", "F1_Strategy_Lab.html")) {
  folder <- file.path(root, "05_Shiny_App")
  html <- dashboard_markup(folder, dashboard_data(root))
  page <- paste0('<!doctype html><html lang="en"><head><meta charset="utf-8">',
    '<meta name="viewport" content="width=device-width, initial-scale=1"><title>F1 Strategy Lab</title>',
    '</head><body>', html, '</body></html>')
  writeLines(enc2utf8(page), destination, useBytes = TRUE)
}
