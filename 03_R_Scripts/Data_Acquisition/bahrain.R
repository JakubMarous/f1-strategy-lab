# Reuse archived responses for offline runs. Only fetch missing inputs.
read_openf1_csv <- function(endpoint, query, folder, session_key) {
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
  path <- file.path(folder, paste0(endpoint, ".csv"))
  url <- paste0("https://api.openf1.org/v1/", endpoint, "?", query, "&csv=true")
  if (!file.exists(path)) {
    tmp <- tempfile(tmpdir = folder)
    on.exit(unlink(tmp))
    download.file(url, tmp, mode = "wb", quiet = TRUE)
    candidate <- read.csv(tmp)
    if (!nrow(candidate) || !all(candidate$session_key == session_key) ||
        !"session_key" %in% names(candidate)) stop("Unexpected response from ", url)
    if (!file.rename(tmp, path)) stop("Unable to save ", path)
  }
  value <- read.csv(path, stringsAsFactors = FALSE)
  stopifnot(nrow(value) > 0L, "session_key" %in% names(value), all(value$session_key == session_key))
  value
}

read_pilot_data <- function() {
  folder <- "02_Data/Raw/Bahrain_2024"
  session <- read_openf1_csv("sessions", "year=2024&country_name=Bahrain&session_name=Race",
                             folder, 9472L)
  stopifnot(nrow(session) == 1L, session$country_name == "Bahrain", session$year == 2024L,
            session$session_name == "Race")
  endpoints <- c("drivers", "laps", "stints", "pit", "race_control")
  lapply(setNames(endpoints, endpoints), read_openf1_csv, folder = folder, session_key = 9472L,
         query = paste0("session_key=", session$session_key))
}
