# Keep the original compound and stint fields for source-level audits.
# These event-specific corrections identify the tyre family used to drive a lap.
race_tyre_family <- function(l) {
  raw <- ifelse(l$compound %in% c("SOFT","MEDIUM","HARD"), "SLICK", l$compound)
  l$tyre_family <- raw
  l$tyre_family_basis <- ifelse(is.na(raw), NA_character_, "OpenF1 stint")
  reviewed <- which(l$session_key %in% c(9531L,9693L,9939L))
  for (ix in split(reviewed, interaction(l$session_key[reviewed], l$driver_number[reviewed], drop = TRUE))) {
    x <- l[ix, ]
    n <- x$lap_number
    before <- match(n - 1L, n)
    after <- match(n + 1L, n)
    service <- x$pit_records == 1L & as.logical(x$is_pit_out_lap[after]) %in% TRUE
    # In Montreal and Melbourne some source changes start on the in-lap.
    # Shift just that lap when there is a stop and the next lap confirms the exit.
    changed <- which(service & raw[ix] != raw[ix][before] & !is.na(raw[ix][after]) &
                     raw[ix][after] == raw[ix] & x$pit_records[before] == 0L)
    if (length(changed)) {
      l$tyre_family[ix[changed]] <- raw[ix][before[changed]]
      l$tyre_family_basis[ix[changed]] <- "previous family on confirmed in-lap"
    }
    if (x$session_key[1] == 9939L) {
      # All cars started on intermediates, including the pit-lane starters.
      first <- min(n[service])
      stopifnot(first %in% 11:13, raw[ix][1] == "INTERMEDIATE", raw[ix][match(first + 1L,n)] == "SLICK")
      opening <- n <= first & raw[ix] %in% "SLICK"
      l$tyre_family[ix[opening]] <- "INTERMEDIATE"
      l$tyre_family_basis[ix[opening]] <- "Spa start and first recorded tyre stop"
    }
    if (x$session_key[1] == 9693L && x$driver_number[1] %in% c(5L,87L)) {
      # Bortoleto and Bearman have a spurious slick stint during the initial SC.
      first <- n[service & n %in% 32:40]
      stopifnot(length(first) == 1L, raw[ix][match(first + 1L,n)] == "SLICK")
      opening <- n <= first & raw[ix] %in% "SLICK"
      l$tyre_family[ix[opening]] <- "INTERMEDIATE"
      l$tyre_family_basis[ix[opening]] <- "Melbourne racing stop and race report"
    }
  }
  l
}
