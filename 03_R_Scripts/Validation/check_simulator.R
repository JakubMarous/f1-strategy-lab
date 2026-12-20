# Run from the project root after exporting the dashboard. An optional first
# argument supplies the browser path, a second the exported HTML to check.
check_simulator <- function(browser, page_path = "docs/index.html") {
  if (!file.exists(browser)) stop("Supply the path to Chrome or Chromium as the first argument.")
  read_utf8 <- function(path) paste(readLines(path, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  page <- read_utf8(page_path)
  checks <- read_utf8("03_R_Scripts/Validation/simulator_browser.js")
  folder <- tempfile("simulator-check-")
  dir.create(folder)
  page_path <- file.path(folder, "check.html")
  writeLines(enc2utf8(sub("</body></html>", paste0("<script>", checks, "</script></body></html>"),
                          page, fixed = TRUE)), page_path, useBytes = TRUE)
  path <- normalizePath(page_path, winslash = "/")
  url <- paste0("file:///", sub("^/", "", gsub("#", "%23", URLencode(path), fixed = TRUE)))
  output <- system2(browser, c("--headless=new", "--disable-gpu", "--no-sandbox",
    "--disable-background-networking", "--disable-crashpad-for-testing", "--dump-dom",
    shQuote(paste0("--user-data-dir=", file.path(folder, "profile"))), shQuote(url)),
    stdout = TRUE, stderr = file.path(folder, "browser.log"))
  result <- grep("<body>SIMULATOR (PASS|FAIL)", output, value = TRUE)
  if (length(result) != 1L) stop("Browser did not return a test result. See ", folder)
  result <- sub("<.*$", "", sub("^.*<body>", "", result))
  if (!grepl("^SIMULATOR PASS", result)) stop(result)
  message(result)
}
args <- commandArgs(trailingOnly = TRUE)
default_page <- "docs/index.html"
check_simulator(if (length(args)) args[1] else file.path(Sys.getenv("ProgramFiles"), "Google/Chrome/Application/chrome.exe"),
                if (length(args) >= 2L) args[2] else default_page)
