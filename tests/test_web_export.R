# Checks web/estimates.json against the saved model outputs
# Run from the repository root: Rscript tests/test_web_export.R

suppressMessages(library(jsonlite))

fail <- function(...) { cat("FAIL:", ..., "\n"); quit(status = 1) }

path <- "web/estimates.json"
if (!file.exists(path)) fail(path, "does not exist")
if (file.size(path) >= 500 * 1024) fail(path, "is", round(file.size(path) / 1024), "kB (limit 500 kB)")

d <- fromJSON(path, simplifyVector = FALSE)
cands <- d$candidates
if (length(cands) != 13) fail("expected 13 candidates, got", length(cands))

ids <- sapply(cands, `[[`, "id")
if (4 %in% ids) fail("Tondelier (4) should not be exported")

last_poll <- d$meta$last_poll
checked <- d$meta$checked
if (is.null(checked) || is.na(as.Date(checked, "%Y-%m-%d"))) fail("meta$checked is missing or is not a date")
if (checked < d$meta$updated) fail("last check for new polls (", checked, ") before the last estimation")
fields <- c("lo95", "lo90", "lo80", "lo50", "median", "hi50", "hi80", "hi90", "hi95")

last_medians <- c()
for (cd in cands) {
  s <- lapply(cd$series[c("date", fields)], unlist)
  n <- length(s$date)
  if (any(lengths(s) != n)) fail(cd$name, ": series of unequal length")
  if (tail(s$date, 1) != last_poll) fail(cd$name, ": series ends on", tail(s$date, 1), "not", last_poll)
  m <- do.call(cbind, s[fields])
  if (any(apply(m, 1, is.unsorted))) fail(cd$name, ": intervals are not nested")

  draws <- readRDS(sprintf("model_output/model_aggregator_%d.rds", cd$id))
  prob <- as.matrix(draws[, grep("^prob", names(draws))])
  expected <- round(median(prob[, ncol(prob)]) * 100, 2)
  if (abs(tail(s$median, 1) - expected) > 1e-9) fail(cd$name, ": last median", tail(s$median, 1), "!=", expected)
  last_medians <- c(last_medians, tail(s$median, 1))
}
if (is.unsorted(rev(last_medians))) fail("candidates are not sorted by decreasing last median")

cat("OK:", length(cands), "candidates,", round(file.size(path) / 1024), "kB\n")
