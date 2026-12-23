# Checks of the selection of rolling waves (select_rolling in poll_aggregator_2027.R)
# Run from the repository root: Rscript tests/test_rolling.R

# Load the function only, without running the script
exprs <- parse("poll_aggregator_2027.R")
is_fun <- sapply(exprs, function(e) is.call(e) && identical(e[[1]], as.name("<-")) &&
                   identical(e[[2]], as.name("select_rolling")))
stopifnot("select_rolling not found" = sum(is_fun) == 1)
eval(exprs[[which(is_fun)]])

d <- function(x) as.Date("2027-03-01") + x - 1  # Day 1 is Monday, March 1
kept <- function(start, end, id = seq_along(start)) sort(select_rolling(id, d(start), d(end)))

# One wave a day, three-day windows: one in three, from the most recent
stopifnot(identical(kept(1:10, 3:12), c(1L, 4L, 7L, 10L)))

# No fieldwork on weekends: windows span more calendar days (Thu-Fri-Mon, Fri-Mon-Tue)
wd <- c(1:5, 8:12, 15:16)
stopifnot(identical(kept(wd[1:10], wd[3:12]), c(1L, 4L, 7L, 10L)))

# Fieldwork every day, nothing published on weekends (days 6, 7, 13, 14)
end <- c(3:5, 8:12, 15:17)
stopifnot(identical(end[kept(end - 2, end)], c(5L, 9L, 12L, 17L)))

# Waves of unequal length, a missing day, and unordered rows
stopifnot(identical(kept(c(9, 1, 5, 4, 7), c(12, 3, 8, 6, 10)), c(1L, 2L, 3L)))

# Several scenarios in a wave: the wave is kept or dropped as a whole
stopifnot(identical(kept(c(1, 1, 2, 2, 4, 4), c(3, 3, 4, 4, 6, 6), c(1L, 1L, 2L, 2L, 3L, 3L)), c(1L, 3L)))

# A single wave
stopifnot(identical(kept(1, 3), 1L))

cat("Rolling selection OK\n")
