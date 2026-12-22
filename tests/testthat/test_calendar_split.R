context("STP-C multi-day cancellation calendar boundary")

# Helper to build a minimal schedule data frame accepted by splitDates /
# makeCalendar.inner.  Column names with spaces must be preserved.
make_cal <- function(uids, start_dates, end_dates, days, stps,
                     rowids = NULL) {
  n <- length(uids)
  if (is.null(rowids)) rowids <- rep(1L, n)
  data.frame(
    UID                  = uids,
    start_date           = as.Date(start_dates),
    end_date             = as.Date(end_dates),
    Days                 = days,
    STP                  = stps,
    rowID                = as.integer(rowids),
    Headcode             = rep("", n),
    "ATOC Code"          = rep("ZA", n),
    "Retail Train ID"    = rep("", n),
    "Train Status"       = rep("P", n),
    duration             = as.numeric(
      as.Date(end_dates) - as.Date(start_dates) + 1
    ),
    stringsAsFactors = FALSE,
    check.names      = FALSE
  )
}

# ── splitDates: multi-day STP=C (same day pattern as P) ───────────────────────
#
# Regression test for the "ghost service" bug:
#   A permanent Mon–Fri service with a 3-day STP=C cancellation (Wed–Fri
#   24–26 Jun 2026) was producing a post-cancellation P segment that started
#   on 2026-06-26 — the last day of the cancellation — instead of
#   2026-06-27 (the day after).
#
# Root cause: the date-trimming loop was modifying C rows as well as P rows.
# When the C row at position j-1 had its end_date decremented, the start-date
# check for the P row at position j would compare against the already-modified
# value and silently not fire, leaving the P segment one day too early.
#
# Fix: the loop now only processes P rows (guarded by `if (STP == "P")`), so
# the C row's end_date stays at its original value and the comparison at j
# correctly increments the P start_date.

test_that("P segment after multi-day STP=C starts the day AFTER the C ends", {
  cal <- make_cal(
    uids        = c("TEST01", "TEST01"),
    start_dates = c("2026-05-18", "2026-06-24"),
    end_dates   = c("2026-09-18", "2026-06-26"),
    days        = c("1111100",   "1111100"),   # same day pattern
    stps        = c("P",         "C")
  )

  result <- UK2GTFS:::splitDates(cal)

  expect_true(is.data.frame(result),
              info = "splitDates should return a data.frame")

  # The post-cancellation segment
  post <- result[result$start_date >= as.Date("2026-06-26"), ]
  expect_true(nrow(post) > 0,
              info = "should have at least one segment after the cancellation")

  earliest <- min(post$start_date)
  expect_gt(
    as.numeric(earliest),
    as.numeric(as.Date("2026-06-26")),
    label = paste0(
      "Post-cancellation P segment must start AFTER 2026-06-26 ",
      "(the STP=C DateTo); got ", earliest
    )
  )
})

# ── splitDates: multi-day STP=C with different day pattern ────────────────────
#
# Mirrors the actual L80073 scenario: permanent Mon–Fri service, cancelled
# only on Wed–Fri (Days="0011100") for 24–26 Jun.  The "split by day pattern"
# path in makeCalendar.inner groups P + C together because all C rows are
# always included regardless of day pattern.

test_that("P segment after multi-day STP=C (different day pattern) starts after C ends", {
  cal <- make_cal(
    uids        = c("L80073", "L80073"),
    start_dates = c("2026-05-18", "2026-06-24"),
    end_dates   = c("2026-09-18", "2026-06-26"),
    days        = c("1111100",   "0011100"),   # different day patterns
    stps        = c("P",         "C")
  )

  result <- UK2GTFS:::splitDates(cal)

  expect_true(is.data.frame(result))

  post <- result[result$start_date >= as.Date("2026-06-26"), ]
  expect_true(nrow(post) > 0)

  earliest <- min(post$start_date)
  expect_gt(
    as.numeric(earliest),
    as.numeric(as.Date("2026-06-26")),
    label = paste0(
      "Post-cancellation P segment must start AFTER the STP=C DateTo; got ",
      earliest
    )
  )
})

# ── makeCalendar.inner: single-day STP=C goes to calendar_dates ───────────────
#
# The simple path (exactly one P + one 1-day C, same STP group) should return
# the P in calendar and the C in calendar_dates as a GTFS exception, not
# attempt date-splitting.

test_that("single-day STP=C with one P produces a calendar_dates entry", {
  cal <- make_cal(
    uids        = c("TEST02", "TEST02"),
    start_dates = c("2026-01-01", "2026-06-26"),
    end_dates   = c("2026-12-31", "2026-06-26"),
    days        = c("1111100",   "1111100"),
    stps        = c("P",         "C")
  )

  result <- UK2GTFS:::makeCalendar.inner(cal)

  expect_true(is.list(result), info = "makeCalendar.inner should return a list")

  cal_out       <- result[[1]]
  cal_dates_out <- result[[2]]

  expect_equal(nrow(cal_out), 1L,
               info = "P schedule should produce a single calendar row")
  expect_true(is.data.frame(cal_dates_out),
              info = "single-day C should be returned as a calendar_dates data.frame")
  expect_equal(cal_dates_out$start_date[1], as.Date("2026-06-26"),
               info = "calendar_dates entry should be on the cancelled date")
})

# ── makeCalendar.inner: which schedule runs on each date ──────────────────────
#
# splitDates only compares date ranges.  When schedules for one UID have
# different days of the week, or share a boundary date, trains used to run
# twice, run although cancelled, or disappear.  These tests check every date.

# rowIDs running on each date of the schedules, "" for none, "1+2" for a clash
running <- function(cal) {
  result <- UK2GTFS:::makeCalendar.inner(cal)
  rows <- as.data.frame(result[[1]])
  removed <- result[[2]]
  dates <- seq(min(cal$start_date), max(cal$end_date), by = "day")
  day <- as.integer(format(dates, "%u"))
  out <- vapply(seq_along(dates), function(i) {
    on <- rows$start_date <= dates[i] & rows$end_date >= dates[i] &
      substring(rows$Days, day[i], day[i]) == "1"
    if (is.data.frame(removed)) {
      on <- on & !rows$UID %in% removed$UID[removed$start_date == dates[i]]
    }
    paste(rows$rowID[on], collapse = "+")
  }, "")
  names(out) <- as.character(dates)
  out
}

service_ids <- function(cal) as.data.frame(UK2GTFS:::makeCalendar.inner(cal)[[1]])$UID

uid_cal <- function(start_dates, end_dates, days, stps) {
  n <- length(stps)
  make_cal(rep("TEST03", n), start_dates, end_dates, days, stps, rowids = seq_len(n))
}

weekdays_in <- function(run) as.integer(format(as.Date(names(run)), "%u")) <= 5

test_that("overlay on fewer days replaces the permanent on its own days", {
  run <- running(uid_cal(c("2026-12-14", "2026-12-21"), c("2027-05-14", "2026-12-23"),
                         c("1111100", "1110000"), c("P", "O")))
  overlay <- c("2026-12-21", "2026-12-22", "2026-12-23")
  expect_true(all(run[overlay] == "2"))
  expect_true(all(run[weekdays_in(run) & !names(run) %in% overlay] == "1"))
  expect_true(all(run[!weekdays_in(run)] == ""))
})

test_that("overlay on the same days still splits the permanent, with the same ids", {
  cal <- uid_cal(c("2026-12-14", "2026-12-21"), c("2027-05-14", "2026-12-25"),
                 c("1111100", "1111100"), c("P", "O"))
  run <- running(cal)
  overlay <- as.character(seq(as.Date("2026-12-21"), as.Date("2026-12-25"), by = "day"))
  expect_true(all(run[overlay] == "2"))
  expect_true(all(run[weekdays_in(run) & !names(run) %in% overlay] == "1"))
  expect_equal(service_ids(cal), c("TEST03-a", "TEST03-b", "TEST03-c"))
  expect_equal(UK2GTFS:::makeCalendar.inner(cal)[[2]], NA)
})

test_that("Wednesday cancellation only removes Wednesdays", {
  cal <- uid_cal(c("2026-12-14", "2027-01-06"), c("2027-05-14", "2027-01-27"),
                 c("1111100", "0010000"), c("P", "C"))
  run <- running(cal)
  cancelled <- c("2027-01-06", "2027-01-13", "2027-01-20", "2027-01-27")
  expect_true(all(run[cancelled] == ""))
  expect_true(all(run[weekdays_in(run) & !names(run) %in% cancelled] == "1"))
  # rows that were already right keep their ids, the restored dates get the next
  expect_equal(service_ids(cal), c("TEST03-a1", "TEST03-b1", "TEST03-c1"))
})

test_that("Friday cancellations over Christmas leave the days in between running", {
  run <- running(uid_cal(c("2026-12-14", "2026-12-25"), c("2027-05-14", "2027-01-01"),
                         c("1111100", "0000100"), c("P", "C")))
  expect_true(all(run[c("2026-12-25", "2027-01-01")] == ""))
  expect_true(all(run[c("2026-12-28", "2026-12-29", "2026-12-30", "2026-12-31")] == "1"))
})

test_that("Wednesday overlay leaves the permanent on other weekdays", {
  run <- running(uid_cal(c("2026-12-14", "2027-01-06"), c("2027-05-14", "2027-01-27"),
                         c("1111100", "0010000"), c("P", "O")))
  overlay <- c("2027-01-06", "2027-01-13", "2027-01-20", "2027-01-27")
  expect_true(all(run[overlay] == "2"))
  expect_true(all(run[weekdays_in(run) & !names(run) %in% overlay] == "1"))
})

test_that("permanent, overlay and cancellation on different days", {
  run <- running(uid_cal(c("2026-12-14", "2027-01-04", "2027-01-11"),
                         c("2027-05-14", "2027-01-29", "2027-01-20"),
                         c("1111100", "1010000", "0110000"), c("P", "O", "C")))
  expect_equal(unname(run[as.character(as.Date("2027-01-11") + 0:9)]),
               c("2", "", "", "1", "1", "", "", "2", "", ""))
  expect_equal(unname(run[c("2027-01-04", "2027-01-05", "2027-01-25", "2027-01-26")]),
               c("2", "1", "2", "1"))
})

test_that("overlay in only one of two permanent periods", {
  run <- running(uid_cal(c("2026-12-14", "2027-01-18", "2027-02-01"),
                         c("2027-01-15", "2027-05-14", "2027-02-05"),
                         c("1111100", "1111100", "0110000"), c("P", "P", "O")))
  first <- names(run) <= "2027-01-15"
  overlay <- c("2027-02-02", "2027-02-03")
  expect_true(all(run[weekdays_in(run) & first] == "1"))
  expect_true(all(run[overlay] == "3"))
  expect_true(all(run[weekdays_in(run) & !first & !names(run) %in% overlay] == "2"))
})

test_that("shared boundary dates do not duplicate or revive a train", {
  P <- c("2026-12-14", "2027-01-13")
  # overlay runs past the end of the permanent
  run <- running(uid_cal(c(P[1], "2027-01-11"), c(P[2], "2027-01-15"),
                         c("1111100", "1111100"), c("P", "O")))
  expect_true(all(run[as.character(as.Date("2027-01-11") + 0:4)] == "2"))
  # cancellation with exactly the permanent's dates
  run <- running(uid_cal(c(P[1], P[1]), c(P[2], P[2]), c("1111100", "1111100"), c("P", "C")))
  expect_true(all(run == ""))
  # cancellation starting on the permanent's first day
  run <- running(uid_cal(c(P[1], P[1]), c(P[2], "2026-12-18"), c("1111100", "1111100"), c("P", "C")))
  expect_true(all(run[as.character(as.Date("2026-12-14") + 0:4)] == ""))
  expect_equal(unname(run["2026-12-21"]), "1")
  # cancellation inside an overlay
  run <- running(uid_cal(c(P[1], "2026-12-21", "2026-12-22"), c(P[2], "2027-01-01", "2026-12-24"),
                         rep("1111100", 3), c("P", "O", "C")))
  expect_equal(unname(run[as.character(as.Date("2026-12-21") + 0:4)]), c("2", "", "", "", "2"))
})
