context("Trains passengers cannot use are left out")

# One schedule per row, all starting at A. L00009 is added because schedule2routes
# needs a single day cancellation, which becomes a calendar_dates row.
build <- function(uid, category, stp = "P", status = "P", from = "2026-12-14", to = "2027-05-14",
                  dep = "0900", arr = "1000", dest = "B") {
  n <- length(uid)
  pad <- function(x, p, c) c(rep_len(x, n), p, c)
  uid <- pad(uid, "L00009", "L00009"); category <- pad(category, "OO", NA); stp <- pad(stp, "P", "C")
  status <- pad(status, "P", NA); from <- pad(from, "2026-12-14", "2027-02-03"); to <- pad(to, "2027-05-14", "2027-02-03")
  dep <- pad(dep, "0900", "0900"); arr <- pad(arr, "1000", "1000"); dest <- pad(dest, "B", "B")
  n <- n + 2
  schedule <- data.frame(
    "Train UID" = uid, "Date Runs From" = as.Date(from), "Date Runs To" = as.Date(to),
    "Days Run" = "1111100", "Bank Holiday Running" = "", "Train Status" = factor(status),
    "Train Category" = factor(category), "Headcode" = "", "STP indicator" = stp,
    "rowID" = seq_along(uid), "ATOC Code" = "ZA", "Retail Train ID" = "",
    check.names = FALSE, stringsAsFactors = FALSE
  )
  stop_times <- data.frame(
    arrival_time = c(rbind(NA, arr)), departure_time = c(rbind(dep, NA)), stop_id = c(rbind("A", dest)),
    stop_sequence = rep(1:2, n), Activity = rep(c("TB", "TF"), n), rowID = seq_len(2 * n),
    schedule = rep(seq_len(n), each = 2), stringsAsFactors = FALSE
  )
  stops <- data.frame(stop_id = c("A", "B", "DEPOT"), stop_code = c("AAA", "BBB", ""), stop_name = c("Aye", "Bee", "Depot"),
                      stop_lat = 51, stop_lon = 0, stringsAsFactors = FALSE)
  gtfs <- UK2GTFS:::schedule2routes(stop_times, stops, schedule)
  gtfs$stops <- stops
  gtfs$agency <- data.frame(agency_id = "ZA", agency_name = "Test", stringsAsFactors = FALSE)
  gtfs_clean(gtfs, removeNonPublic = TRUE)
}
# The overlay splits L00001, which schedule2routes needs at least one of
split_train <- function(category = "OO") list(uid = c("L00001", "L00001"), category = c("OO", category), stp = c("P", "O"),
                                              from = c("2026-12-14", "2026-12-21"), to = c("2027-05-14", "2026-12-25"))
with_train <- function(category, status = "P", dep = "0000", arr = "0000", dest = "DEPOT") {
  b <- split_train()
  build(c(b$uid, "L00002"), c(b$category, category), c(b$stp, "P"), c("P", "P", status), c(b$from, "2026-12-14"),
        c(b$to, "2027-05-14"), c("0900", "0900", dep), c("1000", "1000", arr), c("B", "B", dest))
}
uids <- function(gtfs) setdiff(sort(unique(substr(gtfs$trips$trip_id, 1, 6))), "L00009")

test_that("Non-passenger categories are removed, with everything that belongs to them", {
  for (category in c("EE", "EL", "ES", "XU", "OU", "OS", "ZZ", "DT", "PV", "PP", "JJ")) {
    gtfs <- with_train(category)
    expect_equal(uids(gtfs), "L00001", info = category)
    expect_equal(sort(gtfs$stops$stop_id), c("A", "B"), info = category)
    expect_true(all(gtfs$stop_times$trip_id %in% gtfs$trips$trip_id), info = category)
    expect_true(all(gtfs$calendar$service_id %in% gtfs$trips$service_id), info = category)
    expect_true(all(gtfs$routes$route_id %in% gtfs$trips$route_id), info = category)
  }
})

test_that("Passenger categories are kept with the same route types", {
  expected <- list(c("OO", "P", 2), c("XX", "1", 2), c("XC", "P", 2), c("XZ", "P", 2), c("OL", "P", 1),
                   c("BR", "5", 110), c("BR", "B", 110), c("BS", "B", 3), c("  ", "S", 4))
  for (x in expected) {
    gtfs <- with_train(x[1], status = x[2], dep = "1100", arr = "1200", dest = "B")
    expect_equal(uids(gtfs), c("L00001", "L00002"), info = x[1])
    route <- gtfs$trips$route_id[substr(gtfs$trips$trip_id, 1, 6) == "L00002"]
    expect_equal(gtfs$routes$route_type[gtfs$routes$route_id == route], as.numeric(x[3]), info = x[1])
  }
})

test_that("An overlay to empty stock still replaces the passenger train on its dates", {
  b <- split_train("EE")
  gtfs <- build(b$uid, b$category, b$stp, from = b$from, to = b$to, dep = c("0900", "0000"), arr = c("1000", "0000"))
  expect_false(any(grepl("_O_", gtfs$trips$trip_id)))
  gtfs$calendar <- gtfs$calendar[startsWith(gtfs$calendar$service_id, "L00001"), ]
  expect_false(any(gtfs$calendar$start_date <= "20261225" & gtfs$calendar$end_date >= "20261221"))
  expect_true(any(gtfs$calendar$start_date <= "20261218" & gtfs$calendar$end_date >= "20261218"))
  expect_true(any(gtfs$calendar$start_date <= "20261228" & gtfs$calendar$end_date >= "20261228"))
})

test_that("Trips where category and public times disagree are reported", {
  expect_message(gtfs <- with_train("QQ"), "1 trips kept but have no public times.*'QQ' \\(1\\)")
  expect_equal(uids(gtfs), c("L00001", "L00002"))
  expect_message(gtfs <- with_train("EE", dep = "1100", arr = "1200"), "1 trips marked non-public but have public times.*'EE' \\(1\\)")
  expect_equal(uids(gtfs), "L00001")
})
