# CIF train categories that passengers cannot use: empty stock, unadvertised and
# staff trains, parcels and post, departmental and test trains, light engines.
# Train Status does not show this: 'P' and '1' mean "passenger and parcels" and
# include all of these. https://wiki.openraildata.com/index.php?title=CIF_Codes
NON_PUBLIC_CATEGORIES <- c(
  "EE", "EL", "ES",
  "OU", "XU", "OS",
  "JJ", "PM", "PP", "PV",
  "DD", "DH", "DI", "DQ", "DT", "DY",
  "ZB", "ZZ"
)

#' Clear route_type for trips passengers cannot use
#'
#' @details
#' gtfs_clean(removeNonPublic = TRUE) removes trips without a route_type. Do not
#' filter the schedules earlier than this: an overlay that turns a passenger train
#' into empty stock still has to replace the permanent schedule on its dates.
#'
#' Category decides. Passenger trains have public times and the others do not, so
#' trips where the two disagree are reported.
#'
#' @param trips data.frame with rowID, Train Category and route_type
#' @param public_schedules rowIDs of the schedules with at least one public time
#' @noRd
#'
clearNonPublic <- function(trips, public_schedules) {
  category <- as.character(trips$`Train Category`)
  non_public <- category %in% NON_PUBLIC_CATEGORIES
  has_times <- trips$rowID %in% public_schedules
  known <- !is.na(trips$route_type)

  report <- function(x, text) {
    if (any(x)) {
      n <- table(category[x], useNA = "ifany")
      message(sum(x), text, paste0("'", names(n), "' (", n, ")", collapse = ", "))
    }
  }
  report(known & !non_public & !has_times, " trips kept but have no public times, check Train Category: ")
  report(known & non_public & has_times, " trips marked non-public but have public times, check Train Category: ")

  trips$route_type[non_public] <- NA
  trips
}

#' Export ATOC schedule as GTFS
#'
#' @details
#' Export ATOC schedule as GTFS
#'
#' @param stop_times stop-times
#' @param stops stops data.frame
#' @param schedule list of dataframes
#' @param silent logical
#' @param ncores number of cores to use
#' @noRd
#'
schedule2routes <- function(stop_times, stops, schedule, silent = TRUE, ncores = 1) {


  ### SECTION 1: ###############################################################################
  # make stop_times.txt
  if (!silent) {
    message(paste0(Sys.time(), " Building stop_times"))
  }

  # "0000" in the CIF means no public time
  has_time <- function(x) !is.na(x) & x != "0000"
  public_schedules <- unique(stop_times$schedule[has_time(stop_times$arrival_time) | has_time(stop_times$departure_time)])

  # Convert Activity to pickup_type and drop_off_type
  stop_times$Activity[is.na(stop_times$Activity) & stop_times$stop_sequence == 1] <- "TB" # No activity specified at start

  # Fix arrival_time / departure_time being 0000 for pick up only or drop off only trains
  stop_times$departure_time <- dplyr::if_else(stop_times$departure_time == "0000" & stop_times$Activity == "D",
                                              stop_times$arrival_time,
                                              stop_times$departure_time)
  stop_times$arrival_time <- dplyr::if_else(stop_times$arrival_time == "0000" & stop_times$Activity == "U",
                                            stop_times$departure_time,
                                            stop_times$arrival_time)

  upoffs <- clean_activities2(stop_times$Activity)
  stop_times <- cbind(stop_times, upoffs)

  stop_times$arrival_time[is.na(stop_times$arrival_time)] <- stop_times$departure_time[is.na(stop_times$arrival_time)]
  stop_times$departure_time[is.na(stop_times$departure_time)] <- stop_times$arrival_time[is.na(stop_times$departure_time)]
  stop_times <- stop_times[, c("arrival_time", "departure_time", "stop_id", "stop_sequence", "pickup_type", "drop_off_type", "rowID", "schedule")]

  stop_times <- stop_times[!(stop_times$pickup_type == 1 & stop_times$drop_off_type == 1), ]




  ### SECTION 2: ###############################################################################
  # make make the calendar.txt and calendar_dates.txt file from the schedule
  if (!silent) {
    message(paste0(Sys.time(), " Building calendar and calendar_dates"))
  }


  schedule <- schedule[, c(
    "Train UID", "Date Runs From", "Date Runs To", "Days Run", "Bank Holiday Running", "Train Status", "Train Category",
    "Headcode", "STP indicator", "rowID", "ATOC Code", "Retail Train ID"
  )]

  # build the calendar file
  res <- makeCalendar(schedule = schedule, ncores = ncores)
  calendar <- res[[1]]
  calendar_dates <- res[[2]]
  # rm(res)

  # Make trip_id meaningful - a unique schedule is identifed as UID/STP/StartDate
  calendar$trip_id <- paste0(calendar$UID, "_", calendar$STP, "_", as.character(calendar$start_date), "_", as.character(calendar$end_date))
  # calendar$trip_id <- 1:nrow(calendar) # not sure why this was here, but used in duplicate.stop_times
  # calendar$service_id = 1:nrow(calendar) # For this purpose the serive and the trip are always the same

  # clean calednars
  # calendar = calendar[,c("UID","monday","tuesday","wednesday","thursday","friday","saturday","sunday",
  #                       "start_date","end_date","rowID","trip_id")]
  names(calendar)[names(calendar) == "UID"] <- "service_id"
  calendar$start_date <- as.character(calendar$start_date)
  calendar$start_date <- gsub("-", "", calendar$start_date)
  calendar$end_date <- as.character(calendar$end_date)
  calendar$end_date <- gsub("-", "", calendar$end_date)

  calendar_dates <- calendar_dates[, c("UID", "start_date")]
  names(calendar_dates) <- c("service_id", "date")
  calendar_dates$date <- as.character(calendar_dates$date)
  calendar_dates$date <- gsub("-", "", calendar_dates$date)
  calendar_dates$exception_type <- 2 # all events passed to calendar_dates are single day removals



  ### SECTION 3: ###############################################################################
  # When splitting the calendar rowIDs are duplicated
  # so create new system of trip_ids and duplicate the relevant stop_times
  if (!silent) {
    message(paste0(Sys.time(), " Duplicating necessary stop times"))
  }

  stop_times <- duplicate.stop_times_alt(calendar = calendar, stop_times = stop_times, ncores = 1)

  ### SECTION 5: ###############################################################################
  # make the trips.txt file by matching the calendar to the stop_times
  if (!silent) {
    message(paste0(Sys.time(), " Building trips.txt"))
  }

  trips <- calendar[, c("service_id", "trip_id", "rowID", "ATOC Code", "Train Status")]
  # Join Train Category back from schedule (calendar strips it; needed for the fixes below)
  trips <- dplyr::left_join(trips, schedule[, c("rowID", "Train Category")], by = "rowID")
  trips <- longnames(routes = trips, stop_times = stop_times, stops = stops)

  ### SECTION 4: ###############################################################################
  # make the routes.txt
  # a route is all the trips with a common start and end
  # i.e. schedules original UID
  if (!silent) {
    message(paste0(Sys.time(), " Building routes.txt"))
  }

  # Apply route_type to trips BEFORE grouping so it survives dplyr::summarise.
  # 110 = Rail Replacement Bus (extended GTFS); OTP routes type=110 as RAIL mode,
  # so {mode: RAIL} queries automatically include replacement buses without returning
  # regular (type=3) bus services.
  #
  # Status='B' = permanent scheduled bus (Category='BS') → type 3 (Bus)
  # Status='5' = STP bus (Category='BR')                 → type 110 (Rail Replacement)
  train_status <- data.frame(
    train_status = c("B", "F", "P", "S", "T", "1", "2", "3", "4", "5"),
    route_type   = c(  3, NA,  2,  4, NA,  2, NA, NA,  4, 110),
    stringsAsFactors = FALSE
  )
  trips$`Train Status` <- as.character(trips$`Train Status`)
  trips <- dplyr::left_join(trips, train_status, by = c("Train Status" = "train_status"))
  rm(train_status)

  # Metro fix: OL (London Underground / Tyne & Wear Metro) should be route_type 1
  # (Subway/Metro), not 2 (Rail).
  # This supersedes the previous agency_id == "LT" check which only caught London Underground.
  trips$route_type[trips$`Train Category` %in% "OL" & !is.na(trips$route_type) & trips$route_type == 2] <- 1

  # Rail Replacement Bus fix: Category='BR' (Bus, Rail Replacement) should always be
  # route_type 110, regardless of Train Status. Status='B' maps to 3 above, but any
  # service explicitly Category='BR' in the CIF is a rail replacement bus.
  # Status='5' Cat='BR' already gets 110 via the lookup; this catches Status='B' Cat='BR'
  # (permanent-schedule replacements like long-running engineering works).
  trips$route_type[trips$`Train Category` == "BR" & !is.na(trips$route_type)] <- 110

  trips <- clearNonPublic(trips, public_schedules)

  # Group by route_type (not Train Status) so the column survives summarise
  routes <- trips
  routes <- dplyr::group_by(routes, `ATOC Code`, route_short_name, route_long_name, route_type)
  routes <- dplyr::summarise(routes)
  routes$route_id <- 1:nrow(routes)

  trips <- dplyr::left_join(trips, routes, by = c("ATOC Code", "route_short_name", "route_long_name", "route_type"))

  routes <- routes[, c("route_id", "route_type", "ATOC Code", "route_short_name", "route_long_name")]
  names(routes) <- c("route_id", "route_type", "agency_id", "route_short_name", "route_long_name")

  ### Section 6: #######################################################
  # Final Checks

  # Fix Times
  stop_times <- afterMidnight(stop_times)

  # Ditch unneeded columns
  routes <- routes[, c("route_id", "agency_id", "route_short_name", "route_long_name", "route_type")]
  trips <- trips[, c("trip_id", "route_id", "service_id", "trip_headsign")]
  stop_times <- stop_times[, c("trip_id", "arrival_time", "departure_time", "stop_id", "stop_sequence", "pickup_type", "drop_off_type")]
  calendar <- calendar[, c("service_id", "monday", "tuesday", "wednesday", "thursday", "friday", "saturday", "sunday", "start_date", "end_date")]


  # end of function
  timetables <- list(calendar, calendar_dates, routes, stop_times, trips)
  names(timetables) <- c("calendar", "calendar_dates", "routes", "stop_times", "trips")
  return(timetables)
}
