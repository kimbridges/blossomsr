# The two-step estimate of first flowering: a winter step, then a sum of spring warmth.
# Kim + Claude, 2026-12-24.

.season_len <- 176L          # days in a season, from November 1 of the year before
.jan1 <- 62L                 # January 1 is day 62 of the season
.winter <- 31:92             # December 1 to January 31
.k_set <- c(9500, 8420)      # the two temperature constants tried (kelvin)

#' What one day adds to the count of warmth
#'
#' The DTS formula ("days transformed to standard temperature"). A day at
#' the standard temperature, 15 degrees Celsius, counts as one; a warmer day
#' counts for more and a cooler day for less.
#'
#' @param temp_c The day's mean temperature, in degrees Celsius.
#' @param k The temperature constant in kelvin (the activation energy divided
#'   by the gas constant). 9500 is about 79 kJ/mol; 8420 is 70 kJ/mol.
#' @return The weight of each day, in days at 15 degrees.
#' @examples
#' dts_weight(c(5, 15, 20))
#' @export
dts_weight <- function(temp_c, k = 9500) {
  temp_k <- temp_c + 273.15
  exp((k * (temp_k - 288.2)) / (288.2 * temp_k))
}

#' The step in a station's readings when it moved
#'
#' Gridded temperatures don't move when a station does. The step is the
#' station's mean lead over the gridded value before the move, less its
#' mean lead after.
#'
#' @param city The city whose station moved.
#' @param moved The date of the move.
#' @param station,gridded Daily temperatures (defaults [station_temps] and
#'   [gridded_temps]).
#' @return The step, in degrees Celsius.
#' @examples
#' station_step("Tokyo")
#' @export
station_step <- function(city = "Tokyo", moved = "2014-12-02", station = blossomsr::station_temps, gridded = blossomsr::gridded_temps) {
  s <- station[station$city == city, c("date", "tmean")]
  g <- gridded[gridded$city == city, c("date", "tmean")]
  both <- merge(s, g, by = "date", suffixes = c("_station", "_gridded"))
  lead <- both$tmean_station - both$tmean_gridded
  after <- both$date >= as.Date(moved)
  mean(lead[!after]) - mean(lead[after])
}

#' Station temperatures at the level the estimate uses
#'
#' Tokyo's station moved to a cooler site on December 2, 2014. This raises
#' its later readings by [station_step()], so the whole record stays at the
#' old site's level.
#'
#' @inheritParams station_step
#' @return `station`, with the moved station's later readings raised.
#' @export
model_temps <- function(station = blossomsr::station_temps, gridded = blossomsr::gridded_temps, city = "Tokyo", moved = "2014-12-02") {
  step <- station_step(city, moved, station, gridded)
  late <- (station$city == city) & (station$date >= as.Date(moved))
  station$tmean[late] <- station$tmean[late] + step
  station
}

#' One season of daily temperatures
#'
#' @param city The city.
#' @param year The year of the spring; the season starts on November 1 of
#'   the year before and runs 176 days.
#' @param temps Daily temperatures (default [model_temps()]).
#' @return A data frame with `date` and `tmean`.
#' @export
season_temps <- function(city, year, temps = model_temps()) {
  days <- as.Date(paste0(year - 1L, "-11-01")) + 0:(.season_len - 1L)
  x <- temps[temps$city == city, ]
  data.frame(date = days, tmean = x$tmean[match(days, x$date)])
}

#' Run the two steps on one season
#'
#' The winter step: the mean temperature of December and January moves the
#' day the count begins. The spring step: from that day each day adds its
#' [dts_weight()], and the flowering is called on the day the running sum
#' reaches the threshold.
#'
#' @param temp Daily mean temperatures for a season, from November 1.
#' @param settings One row of settings: `k`, `start`, `slope`, `threshold`
#'   and `usual_winter` (a row of [two_step_fit]).
#' @return A list: `winter_mean`; `start`, the season day the count begins;
#'   `running`, the sum day by day; and `called`, the season day the sum
#'   reaches the threshold. Season day 1 is November 1.
#' @examples
#' kyoto <- two_step_fit[two_step_fit$city == "Kyoto", ]
#' run <- run_two_steps(season_temps("Kyoto", 2026)$tmean, kyoto)
#' as.Date("2025-11-01") + run$called - 1
#' @export
run_two_steps <- function(temp, settings) {
  winter_mean <- mean(temp[.winter])
  start <- .clamp(.jan1 - 1L + settings$start + (settings$slope * (winter_mean - settings$usual_winter)))
  added <- ifelse(seq_along(temp) >= start, dts_weight(temp, settings$k), 0)
  running <- cumsum(added)
  list(winter_mean = winter_mean, start = start, running = running, called = which(running >= settings$threshold)[1])
}

.season_matrix <- function(x, years) {
  m <- matrix(NA_real_, length(years), .season_len, dimnames = list(years, NULL))
  for (i in seq_along(years)) m[i, ] <- x$tmean[match(as.Date(paste0(years[i] - 1L, "-11-01")) + 0:(.season_len - 1L), x$date)]
  m
}
.clamp <- function(s) pmin(pmax(as.integer(floor(s + 0.5)), 1L), .season_len)
.start_day <- function(b, winter_mean) .clamp(.jan1 - 1L + b$start + b$slope * (winter_mean - b$wref))
# c0row is the running sum with a 0 in front; the answer is the first day the sum from day s reaches thr
.first_day <- function(c0row, s, thr) sum(c0row[-1] < thr + c0row[s]) + 1L
.cum0 <- function(Tm, k) cbind(0, t(apply(dts_weight(Tm, k), 1, cumsum)))
# The settings are chosen with the sum through the whole flowering day; the threshold is then
# set to the mean sum reached by the middle of that day, which removes a half-day late lean.
.fit_one <- function(C0, obs, s) {
  i <- seq_along(obs)
  top <- C0[cbind(i, obs + 1L)]
  base <- C0[cbind(i, s)]
  whole <- mean(top - base)
  pred <- rowSums(C0[, -1, drop = FALSE] < whole + base) + 1L
  list(thr = mean(top - base - 0.5 * (top - C0[cbind(i, obs)])), rmse = sqrt(mean((pred - obs)^2)))
}
.fit_grid <- function(C0s, obs, wm, rows, starts, slopes) {
  best <- NULL
  wref <- mean(wm[rows])
  for (ki in seq_along(.k_set)) for (D in starts) for (cc in slopes) {
    f <- .fit_one(C0s[[ki]][rows, , drop = FALSE], obs[rows], .clamp(.jan1 - 1L + D + cc * (wm[rows] - wref)))
    if (is.null(best) || f$rmse < best$rmse) best <- list(k = ki, start = D, slope = cc, thr = f$thr, wref = wref, rmse = f$rmse)
  }
  best
}
.member_days <- function(known, known_to, members, b) {
  vapply(seq_len(nrow(members)), function(z) {
    t <- members[z, ]
    if (known_to >= 1L) t[seq_len(known_to)] <- known[seq_len(known_to)]
    .first_day(c(0, cumsum(dts_weight(t, .k_set[b$k]))), .start_day(b, mean(t[.winter])), b$thr)
  }, 0L)
}

#' Fit the two steps to a city's record
#'
#' Searches for the temperature constant, the day the count begins and the
#' shift of that day per degree of winter warmth that best match the
#' recorded first-flowering dates, and sets the threshold. Each year is also
#' estimated from a fit that leaves that year out. This takes about half a
#' minute for 74 years.
#'
#' @param city The city.
#' @param flowering The record of first flowering (default [first_flowering]).
#' @param temps Daily temperatures (default [model_temps()]).
#' @param starts Candidate days of the year for the count to begin.
#' @param slopes Candidate shifts of that day, in days per degree.
#' @return A list: `settings` (one row); `errors`, each year's estimate
#'   minus the recorded day, from a fit without that year; and the pieces
#'   [replay_fit()] needs.
#' @seealso [fit_summary()], [replay_fit()], [two_step_fit]
#' @export
fit_two_steps <- function(city, flowering = blossomsr::first_flowering, temps = model_temps(), starts = 20:60, slopes = 0:8) {
  f <- flowering[flowering$city == city, ]
  f <- f[order(f$year), ]
  years <- f$year
  Tm <- .season_matrix(temps[temps$city == city, ], years)
  obs <- as.integer(f$first - as.Date(paste0(years - 1L, "-11-01"))) + 1L
  stopifnot(!anyNA(Tm), !anyNA(obs), all(diff(years) == 1))
  C0s <- lapply(.k_set, function(k) .cum0(Tm, k))
  wm <- rowMeans(Tm[, .winter])
  n <- length(obs)
  final <- .fit_grid(C0s, obs, wm, seq_len(n), starts, slopes)
  picks <- lapply(seq_len(n), function(i) .fit_grid(C0s, obs, wm, setdiff(seq_len(n), i), starts, slopes))
  errors <- vapply(seq_len(n), function(i) .first_day(C0s[[picks[[i]]$k]][i, ], .start_day(picks[[i]], wm[i]), picks[[i]]$thr), 0L) - obs
  list(city = city, years = years, temps = Tm, flowered = obs, winter_mean = wm,
       settings = data.frame(city = city, k = .k_set[final$k], start = final$start, slope = final$slope, threshold = final$thr, usual_winter = final$wref),
       picks = picks, errors = setNames(errors, years))
}

#' One row of results for a fit
#'
#' @param fit The output of [fit_two_steps()].
#' @param step The station step used for this city, for the record.
#' @return One row in the form of [two_step_fit].
#' @export
fit_summary <- function(fit, step = 0) {
  n <- length(fit$flowered)
  # the mean date of the 15 years before, as a plain guess, for the years from 1984 on
  recent <- sapply(16:n, function(i) mean(fit$flowered[(i - 15):(i - 1)]) - fit$flowered[i])[fit$years[16:n] >= 1984]
  data.frame(city = fit$city, k = fit$settings$k, start = fit$settings$start, slope = fit$settings$slope,
             threshold = round(fit$settings$threshold, 3), usual_winter = round(fit$settings$usual_winter, 2), years = n,
             typical_miss = round(sqrt(mean(fit$errors^2)), 2), lean = round(mean(fit$errors), 2), within_2 = sum(abs(fit$errors) <= 2),
             miss_2024 = unname(fit$errors["2024"]), recent_average_miss = round(sqrt(mean(recent^2)), 2), station_step = round(step, 2))
}

#' Replay past seasons to see how early the date can be known
#'
#' For each past season the clock is stopped on a date. The method gets the
#' temperatures up to that date, a few days more counted as forecast, and
#' then, for the rest of the season, the weather of each of the years just
#' before in turn. The estimate is the middle of those outcomes.
#'
#' @param fit The output of [fit_two_steps()].
#' @param made_on The dates the estimate is made, as month-day text.
#' @param members How many earlier years stand in for weather not yet known.
#' @param days_known Days of forecast counted as known.
#' @param from_year The first season to replay.
#' @return One row for each date: the typical miss (`rmse`), the mean miss
#'   (`lean`), and the 10th and 90th percentiles of the misses once the lean
#'   is removed (`lo`, `hi`).
#' @seealso [replay_tests]
#' @export
replay_fit <- function(fit, made_on = c("12-15", "01-01", "01-15", "02-01", "02-15", "03-01", "03-08", "03-15", "03-22", "03-29"),
                       members = 15, days_known = 7, from_year = 1984) {
  season_day <- as.integer(as.Date(paste0(ifelse(substr(made_on, 1, 2) >= "11", 2026, 2027), "-", made_on)) - as.Date("2026-11-01")) + 1L
  n <- length(fit$flowered)
  out <- NULL
  for (j in seq_along(made_on)) {
    err <- rep(NA_real_, n)
    for (i in seq_len(n)) if (i > members) {
      known_to <- min(.season_len, season_day[j] - 1L + days_known)
      d <- .member_days(fit$temps[i, ], known_to, fit$temps[(i - members):(i - 1L), , drop = FALSE], fit$picks[[i]])
      err[i] <- median(d) - fit$flowered[i]
    }
    e <- err[fit$years >= from_year]
    out <- rbind(out, data.frame(city = fit$city, members = members, made = made_on[j], season_day = season_day[j], years = length(e),
                                 rmse = sqrt(mean(e^2)), lean = mean(e), lo = unname(quantile(e - mean(e), 0.1)),
                                 hi = unname(quantile(e - mean(e), 0.9)), spread = sd(e)))
  }
  out
}
