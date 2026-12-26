# Scoring a trip plan by its good-viewing days.
# Kim + Claude, 2026-12-22/24.

#' Put dates on one calendar year
#'
#' Years can only be compared on a chart when they share a calendar. This
#' moves each date to the same month and day of one year.
#'
#' @param x Dates, or month-day text such as `"03-24"`.
#' @param year The calendar year to use.
#' @return Dates in `year`.
#' @examples
#' on_calendar(bloom_dates$first[1:3])
#' on_calendar("03-24")
#' @export
on_calendar <- function(x, year = 2027) {
  if (inherits(x, "Date")) x <- format(x, "%m-%d")
  as.Date(paste0(year, "-", x))
}

#' Count the good-viewing days in a stay
#'
#' A day counts as good viewing when it falls from `before` days ahead of
#' full bloom to `after` days past it. The count is the number of such days
#' inside the stay.
#'
#' @param full Full-bloom dates, one for each year.
#' @param from,to The first and last day of the stay, as month-day text
#'   (`"03-28"`). The stay is placed in each year of `full`.
#' @param before,after Days of good viewing before and after full bloom.
#' @return A whole number of days for each year.
#' @examples
#' kyoto <- bloom_dates[bloom_dates$city == "Kyoto", ]
#' good_days(kyoto$full, "03-28", "04-08")
#' @export
good_days <- function(full, from, to, before = 2, after = 6) {
  yr <- format(full, "%Y")
  start <- pmax(full - before, as.Date(paste0(yr, "-", from)))
  end <- pmin(full + after, as.Date(paste0(yr, "-", to)))
  pmax(0L, as.integer(end - start) + 1L)
}

#' Score trip plans against the record
#'
#' Runs each plan against every year of the record, as if the same trip had
#' been taken every spring.
#'
#' @param plans The plans: one row for each stay, with `plan`, `city`, `from`
#'   and `to` (default [trip_plans]).
#' @param bloom The record of full-bloom dates (default [bloom_dates]).
#' @param before,after Days of good viewing before and after full bloom.
#' @return A data frame with one row for each plan, city and year: `plan`,
#'   `city`, `year` and `days`, the good-viewing days.
#' @examples
#' scores <- score_plans()
#' head(scores)
#' @export
score_plans <- function(plans = blossomsr::trip_plans, bloom = blossomsr::bloom_dates, before = 2, after = 6) {
  out <- NULL
  for (i in seq_len(nrow(plans))) {
    b <- bloom[bloom$city == plans$city[i], ]
    out <- rbind(out, data.frame(plan = plans$plan[i], city = plans$city[i], year = b$year,
                                 days = good_days(b$full, plans$from[i], plans$to[i], before, after)))
  }
  out$plan <- factor(out$plan, levels = unique(plans$plan))
  out
}

#' Sum up each plan
#'
#' @param scores The output of [score_plans()].
#' @return One row for each plan and place (each city, then `"either city"`):
#'   the mean number of good-viewing days, and the number of years with none,
#'   with two or more, and with five or more.
#' @examples
#' plan_odds(score_plans())
#' @export
plan_odds <- function(scores) {
  one <- function(plan, where, days) {
    data.frame(plan = plan, where = where, mean_days = round(mean(days), 1), none = sum(days == 0),
               two_plus = sum(days >= 2), five_plus = sum(days >= 5), years = length(days))
  }
  out <- NULL
  for (p in levels(scores$plan)) {
    s <- scores[scores$plan == p, ]
    for (cty in unique(s$city)) out <- rbind(out, one(p, cty, s$days[s$city == cty]))
    out <- rbind(out, one(p, "either city", as.vector(tapply(s$days, s$year, sum))))
  }
  out
}
