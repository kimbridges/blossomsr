# How the published forecasts move, and what a miss would cost the plan
# (chapter "The Forecasts as They Move")

# a month-day on the calendar of one season: November and December fall in the year before
.md_date <- function(md, season = 2027) {
  md[md == "02-29"] <- "02-28"
  as.Date(paste0(ifelse(substr(md, 1, 2) >= "11", season - 1, season), "-", md))
}

# each issue matched to the nearest of a few dates; one issue for a season, city and date
.match_issues <- function(errors, made_on, within = 4) {
  target <- .md_date(made_on)
  day <- .md_date(format(errors$issued, "%m-%d"))
  near <- vapply(seq_along(day), function(i) which.min(abs(as.integer(day[i] - target))), 1L)
  errors$gap <- abs(as.integer(day - target[near]))
  errors$made <- made_on[near]
  errors <- errors[errors$gap <= within, ]
  errors <- errors[order(errors$season, errors$city, errors$made, errors$gap), ]
  errors <- errors[!duplicated(errors[, c("season", "city", "made")]), ]
  errors$gap <- NULL
  rownames(errors) <- NULL
  errors
}

#' The forecaster's typical miss, by the date a forecast was issued
#'
#' Groups the issues in [forecast_errors] around a few dates and gives the
#' typical miss at each. A season counts once for a date, by its nearest issue.
#'
#' @param errors The record of issues (default [forecast_errors]).
#' @param made_on Dates (month-day) to group the issues around.
#' @param within An issue counts for a date when it was made within this many
#'   days of it.
#' @return A data frame: `city`, `made`, `seasons`, `rmse` (the typical miss,
#'   in days), `lean` (the average of forecast minus actual) and `worst`.
#' @export
#' @examples
#' forecast_misses()
forecast_misses <- function(errors = blossomsr::forecast_errors, made_on = c("12-18", "01-10", "01-24", "02-07", "02-21", "03-07"),
                            within = 4) {
  hit <- .match_issues(errors, made_on, within)
  out <- NULL
  for (ct in unique(errors$city)) for (m in made_on) {
    e <- hit$error[hit$city == ct & hit$made == m]
    if (length(e)) {
      out <- rbind(out, data.frame(city = ct, made = m, seasons = length(e), rmse = sqrt(mean(e^2)), lean = mean(e),
                                   worst = max(abs(e)), stringsAsFactors = FALSE))
    }
  }
  out
}

#' Good-viewing days if the bloom runs early or late of the forecast
#'
#' Moves the forecast full-bloom date by a number of days and counts the
#' good-viewing days ([good_days()]) left in each stay.
#'
#' @param stays A data frame of stays: `city`, `from` and `to` (month-day).
#' @param off Days the bloom runs off the forecast: negative is earlier than
#'   forecast, positive later.
#' @param forecast A data frame with `city` and `full`, the forecast date of
#'   full bloom (default: the latest issue in [forecasts]).
#' @param before,after The good-viewing window around full bloom, in days.
#' @return A data frame: `off`, `city` and `days`.
#' @export
#' @examples
#' stays <- trip_plans[trip_plans$plan == "Tokyo first, leaving April 9", ]
#' plan_if_off(stays, off = c(-5, 0, 5))
plan_if_off <- function(stays, off = -12:12, forecast = NULL, before = 2, after = 6) {
  if (is.null(forecast)) {
    forecast <- blossomsr::forecasts
    forecast <- forecast[forecast$issued == max(forecast$issued), ]
  }
  out <- NULL
  for (i in seq_len(nrow(stays))) {
    full <- forecast$full[forecast$city == stays$city[i]]
    out <- rbind(out, data.frame(off = off, city = stays$city[i], days = good_days(full + off, stays$from[i], stays$to[i], before, after),
                                 stringsAsFactors = FALSE))
  }
  out
}

#' Figure: eight seasons of one forecaster's dates, issue by issue
#'
#' One panel for each season. Each line follows a city's forecast from the
#' first issue to the last one before the trees flowered, as days off the date
#' that came true. The mark on the zero line is the day of flowering.
#'
#' @param errors The record of issues (default [forecast_errors]).
#' @param season The year of the spring, which sets the calendar.
#' @return A ggplot.
#' @export
fig_forecast_tracks <- function(errors = blossomsr::forecast_errors, season = 2027) {
  cities <- unique(errors$city)
  errors$date <- .md_date(format(errors$issued, "%m-%d"), season)
  errors$city <- factor(errors$city, levels = cities)
  done <- unique(errors[, c("season", "city", "actual")])
  done$date <- .md_date(format(done$actual, "%m-%d"), season)
  top <- max(errors$error) + 1.5
  low <- min(errors$error) - 1.5
  first <- min(errors$season)
  says <- data.frame(season = c(first, first, sort(unique(errors$season))[2]), date = .md_date("12-12", season), y = c(10, -6.6, 10),
                     label = c("forecast too late", "forecast too early", "large marks: the day\nthe trees flowered"))
  ggplot(errors, aes(date, error, color = city, shape = city)) +
    geom_hline(yintercept = 0, color = "grey30", linewidth = 0.4) +
    geom_line(linewidth = 0.6) + geom_point(size = 1.5) +
    geom_point(data = done, aes(date, 0, color = city, shape = city), size = 2.6, stroke = 0.9, fill = "white") +
    geom_text(data = says, aes(date, y, label = label), inherit.aes = FALSE, hjust = 0, size = 8 / .pt, color = "grey35", lineheight = 0.95) +
    scale_color_manual(values = setNames(.city_colors[seq_along(cities)], cities), name = NULL) +
    scale_shape_manual(values = setNames(c(21, 24)[seq_along(cities)], cities), name = NULL) +
    scale_x_date(breaks = .md_date(c("01-01", "02-01", "03-01"), season), date_labels = "%b",
                 limits = .md_date(c("12-10", "04-02"), season), expand = expansion(mult = 0.01)) +
    scale_y_continuous(breaks = seq(-8, 12, 4), limits = c(low, top), expand = expansion(mult = 0.01)) +
    facet_wrap(~season, ncol = 4) +
    labs(x = "Date the forecast was issued", y = "Days off (forecast minus actual)") +
    .look() + theme(legend.position = "top", legend.justification = "left", legend.margin = margin(0, 0, 0, 0),
                    legend.text = element_text(size = 10), legend.box.spacing = grid::unit(2, "pt"), panel.spacing.x = grid::unit(10, "pt"))
}

#' Figure: how the miss shrinks as flowering comes closer
#'
#' For each city, the forecaster's typical miss by the date of issue, with
#' each season's own miss as a dot, beside our own estimate replayed over the
#' same seasons.
#'
#' @param errors The record of issues (default [forecast_errors]).
#' @param ours Our own estimate over the same seasons (default
#'   [replay_recent]).
#' @param made_on Dates (month-day) to group the issues around.
#' @param season The year of the spring, which sets the calendar.
#' @return A ggplot.
#' @export
fig_miss_by_date <- function(errors = blossomsr::forecast_errors, ours = blossomsr::replay_recent,
                             made_on = c("01-10", "01-24", "02-07", "02-21", "03-07"), season = 2027) {
  hit <- .match_issues(errors, made_on)
  cities <- unique(errors$city)
  hit$miss <- abs(hit$error)
  # seasons with the same miss sit side by side
  key <- paste(hit$city, hit$made, hit$miss)
  k <- stats::ave(seq_along(key), key, FUN = seq_along)
  n <- stats::ave(seq_along(key), key, FUN = length)
  hit$x <- .md_date(hit$made, season) + (k - (n + 1) / 2) * 1.7
  hit$city <- factor(hit$city, levels = cities)
  who <- c("the forecaster", "our own estimate")
  m <- forecast_misses(errors, made_on)
  o <- ours[ours$made %in% made_on, ]
  lines <- rbind(data.frame(city = m$city, made = m$made, rmse = m$rmse, who = who[1]),
                 data.frame(city = o$city, made = o$made, rmse = o$rmse, who = who[2]))
  lines$date <- .md_date(lines$made, season)
  lines$city <- factor(lines$city, levels = cities)
  lines$who <- factor(lines$who, levels = who)
  note <- data.frame(city = factor(cities[1], levels = cities), x = .md_date(made_on[length(made_on)], season) + 5,
                     y = max(hit$miss) - 0.3, label = "each dot: one season's\nforecast for that date")
  ggplot() +
    geom_point(data = hit, aes(x, miss, color = city), size = 1.5, alpha = 0.55) +
    geom_line(data = lines, aes(date, rmse, linetype = who, group = who), linewidth = 0.7, color = "black") +
    geom_point(data = lines, aes(date, rmse, shape = who), size = 2.4, color = "black", fill = "white", stroke = 0.8) +
    geom_text(data = note, aes(x, y, label = label), hjust = 1, vjust = 1, size = 8 / .pt, color = "grey35", lineheight = 0.95) +
    scale_color_manual(values = setNames(.city_colors[seq_along(cities)], cities), guide = "none") +
    scale_linetype_manual(values = setNames(c("solid", "dashed"), who), name = NULL) +
    scale_shape_manual(values = setNames(c(16, 22), who), name = NULL) +
    scale_x_date(breaks = .md_date(made_on, season), labels = .md, expand = expansion(mult = c(0.07, 0.07))) +
    scale_y_continuous(breaks = seq(0, 12, 2), limits = c(-0.4, max(hit$miss) + 0.5), expand = expansion(mult = c(0, 0.02))) +
    facet_wrap(~city, ncol = 2) +
    labs(x = "Date the forecast was made", y = "Days off, early or late") +
    .look() + theme(legend.position = "top", legend.justification = "left", legend.margin = margin(0, 0, 0, 0),
                    legend.text = element_text(size = 10), legend.key.width = grid::unit(28, "pt"), legend.box.spacing = grid::unit(2, "pt"),
                    panel.spacing.x = grid::unit(14, "pt"))
}

#' Figure: the forecast's reach against what the stays can use
#'
#' For each city, the forecast date of full bloom with a band one typical miss
#' either side, by the date the forecast is made. Behind it, the full-bloom
#' dates that leave good-viewing days in the stay: pale for any, darker for
#' the most the stay can hold.
#'
#' @param stays A data frame of stays: `city`, `from` and `to` (month-day).
#' @param forecast A data frame with `city` and `full` (default: the latest
#'   issue in [forecasts]).
#' @param errors The record of issues (default [forecast_errors]).
#' @param made_on Dates (month-day) that set the width of the band.
#' @param marks Dates to mark with a dotted line; the band starts at the
#'   first.
#' @param labels The words for those dates.
#' @param before,after The good-viewing window around full bloom, in days.
#' @return A ggplot.
#' @export
fig_forecast_reach <- function(stays, forecast = NULL, errors = blossomsr::forecast_errors,
                               made_on = c("01-10", "01-24", "02-07", "02-21", "03-07"),
                               marks = c("2026-12-17", "2027-03-20"), labels = c("first forecast", "last free\ncancellation"),
                               before = 2, after = 6) {
  if (is.null(forecast)) {
    forecast <- blossomsr::forecasts
    forecast <- forecast[forecast$issued == max(forecast$issued), ]
  }
  season <- as.integer(format(forecast$full[1], "%Y"))
  cities <- stays$city
  marks <- as.Date(marks)
  miss <- forecast_misses(errors, made_on)
  miss$date <- .md_date(miss$made, season)
  band <- NULL
  ok <- NULL
  for (ct in cities) {
    full <- forecast$full[forecast$city == ct]
    m <- miss[miss$city == ct, ]
    # before the first date on record the band keeps that date's width
    m <- rbind(m[1, ], m)
    m$date[1] <- marks[1]
    band <- rbind(band, data.frame(city = ct, date = m$date, full = full, lo = full - m$rmse, hi = full + m$rmse))
    tol <- plan_if_off(stays[stays$city == ct, ], off = -25:25, forecast = forecast, before = before, after = after)
    some <- range(tol$off[tol$days > 0])
    most <- range(tol$off[tol$days == max(tol$days)])
    ok <- rbind(ok, data.frame(city = ct, kind = c("some", "most"), ymin = full + c(some[1], most[1]) - 0.5,
                               ymax = full + c(some[2], most[2]) + 0.5))
  }
  band$city <- factor(band$city, levels = cities)
  ok$city <- factor(ok$city, levels = cities)
  ok$kind <- factor(ok$kind, levels = c("some", "most"))
  x0 <- marks[1] - 4
  x1 <- max(band$date, marks) + 4
  # the first label sits right of its line, the others left of theirs
  when <- data.frame(date = marks, label = labels, city = factor(cities[1], levels = cities), y = max(ok$ymax) + 1.3,
                     hjust = c(0, rep(1, length(marks) - 1)))
  when$x <- when$date + ifelse(when$hjust == 0, 2, -2)
  says <- data.frame(city = factor(cities[1], levels = cities), x = marks[1] + 2, y = max(band$hi[band$city == cities[1]]) + 0.5,
                     label = "dashed: the forecast\nband: one typical miss either side")
  ggplot() +
    geom_rect(data = ok, aes(xmin = x0, xmax = x1, ymin = ymin, ymax = ymax, fill = kind)) +
    geom_vline(data = data.frame(date = marks), aes(xintercept = date), linetype = "dotted", linewidth = 0.4) +
    geom_ribbon(data = band, aes(date, ymin = lo, ymax = hi, fill = city), alpha = 0.22, show.legend = FALSE) +
    geom_line(data = band, aes(date, lo, color = city), linewidth = 0.6) + geom_line(data = band, aes(date, hi, color = city), linewidth = 0.6) +
    geom_line(data = band, aes(date, full, color = city), linewidth = 0.9, linetype = "22") +
    geom_text(data = when, aes(x, y, label = label, hjust = hjust), vjust = 1, size = 8 / .pt, lineheight = 0.95) +
    geom_text(data = says, aes(x, y, label = label), hjust = 0, vjust = 0, size = 8 / .pt, color = "grey25", lineheight = 0.95) +
    scale_fill_manual(values = c(some = "grey90", most = "grey72", setNames(.city_colors[seq_along(cities)], cities)), breaks = c("some", "most"),
                      labels = c(some = "some good-viewing days in the stay", most = "the most the stay can hold"), name = NULL) +
    scale_color_manual(values = setNames(.city_colors[seq_along(cities)], cities), guide = "none") +
    scale_x_date(breaks = .md_date(c("01-01", "02-01", "03-01"), season), labels = .md, limits = c(x0, x1), expand = expansion(mult = 0)) +
    scale_y_date(date_breaks = "1 week", labels = .md, expand = expansion(mult = c(0.02, 0.02))) +
    facet_wrap(~city, ncol = 2) +
    labs(x = "Date the forecast is made", y = "Date of full bloom") +
    .look() + theme(legend.position = "top", legend.justification = "left", legend.margin = margin(0, 0, 0, 0),
                    legend.text = element_text(size = 10), legend.box.spacing = grid::unit(2, "pt"), panel.spacing.x = grid::unit(14, "pt"))
}
