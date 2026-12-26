#' Sort a day by its weather: dry, some rain or wet
#'
#' Two instruments decide. A wet day has 1 mm of rain or more and less than
#' an hour of sunshine. A day with 1 mm or more and at least an hour of sun
#' is "some rain": the rain fell at night, or it passed. Under 1 mm is dry.
#'
#' @param rain The day's rain, in mm.
#' @param sun The day's sunshine, in hours.
#' @return A character vector: "dry", "some rain" or "wet".
#' @export
#' @examples
#' day_kind(rain = c(0, 3, 12), sun = c(9, 4, 0))
day_kind <- function(rain, sun) {
  ifelse(rain >= 1 & !is.na(sun) & sun < 1, "wet", ifelse(rain >= 1, "some rain", "dry"))
}

.in_stays <- function(weather, stays) {
  md <- format(weather$date, "%m-%d")
  keep <- rep(FALSE, nrow(weather))
  for (i in seq_len(nrow(stays))) keep <- keep | (weather$city == stays$city[i] & md >= stays$from[i] & md <= stays$to[i])
  keep
}

#' The weather of a stay in each past year
#'
#' Counts the dry days, the days with some rain and the wet days that fell
#' inside each stay, year by year, and the longest run of wet days.
#'
#' @param stays A data frame of stays: `city`, `from` and `to` (month-day).
#' @param weather The daily record (default [spring_weather]).
#' @return A data frame: `city`, `year`, `days`, `dry`, `some`, `wet` and
#'   `wet_run` (the longest run of wet days in a row).
#' @export
#' @examples
#' stays <- trip_plans[trip_plans$plan == "Tokyo first, leaving April 9", ]
#' head(stay_weather(stays))
stay_weather <- function(stays, weather = blossomsr::spring_weather) {
  w <- weather[.in_stays(weather, stays), ]
  w$year <- as.integer(format(w$date, "%Y"))
  out <- NULL
  for (cty in unique(stays$city)) {
    for (y in sort(unique(w$year))) {
      d <- w[w$city == cty & w$year == y, ]
      d <- d[order(d$date), ]
      r <- rle(d$daytime == "wet")
      out <- rbind(out, data.frame(city = cty, year = y, days = nrow(d), dry = sum(d$daytime == "dry"),
                                   some = sum(d$daytime == "some rain"), wet = sum(d$daytime == "wet"),
                                   wet_run = if (any(r$values)) max(r$lengths[r$values]) else 0L, stringsAsFactors = FALSE))
    }
  }
  out
}

#' What kind of day follows each kind of day
#'
#' Pairs every day with the next one, inside a stretch of the calendar, and
#' gives the share of tomorrows of each kind.
#'
#' @param weather The daily record (default [spring_weather]).
#' @param from,to The stretch of the calendar (month-day).
#' @return A data frame: `city`, `today`, `tomorrow`, `n` and `share`.
#' @export
#' @examples
#' next_day()
next_day <- function(weather = blossomsr::spring_weather, from = "03-15", to = "04-15") {
  md <- format(weather$date, "%m-%d")
  w <- weather[md >= from & md <= to, ]
  w <- w[order(w$city, w$date), ]
  same <- w$city[-1] == w$city[-nrow(w)] & as.integer(diff(w$date)) == 1L
  pair <- data.frame(city = w$city[-nrow(w)], today = w$daytime[-nrow(w)], tomorrow = w$daytime[-1], stringsAsFactors = FALSE)[same, ]
  kinds <- c("dry", "some rain", "wet")
  out <- NULL
  for (cty in unique(pair$city)) {
    for (a in kinds) {
      p <- pair[pair$city == cty & pair$today == a, ]
      n <- vapply(kinds, function(b) sum(p$tomorrow == b), 0L)
      out <- rbind(out, data.frame(city = cty, today = a, tomorrow = kinds, n = as.integer(n), share = n / sum(n), stringsAsFactors = FALSE))
    }
  }
  rownames(out) <- NULL
  out
}

#' The pace of the bloom: days from first flower to full flower
#'
#' For each year and city, the days between first flowering and full bloom
#' and the mean temperature over those days.
#'
#' @param dates First and full dates (default [bloom_dates]).
#' @param temps Daily mean temperatures (default [station_temps]).
#' @return A data frame: `city`, `year`, `first`, `full`, `days` and `temp`.
#' @export
#' @examples
#' head(bloom_pace())
bloom_pace <- function(dates = blossomsr::bloom_dates, temps = blossomsr::station_temps) {
  out <- dates
  out$days <- as.integer(out$full - out$first)
  out$temp <- vapply(seq_len(nrow(out)), function(i) {
    mean(temps$tmean[temps$city == out$city[i] & temps$date >= out$first[i] & temps$date <= out$full[i]])
  }, 0)
  out
}

#' The weather of the good-viewing days in each past year
#'
#' Takes the days around full bloom in each year and counts how many were
#' dry, had some rain or were wet.
#'
#' @param dates First and full dates (default [bloom_dates]).
#' @param weather The daily record (default [spring_weather]).
#' @param before,after The good-viewing window around full bloom, in days.
#' @return A data frame: `city`, `year`, `days`, `dry`, `some` and `wet`.
#' @export
#' @examples
#' head(viewing_weather())
viewing_weather <- function(dates = blossomsr::bloom_dates, weather = blossomsr::spring_weather, before = 2, after = 6) {
  out <- NULL
  for (i in seq_len(nrow(dates))) {
    d <- weather[weather$city == dates$city[i] & weather$date >= dates$full[i] - before & weather$date <= dates$full[i] + after, ]
    out <- rbind(out, data.frame(city = dates$city[i], year = dates$year[i], days = nrow(d), dry = sum(d$daytime == "dry"),
                                 some = sum(d$daytime == "some rain"), wet = sum(d$daytime == "wet"), stringsAsFactors = FALSE))
  }
  out
}

#' The morning board: what is open on each day of the trip
#'
#' For each day of each stay, and for the bloom opening early, on time or
#' late, counts the places that have something worth going for.
#'
#' @param stays A data frame of stays: `city`, `from` and `to` (month-day).
#' @param forecast A data frame with `city` and `first`, the forecast date of
#'   first flowering (default: the latest issue in [forecasts]).
#' @param off Days the opening runs off the forecast: negative is earlier.
#' @param windows The places and their windows (default [place_windows]).
#' @return A data frame: `off`, `city`, `date`, `day` (days since the main
#'   bloom opened), `stage`, `places` (places with an open window), `items`
#'   (open windows) and `main` (TRUE when Somei-yoshino is among them).
#' @export
#' @examples
#' stays <- trip_plans[trip_plans$plan == "Tokyo first, leaving April 9", ]
#' head(morning_board(stays, off = c(-7, 0, 7)))
morning_board <- function(stays, forecast = NULL, off = c(-10, -5, 0, 5, 10), windows = blossomsr::place_windows) {
  if (is.null(forecast)) {
    forecast <- blossomsr::forecasts
    forecast <- forecast[forecast$issued == max(forecast$issued), ]
  }
  out <- NULL
  for (i in seq_len(nrow(stays))) {
    cty <- stays$city[i]
    opened <- forecast$first[forecast$city == cty]
    season <- as.integer(format(opened, "%Y"))
    dates <- seq(.md_date(stays$from[i], season), .md_date(stays$to[i], season), by = "day")
    w <- windows[windows$city == cty, ]
    for (o in off) {
      for (k in seq_along(dates)) {
        day <- as.integer(dates[k] - (opened + o))
        hit <- w[w$from <= day & w$to >= day, ]
        out <- rbind(out, data.frame(off = o, city = cty, date = dates[k], day = day, stage = as.character(bloom_stage(day)),
                                     places = length(unique(hit$place)), items = nrow(hit), main = any(hit$kind == "main"),
                                     stringsAsFactors = FALSE))
      }
    }
  }
  out
}

.stay_title <- function(stays, season) {
  a <- .md_date(stays$from, season)
  b <- .md_date(stays$to, season)
  same <- format(a, "%m") == format(b, "%m")
  paste0(stays$city, ", ", format(a, "%B "), as.integer(format(a, "%d")), " to ",
         ifelse(same, "", format(b, "%B ")), as.integer(format(b, "%d")))
}

#' Figure: the weather of our dates in each past year
#'
#' One row for each year and one tile for each day of the stays, shaded by
#' the kind of day. The number at the end of a row is that year's dry days.
#'
#' @param stays A data frame of stays: `city`, `from` and `to` (month-day).
#' @param weather The daily record (default [spring_weather]).
#' @param season The year of the spring, which sets the calendar.
#' @return A ggplot.
#' @export
#' @examples
#' stays <- trip_plans[trip_plans$plan == "Tokyo first, leaving April 9", ]
#' fig_trip_weather(stays)
fig_trip_weather <- function(stays, weather = blossomsr::spring_weather, season = 2027) {
  titles <- .stay_title(stays, season)
  w <- weather[.in_stays(weather, stays), ]
  w$year <- as.integer(format(w$date, "%Y"))
  w$x <- as.integer(.md_date(format(w$date, "%m-%d"), season) - .md_date(stays$from[match(w$city, stays$city)], season)) + 1L
  w$panel <- factor(titles[match(w$city, stays$city)], levels = titles)
  w$daytime <- factor(w$daytime, levels = c("dry", "some rain", "wet"))
  n <- stay_weather(stays, weather)
  len <- as.integer(.md_date(stays$to, season) - .md_date(stays$from, season)) + 1L
  n$x <- len[match(n$city, stays$city)] + 1.5
  n$panel <- factor(titles[match(n$city, stays$city)], levels = titles)
  top <- min(w$year) - 1.3
  heads <- unique(w[, c("panel", "x", "city")])
  heads$label <- as.integer(format(.md_date(stays$from[match(heads$city, stays$city)], season) + heads$x - 1L, "%d"))
  heads$year <- top
  count_head <- data.frame(panel = factor(titles, levels = titles), x = len + 1.5, year = top, label = "dry")
  ggplot(w, aes(x, year)) +
    geom_tile(aes(fill = daytime), color = "white", linewidth = 0.5) +
    geom_text(data = n, aes(label = dry), size = 2.9, color = "grey15") +
    geom_text(data = heads, aes(label = label), size = 2.9, color = "grey15") +
    geom_text(data = count_head, aes(label = label), size = 2.9, color = "grey15", fontface = "bold") +
    facet_grid(. ~ panel, scales = "free_x", space = "free_x") +
    scale_fill_manual(values = c(dry = "#F0E9D2", `some rain` = "#8DBCE0", wet = "#1B5A92"), name = NULL) +
    scale_y_reverse(breaks = sort(unique(w$year)), expand = expansion(add = c(0.6, 0.9))) +
    scale_x_continuous(expand = expansion(add = c(0.2, 0.6))) +
    labs(x = NULL, y = NULL) +
    .look() +
    theme(axis.text.x = element_blank(), axis.ticks = element_blank(), axis.line = element_blank(),
          axis.text.y = element_text(size = 8), panel.grid.major.y = element_blank(), legend.position = "bottom",
          legend.text = element_text(size = 9), legend.key.size = grid::unit(0.4, "cm"), panel.spacing.x = grid::unit(0.5, "cm"))
}

#' Figure: a warm week hurries the bloom
#'
#' The days from first flower to full flower against the mean temperature of
#' those days, for each year and city, with a straight-line fit and its 95
#' percent confidence band.
#'
#' @param dates First and full dates (default [bloom_dates]).
#' @param temps Daily mean temperatures (default [station_temps]).
#' @return A ggplot.
#' @export
#' @examples
#' fig_bloom_pace()
fig_bloom_pace <- function(dates = blossomsr::bloom_dates, temps = blossomsr::station_temps) {
  p <- bloom_pace(dates, temps)
  fit <- lm(days ~ temp, p)
  band <- data.frame(temp = seq(min(p$temp), max(p$temp), length.out = 60))
  pr <- predict(fit, band, interval = "confidence")
  band$fit <- pr[, "fit"]
  band$lo <- pr[, "lwr"]
  band$hi <- pr[, "upr"]
  p$city <- factor(p$city, levels = c("Tokyo", "Kyoto"))
  far <- p[p$days == max(p$days) | p$days == min(p$days) & p$temp == max(p$temp[p$days == min(p$days)]), ]
  far$label <- paste(far$city, far$year)
  ggplot(p, aes(temp, days)) +
    geom_ribbon(data = band, aes(x = temp, ymin = lo, ymax = hi), inherit.aes = FALSE, fill = "grey88") +
    geom_line(data = band, aes(temp, fit), color = "grey35", linewidth = 0.6) +
    geom_point(aes(color = city, shape = city), size = 2.6, stroke = 0.9) +
    geom_text(data = far, aes(x = temp + ifelse(temp > mean(p$temp), -0.15, 0.15), label = label, hjust = ifelse(temp > mean(p$temp), 1, 0)),
              size = 3.1, color = "grey25") +
    scale_color_manual(values = c(Tokyo = .blue, Kyoto = .vermilion), name = NULL) +
    scale_shape_manual(values = c(Tokyo = 16, Kyoto = 2), name = NULL) +
    scale_y_continuous(breaks = seq(4, 12, 2), limits = c(4.4, 12.6)) +
    scale_x_continuous(breaks = seq(8, 16, 2), labels = function(v) paste0(v, "\u00b0C")) +
    labs(x = "Mean temperature from first flower to full flower", y = "Days from first flower to full flower") +
    .look() +
    theme(legend.position = "top", legend.justification = "left", legend.text = element_text(size = 10),
          panel.grid.major.x = element_line(color = "grey90", linewidth = 0.3))
}

#' Figure: the morning board
#'
#' For each day of the trip and for the bloom opening early, on time or late,
#' the number of places that have something worth going for. A dark frame
#' marks the days when Somei-yoshino is among them.
#'
#' @param stays A data frame of stays: `city`, `from` and `to` (month-day).
#' @param forecast A data frame with `city` and `first` (default: the latest
#'   issue in [forecasts]).
#' @param off Days the opening runs off the forecast: negative is earlier.
#' @param windows The places and their windows (default [place_windows]).
#' @return A ggplot.
#' @export
#' @examples
#' stays <- trip_plans[trip_plans$plan == "Tokyo first, leaving April 9", ]
#' fig_morning_board(stays)
fig_morning_board <- function(stays, forecast = NULL, off = c(-10, -5, 0, 5, 10), windows = blossomsr::place_windows) {
  b <- morning_board(stays, forecast, off, windows)
  season <- as.integer(format(max(b$date), "%Y"))
  titles <- .stay_title(stays, season)
  b$panel <- factor(titles[match(b$city, stays$city)], levels = titles)
  words <- ifelse(off == 0, "as forecast", paste(abs(off), "days", ifelse(off < 0, "early", "late")))
  b$row <- factor(words[match(b$off, off)], levels = rev(words[order(off)]))
  b$x <- as.integer(b$date - .md_date(stays$from[match(b$city, stays$city)], season)) + 1L
  b$label <- as.integer(format(b$date, "%d"))
  heads <- unique(b[, c("panel", "x", "label")])
  heads$row <- length(off) + 0.85
  ggplot(b, aes(x, as.integer(row))) +
    geom_tile(aes(fill = places), color = "white", linewidth = 0.8) +
    geom_tile(data = b[b$main, ], fill = NA, color = "grey15", linewidth = 0.55, width = 0.9, height = 0.9) +
    geom_text(aes(label = places, color = places >= 6), size = 3.4) +
    geom_text(data = heads, aes(y = row, label = label), size = 2.9, color = "grey15") +
    facet_grid(. ~ panel, scales = "free_x", space = "free_x") +
    scale_fill_gradient(low = "#F4F1E6", high = "#1F7A5A", limits = c(0, NA)) +
    scale_color_manual(values = c(`TRUE` = "white", `FALSE` = "grey15")) +
    scale_y_continuous(breaks = seq_along(off), labels = levels(b$row), expand = expansion(add = c(0.1, 0.5))) +
    scale_x_continuous(expand = expansion(add = 0.2)) +
    labs(x = NULL, y = "If the main bloom opens", caption = "Dark frame: Somei-yoshino is among them.") +
    .look() +
    theme(axis.text.x = element_blank(), axis.ticks = element_blank(), axis.line = element_blank(),
          axis.text.y = element_text(size = 9.5), panel.grid.major.y = element_blank(), panel.spacing.x = grid::unit(1.1, "cm"),
          strip.clip = "off", plot.caption = element_text(size = 9, hjust = 0, color = "grey20"))
}
