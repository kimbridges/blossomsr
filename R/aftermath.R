#' Replay the trip in past years
#'
#' Lays a year's record over the dates of the stays: the day counted from
#' first flowering, whether it fell in the good-viewing days around full
#' bloom, the weather, and how many places had something worth going for.
#' After the trip, the same call with the trip's own year gives what happened.
#'
#' @param stays A data frame of stays: `city`, `from` and `to` (month-day).
#' @param years The years to replay. A year missing from `dates` or from
#'   `weather` is left out.
#' @param dates First and full dates (default [bloom_dates]).
#' @param weather The daily record (default [spring_weather]).
#' @param windows The places and their windows (default [place_windows]).
#' @param before,after The good-viewing window around full bloom, in days.
#' @return A data frame: `year`, `city`, `date`, `day` (days since first
#'   flowering), `good` (TRUE in the good-viewing days), `daytime` (dry, some
#'   rain or wet) and `places` (places with an open window).
#' @export
#' @examples
#' stays <- trip_plans[trip_plans$plan == "Tokyo first, leaving April 9", ]
#' head(trip_replay(stays, 2026))
trip_replay <- function(stays, years, dates = blossomsr::bloom_dates, weather = blossomsr::spring_weather,
                        windows = blossomsr::place_windows, before = 2, after = 6) {
  out <- NULL
  for (y in years) {
    for (i in seq_len(nrow(stays))) {
      cty <- stays$city[i]
      b <- dates[dates$city == cty & dates$year == y, ]
      w <- weather[weather$city == cty, ]
      days <- seq(.md_date(stays$from[i], y), .md_date(stays$to[i], y), by = "day")
      kind <- w$daytime[match(days, w$date)]
      if (nrow(b) != 1 || anyNA(kind)) next
      day <- as.integer(days - b$first)
      win <- windows[windows$city == cty, ]
      places <- vapply(day, function(d) length(unique(win$place[win$from <= d & win$to >= d])), 0L)
      out <- rbind(out, data.frame(year = as.integer(y), city = cty, date = days, day = day,
                                   good = days >= b$full - before & days <= b$full + after,
                                   daytime = kind, places = places, stringsAsFactors = FALSE))
    }
  }
  out
}

#' Score a replay, stay by stay
#'
#' @param replay The output of [trip_replay()].
#' @return A data frame with one row for each year and city: `days`, `good`
#'   (good-viewing days), `dry` (dry days), `good_dry` (days that were both),
#'   `wet_run` (the longest run of wet days) and `least` (the fewest places
#'   open on any day).
#' @export
#' @examples
#' stays <- trip_plans[trip_plans$plan == "Tokyo first, leaving April 9", ]
#' replay_score(trip_replay(stays, 2026))
replay_score <- function(replay) {
  out <- NULL
  for (y in unique(replay$year)) {
    for (cty in unique(replay$city)) {
      d <- replay[replay$year == y & replay$city == cty, ]
      if (nrow(d) == 0) next
      d <- d[order(d$date), ]
      r <- rle(d$daytime == "wet")
      out <- rbind(out, data.frame(year = y, city = cty, days = nrow(d), good = sum(d$good), dry = sum(d$daytime == "dry"),
                                   good_dry = sum(d$good & d$daytime == "dry"),
                                   wet_run = if (any(r$values)) max(r$lengths[r$values]) else 0L,
                                   least = min(d$places), stringsAsFactors = FALSE))
    }
  }
  out
}

#' Figure: the trip, rehearsed on past years
#'
#' One row for each year and one tile for each day of the stays. A tinted
#' tile fell in the good-viewing days around full bloom. A ring marks a day
#' with some rain and a dot a wet day. The number at the end of a row counts
#' the days that were both good viewing and dry.
#'
#' @param stays A data frame of stays: `city`, `from` and `to` (month-day).
#' @param years The years to replay.
#' @param season The year of the trip, which sets the titles.
#' @param ... Passed to [trip_replay()].
#' @return A ggplot.
#' @export
#' @examples
#' stays <- trip_plans[trip_plans$plan == "Tokyo first, leaving April 9", ]
#' fig_rehearsals(stays)
fig_rehearsals <- function(stays, years = 2011:2026, season = 2027, ...) {
  r <- trip_replay(stays, years, ...)
  titles <- .stay_title(stays, season)
  r$panel <- factor(titles[match(r$city, stays$city)], levels = titles)
  r$x <- as.integer(r$date - .md_date(stays$from[match(r$city, stays$city)], r$year)) + 1L
  r$viewing <- factor(ifelse(r$good, "good viewing", "outside it"), levels = c("good viewing", "outside it"))
  s <- replay_score(r)
  len <- as.integer(.md_date(stays$to, season) - .md_date(stays$from, season)) + 1L
  s$x <- len[match(s$city, stays$city)] + 1.6
  s$panel <- factor(titles[match(s$city, stays$city)], levels = titles)
  top <- min(r$year) - 1.3
  heads <- unique(r[, c("panel", "x", "city")])
  heads$label <- as.integer(format(.md_date(stays$from[match(heads$city, stays$city)], season) + heads$x - 1L, "%d"))
  heads$year <- top
  count_head <- data.frame(panel = factor(titles, levels = titles), x = len + 1.6, year = top, label = "good\nand dry")
  rain <- r[r$daytime != "dry", ]
  rain$daytime <- factor(rain$daytime, levels = c("some rain", "wet"))
  ggplot(r, aes(x, year)) +
    geom_tile(aes(fill = viewing), color = "white", linewidth = 0.6) +
    geom_point(data = rain, aes(shape = daytime), color = "#1B5A92", size = 2.1, stroke = 0.9) +
    geom_text(data = s, aes(label = good_dry), size = 3, color = "grey15") +
    geom_text(data = heads, aes(label = label), size = 2.9, color = "grey15") +
    geom_text(data = count_head, aes(label = label), size = 2.7, color = "grey15", fontface = "bold", lineheight = 0.85, vjust = 0.35) +
    facet_grid(. ~ panel, scales = "free_x", space = "free_x") +
    scale_fill_manual(values = c(`good viewing` = "#F4BFCB", `outside it` = "grey93"), name = NULL) +
    scale_shape_manual(values = c(`some rain` = 1, wet = 16), name = NULL) +
    scale_y_reverse(breaks = sort(unique(r$year)), expand = expansion(add = c(0.6, 1))) +
    scale_x_continuous(expand = expansion(add = c(0.2, 0.9))) +
    labs(x = NULL, y = NULL) +
    .look() +
    theme(axis.text.x = element_blank(), axis.ticks = element_blank(), axis.line = element_blank(),
          axis.text.y = element_text(size = 8.5), panel.grid.major.y = element_blank(), legend.position = "bottom",
          legend.text = element_text(size = 9), legend.key.size = grid::unit(0.4, "cm"), panel.spacing.x = grid::unit(0.5, "cm"))
}
