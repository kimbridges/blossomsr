# One function for each figure in the document. Each returns a ggplot.
# Kim + Claude, 2026-12-24.

.blue <- "#0072B2"
.vermilion <- "#D55E00"
.city_colors <- c("#0072B2", "#D55E00", "#009E73", "#CC79A7")

# one look for the whole set
.look <- function() {
  theme_classic(base_size = 11) +
    theme(axis.text = element_text(size = 9, color = "black"), strip.background = element_blank(),
          strip.text = element_text(size = 11, hjust = 0), plot.title = element_text(size = 11),
          panel.grid.major.y = element_line(color = "grey90", linewidth = 0.3), legend.position = "none")
}

# a date as "Feb 3"
.md <- function(x) gsub("  ", " ", format(x, "%b %e"))

#' Figure: a place and a calendar
#'
#' A sketch that places seasonal events by how long the viewing window stays
#' open and how well its dates can be known ahead. The positions are
#' judgments, not measurements.
#'
#' @param events The events and their positions (default [seasonal_events]).
#'   Change a row to move its point.
#' @return A ggplot.
#' @export
fig_place_calendar <- function(events = blossomsr::seasonal_events) {
  ggplot(events, aes(window, known_ahead)) +
    geom_point(aes(color = focus), size = 4) +
    geom_text(aes(label = event, color = focus), hjust = 0, nudge_x = 0.025, size = 11 / .pt) +
    scale_color_manual(values = c(`TRUE` = .vermilion, `FALSE` = "grey25")) +
    scale_x_continuous(limits = c(0, 1.12), breaks = NULL, expand = c(0, 0)) + scale_y_continuous(limits = c(0, 1), breaks = NULL, expand = c(0, 0)) +
    labs(x = "How long the window stays open  (short \u2192 long)", y = "How well the dates can be\nknown ahead  (poorly \u2192 well)") + .look() +
    theme(panel.grid.major.y = element_blank(), axis.title = element_text(size = 11))
}

#' Figure: the record, year by year, with the days of a trip
#'
#' Each row is a year. The open circle is first flowering, the dot is full
#' bloom and the bar is the good-viewing days around full bloom. Gray bands
#' mark the days spent in each city.
#'
#' @param bloom The record (default [bloom_dates]).
#' @param stays The stays to mark: `city`, `from` and `to` (default: the
#'   booked plan in [trip_plans]). Cities are drawn in this order.
#' @param before,after Days of good viewing before and after full bloom.
#' @return A ggplot.
#' @export
fig_sixteen_years <- function(bloom = blossomsr::bloom_dates,
                              stays = blossomsr::trip_plans[blossomsr::trip_plans$plan == "Tokyo first, leaving April 9", ],
                              before = 2, after = 6) {
  cities <- unique(stays$city)
  record <- bloom[bloom$city %in% cities, ]
  record$first <- on_calendar(record$first)
  record$full <- on_calendar(record$full)
  record$good_from <- record$full - before
  record$good_to <- record$full + after
  record$city <- factor(record$city, levels = cities)
  stays <- data.frame(city = factor(stays$city, levels = cities), xmin = on_calendar(stays$from) - 0.5, xmax = on_calendar(stays$to) + 0.5)
  # words for the marks, above the first row; words for the bands, below the last
  top <- record[record$city == cities[1], ]
  top <- top[which.min(top$year), ]
  key <- data.frame(city = factor(cities[1], levels = cities), year = min(record$year) - 1,
                    date = c(top$first - 0.6, top$full - 0.7, top$full + 0.9), hjust = c(1, 1, 0),
                    label = c("first flower", "full bloom", "good viewing"))
  wide <- as.numeric(stays$xmax - stays$xmin) >= 7
  band <- data.frame(city = stays$city, year = max(record$year) + 1.1, hjust = ifelse(wide, 0.5, 1), label = paste("our days in", stays$city))
  band$date <- stays$xmin - 0.5
  band$date[wide] <- (stays$xmin + ((stays$xmax - stays$xmin) / 2))[wide]
  from <- min(record$first, stays$xmin) - 5
  to <- max(record$good_to, stays$xmax) + 2
  ggplot(record) +
    geom_rect(data = stays, aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf), fill = "grey88") +
    geom_segment(aes(x = first, xend = good_to, y = year, yend = year, color = city), linewidth = 0.4) +
    geom_segment(aes(x = good_from - 0.5, xend = good_to + 0.5, y = year, yend = year, color = city), linewidth = 2.6) +
    geom_point(aes(first, year, color = city), shape = 21, fill = "white", size = 2, stroke = 0.8) +
    geom_point(aes(full, year), color = "black", size = 1.3) +
    geom_text(data = key, aes(date, year, label = label, hjust = hjust), size = 9.5 / .pt) +
    geom_text(data = band, aes(date, year, label = label, hjust = hjust), size = 9.5 / .pt, color = "grey25") +
    scale_color_manual(values = setNames(.city_colors[seq_along(cities)], cities)) +
    scale_x_date(breaks = seq(from + 1, to, by = "week"), labels = .md, limits = c(from, to)) +
    scale_y_continuous(trans = "reverse", breaks = sort(unique(record$year)), limits = c(max(record$year) + 1.5, min(record$year) - 1.4), expand = c(0, 0)) +
    facet_wrap(~city, ncol = 1) + labs(x = NULL, y = NULL) + .look() + theme(panel.grid.major.y = element_blank())
}

#' Figure: plans compared, year by year
#'
#' One dot for each year's count of good-viewing days under each plan, in
#' one city and in either city, with the mean beside the dots. The last plan
#' is drawn in black.
#'
#' @param scores The output of [score_plans()].
#' @param focus The city shown in the upper panel.
#' @return A ggplot.
#' @export
fig_three_plans <- function(scores = score_plans(), focus = "Kyoto") {
  names_in <- levels(scores$plan)
  names_out <- sub(", ", ",\n", names_in)
  in_focus <- paste("Good-viewing days in", focus)
  one_city <- scores[scores$city == focus, c("plan", "year", "days")]
  one_city$where <- in_focus
  either <- stats::aggregate(days ~ plan + year, scores, sum)
  either$where <- "Good-viewing days in either city"
  plans <- rbind(one_city, either[, c("plan", "year", "days", "where")])
  plans$where <- factor(plans$where, levels = c(in_focus, "Good-viewing days in either city"))
  # years with the same count sit side by side, so every year can be seen
  plans <- plans[order(plans$where, plans$plan, plans$days, plans$year), ]
  group <- paste(plans$where, plans$plan, plans$days)
  rank <- stats::ave(seq_along(group), group, FUN = seq_along)
  size <- stats::ave(seq_along(group), group, FUN = length)
  plans$x <- as.integer(plans$plan) + ((rank - ((size + 1) / 2)) * 0.05)
  plans$trip <- plans$plan == names_in[length(names_in)]
  means <- stats::aggregate(days ~ plan + where, plans, mean)
  means$label <- paste("mean", format(round(means$days, 1), nsmall = 1))
  ggplot(plans, aes(x, days)) + geom_point(aes(color = trip), size = 1.9) +
    geom_point(data = means, aes(x = as.integer(plan) + 0.36), shape = 18, size = 3.2, color = .vermilion) +
    geom_text(data = means, aes(x = as.integer(plan) + 0.42, label = label), hjust = 0, size = 9.5 / .pt, color = "#A14500") +
    scale_color_manual(values = c(`TRUE` = "black", `FALSE` = "grey55")) +
    scale_x_continuous(breaks = seq_along(names_in), labels = names_out, limits = c(0.55, length(names_in) + 0.85)) + scale_y_continuous(breaks = seq(0, 30, 3)) +
    facet_wrap(~where, ncol = 1) + labs(x = NULL, y = "Days") + .look()
}

#' Figure: one season, two steps
#'
#' Panel A: the daily temperature, with the December-January window shaded
#' and its mean drawn. Panel B: the count of warmth from its starting day
#' to the threshold, and the recorded first flowering.
#'
#' @param city,year The city and the year of the spring.
#' @param settings The fitted settings (default [two_step_fit]).
#' @param temps Daily temperatures (default [model_temps()]).
#' @param flowering The record of first flowering (default [first_flowering]).
#' @param until The last day to draw, as month-day text.
#' @return A ggplot.
#' @export
fig_two_steps <- function(city = "Kyoto", year = 2026, settings = blossomsr::two_step_fit, temps = model_temps(),
                          flowering = blossomsr::first_flowering, until = "04-08") {
  b <- settings[settings$city == city, ]
  season <- season_temps(city, year, temps)
  days <- season$date
  temp <- season$tmean
  run <- run_two_steps(temp, b)
  flowered <- flowering$first[flowering$city == city & flowering$year == year]
  show <- days <= as.Date(paste0(year, "-", until))
  counting <- show & (seq_along(days) >= run$start)
  pA <- "A  Daily mean temperature (\u00b0C)"
  pB <- "B  The count of warmth"
  d <- rbind(data.frame(date = days[show], panel = pA, value = temp[show]),
             data.frame(date = days[counting], panel = pB, value = run$running[counting]))
  band <- data.frame(panel = pA, xmin = days[min(.winter)], xmax = days[max(.winter)], mean = run$winter_mean)
  marks <- rbind(
    data.frame(panel = pA, date = days[min(.winter)] + 2, value = max(temp[show]) - 1.2, hjust = 0, color = .blue,
               label = paste0("winter step\nDec-Jan mean ", format(round(run$winter_mean, 1), nsmall = 1), "\u00b0C")),
    data.frame(panel = pB, date = days[run$start] - 2, value = b$threshold * 0.55, hjust = 1, color = .vermilion,
               label = paste0("the count begins\n", .md(days[run$start]))),
    data.frame(panel = pB, date = days[min(.winter)] + 2, value = b$threshold + 2.2, hjust = 0, color = "black", label = "threshold"),
    data.frame(panel = pB, date = flowered + 2, value = b$threshold * 0.2, hjust = 0, color = "black",
               label = paste0("first flower\n", .md(flowered))))
  ggplot(d, aes(date, value)) +
    geom_rect(data = band, aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf), inherit.aes = FALSE, fill = .blue, alpha = 0.10) +
    geom_segment(data = band, aes(x = xmin, xend = xmax, y = mean, yend = mean), inherit.aes = FALSE, color = .blue, linewidth = 0.9) +
    geom_hline(data = data.frame(panel = pB, y = b$threshold), aes(yintercept = y), linetype = "dashed", linewidth = 0.4) +
    geom_vline(data = data.frame(panel = c(pA, pB), x = days[run$start]), aes(xintercept = x), color = .vermilion, linewidth = 0.4) +
    geom_vline(data = data.frame(panel = c(pA, pB), x = flowered), aes(xintercept = x), color = "black", linewidth = 0.4) +
    geom_line(aes(color = panel), linewidth = 0.6) +
    geom_point(data = data.frame(panel = pB, date = days[run$called], value = run$running[run$called]), color = .vermilion, size = 2.2) +
    geom_text(data = marks, aes(label = label, hjust = hjust), color = marks$color, size = 10 / .pt, lineheight = 0.95, vjust = 0.5) +
    scale_color_manual(values = setNames(c("grey35", .vermilion), c(pA, pB))) +
    scale_x_date(date_breaks = "1 month", date_labels = "%b", expand = expansion(mult = c(0.01, 0.02))) +
    facet_wrap(~panel, ncol = 1, scales = "free_y") + labs(x = NULL, y = NULL) + .look()
}

#' Figure: what a day is worth at each temperature
#'
#' @param k The temperature constant passed to [dts_weight()].
#' @return A ggplot.
#' @export
fig_day_weights <- function(k = 9500) {
  curve <- data.frame(temp = seq(0, 24, by = 0.25))
  curve$weight <- dts_weight(curve$temp, k)
  marks <- data.frame(temp = c(5, 10, 15, 20))
  marks$weight <- dts_weight(marks$temp, k)
  marks$label <- format(round(marks$weight, 1), nsmall = 1)
  ggplot(curve, aes(temp, weight)) + geom_hline(yintercept = 1, color = "grey70", linewidth = 0.3) +
    geom_line(color = .vermilion, linewidth = 0.9) + geom_point(data = marks, color = .vermilion, size = 2.2) +
    geom_text(data = marks, aes(label = label), nudge_x = -0.5, nudge_y = 0.14, size = 10 / .pt) +
    scale_x_continuous(breaks = seq(0, 24, 5)) + scale_y_continuous(breaks = 0:3) + expand_limits(y = 0) +
    labs(x = "The day\u0027s mean temperature (\u00b0C)", y = "What the day adds\n(in days at 15\u00b0C)") + .look()
}

#' Figure: how far off, by the date the estimate is made
#'
#' For each city, a band holding the middle 80 percent of the misses in the
#' replayed seasons, from mid-December to late March.
#'
#' @param tests The replay results (default [replay_tests]).
#' @param members Which replay to draw: the number of stand-in years.
#' @param marks Dates to mark with a dotted line.
#' @param labels The words for those dates.
#' @param season The year of the spring, which sets the calendar.
#' @return A ggplot.
#' @export
fig_how_early <- function(tests = blossomsr::replay_tests, members = 15, marks = c("2026-12-22", "2027-03-20"),
                          labels = c("we booked", "last free\ncancellation"), season = 2027) {
  tests <- tests[tests$members == members, ]
  cities <- unique(tests$city)
  tests$date <- as.Date(paste0(season - 1, "-11-01")) + tests$season_day - 1
  tests$city <- factor(tests$city, levels = cities)
  when <- data.frame(date = as.Date(marks), label = labels, city = factor(cities[1], levels = cities))
  # the first label sits right of its line, the others left of theirs
  when$hjust <- c(0, rep(1, length(marks) - 1))
  when$x <- when$date + ifelse(when$hjust == 0, 1.5, -1.5)
  # label a date on the axis only when it is at least ten days after the last one labeled
  made <- sort(unique(tests$date))
  keep <- made[1]
  for (d in as.list(made[-1])) if (as.numeric(d - keep[length(keep)]) >= 10) keep <- c(keep, d)
  ggplot(tests, aes(date)) + geom_hline(yintercept = 0, color = "grey40", linewidth = 0.3) +
    geom_vline(data = data.frame(date = when$date), aes(xintercept = date), linetype = "dotted", linewidth = 0.4) +
    geom_ribbon(aes(ymin = lo, ymax = hi, fill = city), alpha = 0.30) + geom_line(aes(y = lo, color = city), linewidth = 0.5) + geom_line(aes(y = hi, color = city), linewidth = 0.5) +
    geom_text(data = when, aes(x = x, y = -8.4, label = label, hjust = hjust), size = 10 / .pt, lineheight = 0.95) +
    scale_fill_manual(values = setNames(.city_colors[seq_along(cities)], cities)) + scale_color_manual(values = setNames(.city_colors[seq_along(cities)], cities)) +
    scale_x_date(breaks = keep, labels = .md, expand = expansion(mult = c(0.02, 0.02))) + scale_y_continuous(breaks = seq(-8, 8, 4), limits = c(-9.5, 9)) +
    facet_wrap(~city, ncol = 1) + labs(x = "Date the estimate is made", y = "Days off (estimate minus actual)") + .look()
}

#' Figure: winter temperature at seven reference stations and in two cities
#'
#' Yearly November-January means as thin lines, with straight-line trends
#' and their 95 percent confidence bands.
#'
#' @param winters The winter temperatures (default [winter_temps]).
#' @return A ggplot.
#' @export
fig_winter_measure <- function(winters = blossomsr::winter_temps) {
  d <- rbind(data.frame(season = winters$season, series = "Seven stations", t = winters$seven_stations),
             data.frame(season = winters$season, series = "Tokyo", t = winters$tokyo_own),
             data.frame(season = winters$season, series = "Kyoto", t = winters$kyoto_own))
  cols <- c("Seven stations" = "#333333", "Tokyo" = .blue, "Kyoto" = .vermilion)
  last <- max(winters$season)
  ends <- do.call(rbind, lapply(split(d, d$series), function(x) {
    data.frame(series = x$series[1], season = last + 1.5, t = unname(predict(lm(t ~ season, x), data.frame(season = last))))
  }))
  # keep the end labels apart
  ends <- ends[order(ends$t), ]
  for (j in 2:nrow(ends)) ends$t[j] <- max(ends$t[j], ends$t[j - 1] + 0.42)
  ggplot(d, aes(season, t, color = series, fill = series)) +
    geom_line(linewidth = 0.35, alpha = 0.55) +
    geom_smooth(method = "lm", formula = y ~ x, linewidth = 0.9, alpha = 0.15, level = 0.95) +
    geom_text(data = ends, aes(label = series), hjust = 0, size = 11 / .pt) +
    scale_color_manual(values = cols) + scale_fill_manual(values = cols) +
    scale_x_continuous(breaks = seq(1960, 2020, 20), expand = expansion(mult = c(0.02, 0.01))) +
    scale_y_continuous(breaks = 5:12) + coord_cartesian(clip = "off") +
    labs(title = "Winter temperature, November to January", subtitle = "Seven reference stations, and Tokyo\u0027s and Kyoto\u0027s own stations",
         x = "Year of the spring that follows", y = "Mean temperature (\u00b0C)") +
    theme_classic(base_size = 11) +
    theme(legend.position = "none", plot.margin = margin(8, 92, 6, 6), plot.title = element_text(size = 11), plot.subtitle = element_text(size = 10),
          axis.title = element_text(size = 11), axis.text = element_text(size = 9, color = "black"),
          panel.grid.major.y = element_line(color = "grey90", linewidth = 0.3))
}

#' Figure: who the viewing was for
#'
#' Each row is a step in the history of cherry-blossom viewing, with a bar
#' from its year to the present. Gray bars are gatherings by invitation; red
#' bars are open to the public.
#'
#' @param milestones The steps (default [viewing_milestones]).
#' @param until The year the bars run to.
#' @return A ggplot.
#' @export
fig_widening_circle <- function(milestones = blossomsr::viewing_milestones, until = 2027) {
  m <- milestones[order(milestones$year), ]
  n <- nrow(m)
  # the oldest step at the top
  m$row <- n + 1 - seq_len(n)
  m$kind <- ifelse(m$public, "open to the public", "by invitation")
  # name each kind once, above its first bar
  tags <- m[!duplicated(m$kind), ]
  from <- floor(min(m$year) / 100) * 100 - 100
  # how long the gatherings were by invitation, to the nearest century
  wait <- round(min(m$year[m$public]) - min(m$year), -2)
  note <- data.frame(year = from + 25, row = 2.5, label = paste0("For about ", wait, " years the gatherings\nwere by invitation."))
  ggplot(m, aes(y = row)) +
    geom_segment(aes(x = year, xend = until, yend = row, color = public), linewidth = 5, lineend = "butt") +
    geom_text(aes(x = year - 14, label = year), hjust = 1, size = 9 / .pt, color = "black") +
    geom_text(data = tags, aes(x = year, y = row + 0.36, label = kind), hjust = 0, size = 9 / .pt, color = "grey25") +
    geom_text(data = note, aes(x = year, label = label), hjust = 0, size = 9 / .pt, color = "grey25", lineheight = 1) +
    scale_color_manual(values = c(`TRUE` = .vermilion, `FALSE` = "grey45")) +
    scale_x_continuous(limits = c(from, until + 20), breaks = seq(from + 100, 2000, 200), expand = c(0, 0)) +
    scale_y_continuous(breaks = m$row, labels = paste0(m$what, "\n", m$who_for), limits = c(0.5, n + 0.7), expand = c(0, 0)) +
    labs(x = "Year", y = NULL) + .look() +
    theme(panel.grid.major.y = element_blank(), axis.text.y = element_text(size = 9, lineheight = 1), axis.ticks.y = element_blank(), axis.line.y = element_blank())
}

# the stays of one plan as bands on the calendar
.stay_bands <- function(stays, cities, year) {
  s <- stays[stays$city %in% cities, ]
  data.frame(city = s$city, xmin = on_calendar(s$from, year) - 0.5, xmax = on_calendar(s$to, year) + 0.5, stringsAsFactors = FALSE)
}

#' Figure: fifty cultivars on the calendar of a trip
#'
#' Each row is a cultivar. Its bar runs from first flowering to the end of
#' flowering and its dot marks full bloom, placed on the calendar by the day
#' the main bloom (Somei-yoshino) opens in each city. Gray bands mark the
#' days of a stay. Give other cities, dates or stays to plan another trip.
#'
#' @param opened The date the main bloom opens in each city, named by city.
#' @param stays The stays to mark: `city`, `from` and `to` (default: the
#'   booked plan in [trip_plans]).
#' @param cultivars The measured dates (default [cultivar_dates]).
#' @param year The year of the trip.
#' @return A ggplot.
#' @export
fig_variety_calendar <- function(opened, stays = blossomsr::trip_plans[blossomsr::trip_plans$plan == "Tokyo first, leaving April 9", ],
                                 cultivars = blossomsr::cultivar_dates, year = 2027) {
  cities <- names(opened)
  v <- cultivars[!is.na(cultivars$days_first), ]
  v <- v[order(v$days_first, v$days_full), ]
  v$row <- rev(seq_len(nrow(v)))
  head <- function(ct) paste0(ct, ", if the main bloom opens ", .md(as.Date(opened[[ct]])))
  d <- do.call(rbind, lapply(cities, function(ct) {
    o <- as.Date(opened[[ct]])
    data.frame(panel = head(ct), row = v$row, first = o + v$days_first, full = o + v$days_full, end = o + v$days_end,
               focus = v$cultivar == "Somei-yoshino", stringsAsFactors = FALSE)
  }))
  heads <- vapply(cities, head, character(1))
  d$panel <- factor(d$panel, levels = heads)
  bands <- .stay_bands(stays, cities, year)
  bands$panel <- factor(heads[match(bands$city, cities)], levels = heads)
  ggplot(d) +
    geom_rect(data = bands, aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf), fill = "grey86") +
    geom_segment(aes(x = first, xend = end, y = row, yend = row, color = focus), linewidth = 1.5) +
    geom_point(aes(x = full, y = row, color = focus), size = 1.5) +
    facet_wrap(~panel, nrow = 1) +
    scale_color_manual(values = c(`TRUE` = .vermilion, `FALSE` = "grey35")) +
    scale_x_date(breaks = seq(as.Date(paste0(year, "-03-01")), by = "1 month", length.out = 3), labels = .md, limits = c(min(d$first) - 3, max(d$end) + 4), expand = c(0, 0)) +
    scale_y_continuous(breaks = v$row, labels = v$cultivar, expand = expansion(add = 0.8)) +
    labs(x = NULL, y = NULL, subtitle = "Bar: first flower to last. Dot: full bloom. Red: Somei-yoshino. Gray band: our days in the city.") + .look() +
    theme(axis.text.y = element_text(size = 8), plot.subtitle = element_text(size = 9), panel.grid.major.x = element_line(color = "grey90", linewidth = 0.3),
          panel.grid.major.y = element_line(color = "grey94", linewidth = 0.25), panel.spacing = grid::unit(16, "pt"))
}

#' Figure: when each place is worth going for
#'
#' Each row is a place. Its bars are the days each kind of cherry there is
#' worth going for, placed on the calendar by the day the main bloom opens
#' in its city. Gray bands mark the days of a stay; the words at the right
#' give the weekday crowding. Faint bars rest on a stand-in cultivar.
#'
#' @param opened The date the main bloom opens in each city, named by city.
#' @param stays The stays to mark (default: the booked plan in [trip_plans]).
#' @param places,crowding The lookups (defaults [place_windows] and
#'   [place_crowding]).
#' @param year The year of the trip.
#' @return A ggplot.
#' @export
fig_place_windows <- function(opened, stays = blossomsr::trip_plans[blossomsr::trip_plans$plan == "Tokyo first, leaving April 9", ],
                              places = blossomsr::place_windows, crowding = blossomsr::place_crowding, year = 2027) {
  cities <- names(opened)
  kinds <- c("early", "main", "weeping", "late")
  lane <- c(early = 0.27, main = 0.09, weeping = -0.09, late = -0.27)
  words <- c("uncrowded", "somewhat crowded", "crowded", "very crowded")
  # one row for each place, the cities one under another with a line between for the city's name
  rows <- unique(places[places$city %in% cities, c("city", "place")])
  rows <- rows[order(match(rows$city, cities)), ]
  rows$row <- nrow(rows) + length(cities) - seq_len(nrow(rows)) - match(rows$city, cities) + 1
  p <- merge(places[places$city %in% cities, ], rows, by = c("city", "place"))
  o <- as.Date(unlist(opened[p$city]))
  p$xmin <- o + p$from - 0.5
  p$xmax <- o + p$to + 0.5
  p$y <- p$row + lane[p$kind]
  p$kind <- factor(p$kind, levels = kinds)
  bands <- .stay_bands(stays, cities, year)
  bands$ymin <- vapply(bands$city, function(ct) min(rows$row[rows$city == ct]) - 0.5, numeric(1))
  bands$ymax <- vapply(bands$city, function(ct) max(rows$row[rows$city == ct]) + 0.5, numeric(1))
  heads <- data.frame(city = cities, row = vapply(cities, function(ct) max(rows$row[rows$city == ct]) + 1, numeric(1)), stringsAsFactors = FALSE)
  heads$label <- paste0(heads$city, ", if the main bloom opens ", .md(as.Date(unlist(opened[heads$city]))))
  heads$date <- min(p$xmin)
  rate <- merge(rows, crowding, by = c("city", "place"), all.x = TRUE)
  rate$label <- ifelse(is.na(rate$weekday), "not rated", words[rate$weekday])
  rate$date <- max(p$xmax) + 1.5
  top <- data.frame(date = max(p$xmax) + 1.5, row = max(heads$row), label = "on weekdays:")
  march <- as.Date(paste0(year, "-03-01"))
  # weekly ticks, or every second week when the windows span more than two months
  span <- as.numeric(max(p$xmax) - min(p$xmin))
  step <- if (span > 60) 14 else 7
  ggplot(p) +
    geom_rect(data = bands, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax), fill = "grey86") +
    geom_rect(aes(xmin = xmin, xmax = xmax, ymin = y - 0.07, ymax = y + 0.07, fill = kind, alpha = rough)) +
    geom_text(data = heads, aes(x = date, y = row, label = label), hjust = 0, size = 10 / .pt, fontface = "bold") +
    geom_text(data = rate, aes(x = date, y = row, label = label), hjust = 0, size = 8 / .pt, color = "grey25") +
    geom_text(data = top, aes(x = date, y = row, label = label), hjust = 0, size = 8 / .pt, color = "grey25") +
    scale_fill_manual(values = c(early = .blue, main = .vermilion, weeping = "#CC79A7", late = "#009E73"), name = NULL) +
    scale_alpha_manual(values = c(`FALSE` = 1, `TRUE` = 0.4), guide = "none") +
    scale_x_date(breaks = seq(march - step * ceiling(as.numeric(march - min(p$xmin)) / step), max(p$xmax), by = step), labels = .md, limits = c(min(p$xmin) - 1, max(p$xmax) + ceiling(0.3 * span)), expand = c(0, 0)) +
    scale_y_continuous(breaks = rows$row, labels = rows$place, expand = expansion(add = 0.3)) +
    labs(x = NULL, y = NULL, subtitle = "In each row, top to bottom: early, main, weeping, late. Gray band: our days in the city.") + .look() +
    theme(legend.position = "top", legend.justification = "left", legend.key.size = grid::unit(9, "pt"), legend.text = element_text(size = 9), plot.subtitle = element_text(size = 9),
          panel.grid.major.x = element_line(color = "grey90", linewidth = 0.3), panel.grid.major.y = element_blank())
}

#' Figure: a map of the places in one city
#'
#' The places as labeled points on a street map, with the city's main station
#' as a landmark. The map tiles are fetched when the figure is drawn, so
#' this needs a network connection and the packages sf, maptiles, tidyterra
#' and ggrepel.
#'
#' @param city "Tokyo" or "Kyoto".
#' @param sites The points (default [place_sites]).
#' @param zoom The tile zoom level; higher is sharper and slower.
#' @param provider The tile style, as named by maptiles.
#' @param margin Space around the points, in meters.
#' @return A ggplot.
#' @export
fig_places_map <- function(city, sites = blossomsr::place_sites, zoom = 12, provider = "OpenStreetMap", margin = 1500) {
  for (p in c("sf", "maptiles", "tidyterra", "ggrepel")) {
    if (!requireNamespace(p, quietly = TRUE)) stop("fig_places_map() needs the package ", p, call. = FALSE)
  }
  s <- sites[sites$city == city, ]
  pts <- sf::st_transform(sf::st_as_sf(s, coords = c("lon", "lat"), crs = 4326), 3857)
  xy <- sf::st_coordinates(pts)
  s$x <- xy[, 1]
  s$y <- xy[, 2]
  box <- sf::st_bbox(c(xmin = min(s$x) - margin, ymin = min(s$y) - margin, xmax = max(s$x) + margin, ymax = max(s$y) + margin), crs = sf::st_crs(3857))
  tiles <- maptiles::get_tiles(sf::st_as_sfc(box), provider = provider, zoom = zoom, crop = TRUE)
  # a scale bar: true ground distance, allowing for the stretch of this projection at the city's latitude
  stretch <- 1 / cos(mean(s$lat) * pi / 180)
  wide <- (box[["xmax"]] - box[["xmin"]]) / stretch / 1000
  km <- max(c(1, 2, 5, 10)[c(1, 2, 5, 10) <= wide / 4])
  bar <- data.frame(x = box[["xmin"]] + 0.28 * (box[["xmax"]] - box[["xmin"]]), y = box[["ymin"]] + 0.05 * (box[["ymax"]] - box[["ymin"]]))
  bar$xend <- bar$x + km * 1000 * stretch
  bar$label <- paste(km, "km")
  ggplot() +
    tidyterra::geom_spatraster_rgb(data = tiles, maxcell = 4e6, alpha = 0.7) +
    geom_segment(data = bar, aes(x = x, xend = xend, y = y, yend = y), linewidth = 2.4, color = "white", lineend = "square") +
    geom_segment(data = bar, aes(x = x, xend = xend, y = y, yend = y), linewidth = 1, color = "black") +
    geom_label(data = bar, aes(x = (x + xend) / 2, y = y, label = label), vjust = -0.5, size = 8 / .pt, label.size = 0, fill = "white", alpha = 0.85, label.padding = grid::unit(1.5, "pt")) +
    geom_point(data = s, aes(x, y, shape = role, color = role), size = 2.6, stroke = 1) +
    ggrepel::geom_label_repel(data = s, aes(x, y, label = place, color = role), size = 9 / .pt, label.size = 0, label.padding = grid::unit(1.5, "pt"),
                              fill = "white", alpha = 0.9, min.segment.length = 0, seed = 1, box.padding = 0.35) +
    scale_shape_manual(values = c(place = 16, station = 0)) +
    scale_color_manual(values = c(place = .vermilion, station = "grey20")) +
    coord_sf(crs = 3857, xlim = c(box[["xmin"]], box[["xmax"]]), ylim = c(box[["ymin"]], box[["ymax"]]), expand = FALSE, datum = NA) +
    labs(x = NULL, y = NULL, caption = maptiles::get_credit(provider)) +
    theme_void(base_size = 11) + theme(legend.position = "none", plot.caption = element_text(size = 7, color = "grey30", hjust = 1), plot.margin = margin(2, 6, 2, 2), plot.background = element_rect(fill = "white", color = NA))
}
