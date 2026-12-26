# Varieties and places: the stage of the bloom, what is in flower, and where to go.

#' The stage of the main bloom
#'
#' @param day Days from the day Somei-yoshino first flowers in the city.
#' @return The stage, in words, as a factor.
#' @export
bloom_stage <- function(day) {
  cut(day, breaks = c(-Inf, -1, 4, 13, 19, Inf),
      labels = c("before the main bloom opens", "opening", "main peak", "petals falling", "late doubles"))
}

#' How many cultivars are in flower
#'
#' @param day Days from Somei-yoshino's first flowering (one or more).
#' @param cultivars The measured dates (default [cultivar_dates]).
#' @return The number of cultivars between first flowering and the end of
#'   flowering on each day.
#' @export
in_flower <- function(day, cultivars = blossomsr::cultivar_dates) {
  vapply(day, function(d) sum(cultivars$days_first <= d & cultivars$days_end >= d, na.rm = TRUE), integer(1))
}

#' Where to go this morning
#'
#' Lists what is worth going for in a city on a given day, the quietest
#' place first.
#'
#' @param city "Tokyo" or "Kyoto".
#' @param opened The date Somei-yoshino first flowered in the city, or the
#'   latest forecast of it.
#' @param today The day in question.
#' @param places,crowding The lookups (defaults [place_windows] and
#'   [place_crowding]).
#' @return A data frame: `place`, `kind`, `item`, `days_left` in the window,
#'   `crowd` and whether the row is `rough`. The day number and the stage
#'   are attached as attributes `day` and `stage`.
#' @export
where_now <- function(city, opened, today, places = blossomsr::place_windows, crowding = blossomsr::place_crowding) {
  day <- as.integer(as.Date(today) - as.Date(opened))
  weekend <- format(as.Date(today), "%u") %in% c("6", "7")
  hit <- places[places$city == city & places$from <= day & places$to >= day, ]
  rate <- crowding[crowding$city == city, ]
  level <- rate[[if (weekend) "weekend" else "weekday"]][match(hit$place, rate$place)]
  words <- c("uncrowded", "somewhat crowded", "crowded", "very crowded")
  out <- data.frame(place = hit$place, kind = hit$kind, item = hit$item, days_left = hit$to - day,
                    crowd = ifelse(is.na(level), "not rated", words[level]), rough = hit$rough, stringsAsFactors = FALSE)
  out <- out[order(is.na(level), level, out$days_left), ]
  rownames(out) <- NULL
  attr(out, "day") <- day
  attr(out, "stage") <- as.character(bloom_stage(day))
  attr(out, "weekend") <- weekend
  out
}
