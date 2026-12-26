#' blossomsr: planning a trip around the cherry blossoms
#'
#' The companion package to the document *Seeing the Blossoms*. It holds the
#' records the document uses, the scoring of a trip plan by its good-viewing
#' days, a two-step estimate of the first-flowering date, and one `fig_*()`
#' function for each figure.
#'
#' @keywords internal
#' @import ggplot2
#' @importFrom stats lm predict quantile sd median setNames
"_PACKAGE"

utils::globalVariables(c("city", "year", "first", "full", "good_from", "good_to", "xmin", "xmax", "date", "label", "hjust",
  "value", "panel", "temp", "weight", "lo", "hi", "x", "y", "days", "plan", "focus", "event", "window", "known_ahead",
  "season", "series", "t", "trip", "public", "kind", "row", "end", "ymin", "ymax", "rough", "role", "xend", "place",
  "error", "miss", "rmse", "who", "made", "full", "yend", "title", "body", "years", "basis",
  "daytime", "dry", "places", "fit", "main", "how", "tag", "viewing", "good_dry"))
