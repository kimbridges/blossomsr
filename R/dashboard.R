# How the dashboard stays current (chapter "A Dashboard That Updates Itself")

#' Figure: how the dashboard stays current
#'
#' A diagram of what feeds the dashboard page: the outside services, the two
#' writers, the two data files and the page itself. The fill says which
#' parts work with the home computer off.
#'
#' @param task_runs Words for when the scheduled task runs.
#' @return A ggplot.
#' @export
fig_dashboard_flow <- function(task_runs = "Sundays and Wednesdays") {
  kinds <- c("someone else's service", "works with my computer off", "needs my computer")
  box <- data.frame(
    id = c("forecaster", "agency", "weather", "task", "r", "trip", "model", "page"),
    x = c(12, 12, 12, 37.5, 37.5, 63, 63, 88.5),
    y = c(47, 29, 9, 47, 29, 47, 29, 28),
    h = c(13, 13, 13, 13, 13, 13, 13, 51),
    kind = kinds[c(1, 1, 1, 2, 3, 2, 2, 2)],
    title = c("The forecaster's page", "The weather agency", "A weather service", "A scheduled task", "R on my computer",
              "The trip's data file", "The model's data file", "The page"),
    body = c("a new issue every\nweek or two", "daily readings at\neach city's station", "measurements and\na 16-day forecast",
             paste0("in the cloud\n", task_runs), "rebuilds a table\nwhen it changes", "forecasts, places\nand crowding",
             "settings and\nstation readings",
             "in any browser\n\nreads both files\neach time it opens\n\nasks the weather\nservice itself\n\nworks out our own\nestimate itself"),
    stringsAsFactors = FALSE)
  half <- 11
  box$kind <- factor(box$kind, levels = kinds)
  box$xmin <- box$x - half
  box$xmax <- box$x + half
  box$ymin <- box$y - box$h / 2
  box$ymax <- box$y + box$h / 2
  off <- "works with my computer off"
  arrow <- data.frame(
    x = c(23, 48.5, 23, 48.5, 48.5, 74, 74, 23),
    y = c(47, 47, 29, 29, 32, 47, 29, 9),
    xend = c(26.5, 52, 26.5, 52, 52, 77.5, 77.5, 77.5),
    yend = c(47, 47, 29, 29, 44, 47, 29, 9),
    kind = factor(kinds[c(2, 2, 3, 3, 3, 2, 2, 2)], levels = kinds))
  ggplot() +
    annotate("rect", xmin = 50.5, xmax = 75.5, ymin = 20, ymax = 56, fill = NA, color = "grey45", linetype = "22", linewidth = 0.4) +
    annotate("text", x = 63, y = 58.2, label = "a small public repository", size = 8 / .pt, color = "grey25") +
    geom_rect(data = box, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = kind), color = "grey30", linewidth = 0.35) +
    geom_segment(data = arrow, aes(x = x, y = y, xend = xend, yend = yend, color = kind, linetype = kind), linewidth = 0.7,
                 arrow = grid::arrow(length = grid::unit(5, "pt"), type = "closed"), show.legend = FALSE) +
    geom_text(data = box, aes(x, ymax - 2.2, label = title), fontface = "bold", size = 8.5 / .pt, vjust = 1) +
    geom_text(data = box, aes(x, ymax - 6.2, label = body), size = 8 / .pt, vjust = 1, lineheight = 1) +
    annotate("text", x = 50, y = 11, label = "asked by the page itself, each time it opens", size = 8 / .pt, color = "grey25") +
    scale_fill_manual(values = setNames(c("white", "#D6E8F5", "grey86"), kinds), name = NULL) +
    scale_color_manual(values = setNames(c("grey30", .blue, "grey40"), kinds)) +
    scale_linetype_manual(values = setNames(c("solid", "solid", "solid"), kinds)) +
    coord_cartesian(xlim = c(0, 100.5), ylim = c(1.5, 60), expand = FALSE) +
    theme_void(base_size = 11) +
    theme(legend.position = "top", legend.justification = "left", legend.text = element_text(size = 9.5), legend.margin = margin(0, 0, 0, 0),
          legend.key.size = grid::unit(11, "pt"), legend.box.spacing = grid::unit(4, "pt"), plot.background = element_rect(fill = "white", color = NA),
          plot.margin = margin(4, 4, 4, 4))
}
