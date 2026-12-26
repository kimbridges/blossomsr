#' Figure: the spotter's card
#'
#' The cultural cues laid out as a card to carry: one column for each place a
#' cue is met, the overt cues at the top and the subtle ones below, each with
#' a box to tick.
#'
#' @param cues The list of cues (default [cultural_cues]).
#' @return A ggplot.
#' @export
#' @examples
#' fig_cue_card()
fig_cue_card <- function(cues = blossomsr::cultural_cues) {
  places <- unique(cues$where)
  d <- cues[order(match(cues$where, places), cues$how), ]
  d$x <- match(d$where, places)
  d$y <- stats::ave(d$how, d$where, FUN = seq_along)
  d$title <- vapply(d$cue, function(s) paste(strwrap(s, 16), collapse = "\n"), "")
  d$tag <- c("overt", "in between", "subtle")[d$how]
  d$how <- factor(d$how, levels = 1:3)
  heads <- data.frame(x = seq_along(places), y = 0.22, label = places)
  ggplot(d, aes(x, y)) +
    geom_tile(aes(fill = how), width = 0.95, height = 0.9, color = "grey50", linewidth = 0.3) +
    geom_point(aes(x = x - 0.37, y = y - 0.2), shape = 22, size = 3.4, fill = "white", color = "grey25", stroke = 0.5) +
    geom_text(aes(x = x - 0.27, y = y - 0.2, label = title), hjust = 0, vjust = 1, nudge_y = 0.13, size = 3.05, lineheight = 0.9, color = "grey10") +
    geom_text(aes(x = x - 0.27, y = y + 0.31, label = tag), hjust = 0, size = 2.6, fontface = "italic", color = "grey30") +
    geom_text(data = heads, aes(label = label), size = 3.3, fontface = "bold", color = "grey10") +
    scale_fill_manual(values = c(`1` = "#F4BFCB", `2` = "#FADFE5", `3` = "#FFFFFF")) +
    scale_y_reverse(expand = expansion(add = c(0.1, 0.1))) +
    scale_x_continuous(expand = expansion(add = 0.05)) +
    theme_void() +
    theme(legend.position = "none", plot.margin = margin(4, 4, 4, 4))
}
