# The trees themselves (chapter "The Cherry Trees")

#' Figure: the cherries of the pie and the cherries of the blossom
#'
#' A diagram of the cherries this document meets: on one side the two fruit
#' cherries and the wild cherry between them, on the other three wild cherries
#' of Japan and three trees people made from them. Lines run from parent to
#' offspring. White boxes are wild species; tinted boxes are hybrids and chosen forms.
#'
#' @return A ggplot.
#' @export
fig_cherry_family <- function() {
  kinds <- c("a wild species", "a hybrid, or a form people chose")
  box <- data.frame(
    id = c("ground", "sweet", "sour", "edohigan", "oshima", "yama", "weeping", "somei", "doubles"),
    x = c(8.5, 26.5, 17.5, 53, 72, 91, 46, 62.5, 81.5),
    y = c(40, 40, 15, 40, 40, 40, 15, 15, 15),
    kind = kinds[c(1, 1, 2, 1, 1, 1, 2, 2, 2)],
    title = c("Ground cherry", "Sweet cherry", "Sour cherry", "Edohigan", "Oshima-zakura", "Yamazakura",
              "Weeping cherry", "Somei-yoshino", "Late doubles"),
    body = c("a small wild\ncherry", "the cherry\neaten fresh", "the pie cherry,\na natural hybrid",
             "long-lived,\nflowers early", "fast-growing;\nits leaf wraps\nsakura mochi", "the wild cherry\nof the hills",
             "a form of the\nEdohigan; one\ntree to admire", "one clone,\nplanted by the\nthousand",
             "garden cherries\nwith many petals,\nsuch as Kanzan"),
    stringsAsFactors = FALSE)
  half <- 7.8
  tall <- 7.6
  box$kind <- factor(box$kind, levels = kinds)
  box$xmin <- box$x - half
  box$xmax <- box$x + half
  box$ymin <- box$y - tall
  box$ymax <- box$y + tall
  at <- function(id, what) box[[what]][match(id, box$id)]
  from <- c("ground", "sweet", "edohigan", "edohigan", "oshima", "oshima", "yama")
  to <- c("sour", "sour", "weeping", "somei", "somei", "doubles", "doubles")
  link <- data.frame(x = at(from, "x"), y = at(from, "ymin"), xend = at(to, "x"), yend = at(to, "ymax"))
  head <- data.frame(x = c(17.5, 68.5), y = 53, label = c("Bred for the fruit", "Bred for the flower"))
  ggplot() +
    annotate("segment", x = 36.6, xend = 36.6, y = 6, yend = 56, color = "grey60", linetype = "22", linewidth = 0.4) +
    geom_segment(data = link, aes(x = x, y = y, xend = xend, yend = yend), color = "grey35", linewidth = 0.6) +
    geom_rect(data = box, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = kind), color = "grey30", linewidth = 0.35) +
    geom_text(data = box, aes(x, ymax - 2, label = title), fontface = "bold", size = 8.5 / .pt, vjust = 1) +
    geom_text(data = box, aes(x, ymax - 6.4, label = body), size = 8 / .pt, vjust = 1, lineheight = 0.98) +
    geom_text(data = head, aes(x, y, label = label), size = 10 / .pt, color = "grey15") +
    scale_fill_manual(values = setNames(c("white", "#F6DCE5"), kinds), name = NULL) +
    coord_cartesian(xlim = c(0, 99.5), ylim = c(6, 56.5), expand = FALSE) +
    theme_void(base_size = 11) +
    theme(legend.position = "top", legend.justification = "left", legend.text = element_text(size = 9.5), legend.margin = margin(0, 0, 0, 0),
          legend.key.size = grid::unit(11, "pt"), legend.box.spacing = grid::unit(4, "pt"), plot.background = element_rect(fill = "white", color = NA),
          plot.margin = margin(4, 4, 4, 4))
}

#' Figure: how old a cherry tree can get
#'
#' One bar for each tree in [old_trees], by its age in a given year. A filled
#' mark is a tree whose planting is on record; an open mark is an age held by
#' tradition.
#'
#' @param trees The trees (default [old_trees]).
#' @param year The year the ages are counted to.
#' @param usual_span The life span usually given for a Somei-yoshino, drawn as
#'   a dashed line.
#' @return A ggplot.
#' @export
fig_old_trees <- function(trees = blossomsr::old_trees, year = 2027, usual_span = 60) {
  trees$years <- ifelse(is.na(trees$planted), trees$age, year - trees$planted)
  trees <- trees[order(trees$years), ]
  trees$row <- factor(paste0(trees$name, "\n", trees$kind, ", ", trees$place), levels = paste0(trees$name, "\n", trees$kind, ", ", trees$place))
  trees$basis <- factor(ifelse(is.na(trees$planted), "an age held by tradition", "planting on record"),
                        levels = c("planting on record", "an age held by tradition"))
  trees$label <- ifelse(is.na(trees$planted), paste("about", format(trees$years, big.mark = ",", trim = TRUE), "years"),
                        paste0(trees$years, " years (planted ", trees$planted, ")"))
  top <- max(trees$years)
  ggplot(trees, aes(years, row)) +
    geom_vline(xintercept = usual_span, linetype = "22", color = "grey40", linewidth = 0.4) +
    geom_segment(aes(x = 0, xend = years, yend = row), color = .vermilion, linewidth = 1.1) +
    geom_point(aes(shape = basis), size = 3, color = .vermilion, fill = "white", stroke = 1) +
    geom_text(aes(x = years + top * 0.02, label = label), hjust = 0, size = 9 / .pt) +
    annotate("text", x = usual_span + top * 0.015, y = nrow(trees) + 0.62, hjust = 0, size = 8 / .pt, color = "grey30",
             label = paste0("dashed line: about ", usual_span, " years, the span usually given for a Somei-yoshino")) +
    scale_shape_manual(values = c("planting on record" = 16, "an age held by tradition" = 21), name = NULL) +
    scale_x_continuous(breaks = seq(0, 2000, 500), labels = function(v) format(v, big.mark = ",", trim = TRUE),
                       limits = c(0, top * 1.36), expand = expansion(mult = c(0, 0))) +
    scale_y_discrete(expand = expansion(add = c(0.6, 1))) +
    labs(x = paste("Age in", year, "(years)"), y = NULL) +
    .look() + theme(legend.position = "top", legend.justification = "left", legend.margin = margin(0, 0, 0, 0), legend.text = element_text(size = 10),
                    legend.box.spacing = grid::unit(2, "pt"), panel.grid.major.y = element_blank(), axis.text.y = element_text(lineheight = 0.95))
}
