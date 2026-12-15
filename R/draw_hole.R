# Drawing holes with ggplot2: the hole picture, trees, the expected-strokes
# map and simulated shots. Used by the app and by the printable game plan.

library(ggplot2)
club_colours <- c(Driver = "#ffb300", `3 wood` = "#ffffff", Hybrid = "#4fc3f7",
                  `5 iron` = "#f06292", `7 iron` = "#ce93d8", `9 iron` = "#ff7043")

# Darker versions for line charts on a white background.
line_colours <- c(Driver = "#f9a825", `3 wood` = "grey30", Hybrid = "#0288d1",
                  `5 iron` = "#d81b60", `7 iron` = "#8e24aa", `9 iron` = "#e64a19")

builder_colours <- c(fairway = "#a2e276", green = "#cdf5ad", bunker = "#f1e4bd",
                     water = "#4a8fc7", ob = "#9e9e9e")


# Drawing helpers --------------------------------------------------------------

# Tree outlines and highlights, so the trees look round.
tree_polygons <- function(trees) {
  if (nrow(trees) == 0) return(NULL)
  t <- seq(0, 2 * pi, length.out = 20)
  do.call(rbind, lapply(seq_len(nrow(trees)), function(i) {
    rbind(
      data.frame(id = paste0(i, "a"), part = "canopy",
                 x = trees$x[i] + trees$r[i] * cos(t), y = trees$y[i] + trees$r[i] * sin(t)),
      data.frame(id = paste0(i, "b"), part = "highlight",
                 x = trees$x[i] - trees$r[i] * 0.3 + trees$r[i] * 0.45 * cos(t),
                 y = trees$y[i] + trees$r[i] * 0.3 + trees$r[i] * 0.45 * sin(t))
    )
  }))
}

# The expected-strokes map: semi-transparent tiles, pale = good, dark = bad.
map_colour <- function(strokes) {
  palette <- colorRampPalette(c("#fff7bc", "#fe9929", "#cc4c02", "#662506", "#1a0a00"))(100)
  idx <- pmin(100, pmax(1, round((strokes - 1) / 4 * 99) + 1))   # 1 to 5 strokes
  palette[idx]
}

# Draws a hole, optionally with simulated shots on top.
draw_hole <- function(h, shots = NULL, show_paths = TRUE, map = NULL) {
  b <- h$bounds
  p <- ggplot() +
    geom_blank(data = data.frame(x = b$x, y = b$y), aes(x, y)) +
    annotation_raster(h$raster, xmin = b$x[1], xmax = b$x[2],
                      ymin = b$y[1], ymax = b$y[2], interpolate = TRUE)

  trees <- tree_polygons(h$trees)
  if (!is.null(trees)) {
    p <- p +
      geom_polygon(data = trees, aes(x, y, group = id, fill = part),
                   colour = NA, show.legend = FALSE) +
      scale_fill_manual(values = c(canopy = "#2c5a22", highlight = "#3f7a31"))
  }

  if (!is.null(map)) {
    p <- p + geom_tile(data = map, aes(x, y), fill = map_colour(map$strokes),
                       width = 2, height = 2, alpha = 0.8)
  }

  if (!is.null(shots)) {
    # Tee-shot landing spots (up to 300 per club, so the hole stays visible).
    landings <- do.call(rbind, lapply(split(shots, shots$club), function(d) head(d, 300)))
    p <- p + geom_point(data = landings, aes(tee_x, tee_y, colour = club),
                        size = 0.8, alpha = 0.5)
    if (show_paths && !is.null(attr(shots, "paths"))) {
      # Approach shots only (from where the tee shot landed), 15 balls per club.
      paths <- attr(shots, "paths")
      paths <- paths[paths$step >= 1 & paths$ball <= 15, ]
      p <- p + geom_path(data = paths,
                         aes(x, y, group = interaction(club, ball), colour = club),
                         linewidth = 0.4, alpha = 0.7)
    }
  }

  p +
    scale_colour_manual(values = club_colours, name = NULL) +
    geom_point(data = h$markers, aes(x, y), fill = h$markers$colour,
               shape = 21, size = 2.5, colour = "grey20") +
    annotate("point", x = h$tee["x"], y = h$tee["y"], shape = 22, size = 3,
             fill = "white", colour = "black") +
    annotate("segment", x = h$pin["x"], xend = h$pin["x"],
             y = h$pin["y"], yend = h$pin["y"] + 11, linewidth = 0.7) +
    annotate("polygon", x = h$pin["x"] + c(0, 7, 0), y = h$pin["y"] + c(11, 9, 7),
             fill = "#e53935", colour = NA) +
    annotate("point", x = h$pin["x"], y = h$pin["y"], size = 1.2) +
    coord_fixed(xlim = b$x, ylim = b$y, expand = FALSE) +
    labs(x = "Yards from tee", y = "Yards left (+) / right (-)") +
    theme_minimal(base_size = 13) +
    theme(legend.position = "bottom") +
    guides(colour = guide_legend(override.aes = list(size = 4, alpha = 1, linewidth = 1)))
}
