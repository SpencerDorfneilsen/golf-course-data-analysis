# hole_builder.R
# -----------------------------------------------------------------------------
# Turns a hole you drew in the app's "Build a hole" tab into a hole the
# simulator can play, and saves/loads holes as files in the holes/ folder.
#
# You can draw on a blank grid (in yards), or trace over a screenshot of a
# real hole (in pixels). Either way you click a TEE and a PIN. Then:
#   - SCALE: the yardage you type (tee to pin) divided by the clicked
#     distance gives "yards per pixel".
#   - ROTATE: the whole drawing is turned so the tee-to-pin line points
#     straight down the x axis, the way the simulator expects.
# -----------------------------------------------------------------------------

# Uses the jsonlite package (jsonlite::read_json / write_json) to save holes.
# We call it with jsonlite:: instead of library(jsonlite), because jsonlite
# has its own validate() that would hide Shiny's validate().

HOLES_DIR <- "holes"

# Move drawn points (canvas units) into hole coordinates (yards, tee at 0,0,
# pin straight down the x axis, + y = golfer's left).
to_hole_coords <- function(px, py, tee, pin, yards_per_unit) {
  angle <- atan2(pin[2] - tee[2], pin[1] - tee[1])
  vx <- px - tee[1]
  vy <- py - tee[2]
  list(
    x = ( vx * cos(angle) + vy * sin(angle)) * yards_per_unit,
    y = (-vx * sin(angle) + vy * cos(angle)) * yards_per_unit
  )
}

# Turn the drawing into a "spec": a plain list in hole coordinates that can
# be saved as JSON. Returns a list with either $spec or $error.
drawing_to_spec <- function(name, par, yards, tee, pin, shapes, trees) {
  if (is.null(tee) || is.null(pin)) return(list(error = "Place the tee and the pin first."))
  if (!any(vapply(shapes, function(s) s$type == "green", logical(1)))) {
    return(list(error = "Draw at least one green."))
  }
  if (!nzchar(trimws(name))) return(list(error = "Give the hole a name."))

  clicked <- sqrt(sum((pin - tee)^2))
  if (clicked < 1e-6) return(list(error = "The tee and pin are in the same spot."))
  yards_per_unit <- if (is.na(yards) || yards <= 0) 1 else yards / clicked

  conv_shapes <- lapply(shapes, function(s) {
    p <- to_hole_coords(s$x, s$y, tee, pin, yards_per_unit)
    list(type = s$type, x = round(p$x, 2), y = round(p$y, 2))
  })

  conv_trees <- list()
  if (!is.null(trees) && nrow(trees) > 0) {
    p <- to_hole_coords(trees$x, trees$y, tee, pin, yards_per_unit)
    conv_trees <- list(x = round(p$x, 2), y = round(p$y, 2), r = trees$r)
  }

  list(spec = list(
    name   = trimws(name),
    par    = as.integer(par),
    yards  = round(clicked * yards_per_unit),
    shapes = conv_shapes,
    trees  = conv_trees
  ))
}

# A spec (hole coordinates) -> a full hole object for the simulator.
hole_from_spec <- function(spec) {
  pin <- c(x = spec$yards, y = 0)

  shapes <- list(shape("tee", "tee", data.frame(x = c(-7, 7, 7, -7), y = c(-5, -5, 5, 5))))
  for (i in seq_along(spec$shapes)) {
    s <- spec$shapes[[i]]
    df <- data.frame(x = unlist(s$x), y = unlist(s$y))
    if (s$type == "green") {
      # Add a fringe: the same shape, pushed 2.5 yards outward.
      cx <- mean(df$x); cy <- mean(df$y)
      r <- mean(sqrt((df$x - cx)^2 + (df$y - cy)^2))
      grow <- (r + 2.5) / r
      fringe <- data.frame(x = cx + (df$x - cx) * grow, y = cy + (df$y - cy) * grow)
      shapes[[length(shapes) + 1]] <- shape(paste0("fringe_", i), "fringe", fringe)
    }
    shapes[[length(shapes) + 1]] <- shape(paste0(s$type, "_", i), s$type, df)
  }
  shapes <- do.call(rbind, shapes)

  trees <- data.frame(x = numeric(0), y = numeric(0), r = numeric(0))
  if (length(spec$trees) > 0 && length(spec$trees$x) > 0) {
    trees <- data.frame(x = unlist(spec$trees$x), y = unlist(spec$trees$y),
                        r = unlist(spec$trees$r))
  }

  # The middle of the hole (used for water drops): follow the fairway if
  # there is one, otherwise the straight tee-to-pin line.
  fw <- shapes[shapes$type == "fairway", ]
  if (nrow(fw) > 0) {
    bins <- split(fw, round(fw$x / 10))
    mid <- data.frame(
      x = vapply(bins, function(b) mean(b$x), 0),
      y = vapply(bins, function(b) (min(b$y) + max(b$y)) / 2, 0)
    )
    mid <- mid[order(mid$x), ]
    centre_fn <- function(x) approx(mid$x, mid$y, xout = x, rule = 2)$y
  } else {
    centre_fn <- function(x) 0 * x
  }

  # Anything more than 35 yards beyond what you drew is out of bounds.
  all_x <- c(0, pin["x"], shapes$x, trees$x)
  all_y <- c(0, pin["y"], shapes$y, trees$y)
  bounds <- list(x = c(min(-15, min(all_x) - 35), max(all_x) + 35),
                 y = c(min(all_y) - 35, max(all_y) + 35))

  green <- shapes[shapes$type == "green", ]
  build_hole(spec$name, par = spec$par, pin = pin, centre_fn = centre_fn,
             shapes = shapes, trees = trees, bounds = bounds,
             green_centre = c(mean(green$x), mean(green$y)))
}

# Save and load ----------------------------------------------------------------

hole_file_name <- function(name) {
  slug <- tolower(gsub("[^A-Za-z0-9]+", "-", name))
  file.path(HOLES_DIR, paste0(gsub("^-|-$", "", slug), ".json"))
}

save_spec <- function(spec) {
  dir.create(HOLES_DIR, showWarnings = FALSE)
  path <- hole_file_name(spec$name)
  jsonlite::write_json(spec, path, auto_unbox = TRUE, pretty = TRUE, digits = NA)
  path
}

load_saved_holes <- function() {
  files <- list.files(HOLES_DIR, pattern = "\\.json$", full.names = TRUE)
  holes <- lapply(files, function(f) {
    tryCatch(hole_from_spec(jsonlite::read_json(f, simplifyVector = FALSE)),
             error = function(e) { message("Couldn't load ", f, ": ", conditionMessage(e)); NULL })
  })
  Filter(Negate(is.null), holes)
}

# Reads an uploaded screenshot (PNG or JPG) as an image R can draw.
read_hole_image <- function(path, file_name) {
  if (grepl("\\.png$", file_name, ignore.case = TRUE)) png::readPNG(path)
  else jpeg::readJPEG(path)
}
