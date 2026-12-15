# rounds.R
# -----------------------------------------------------------------------------
# Logging your real rounds and measuring STROKES GAINED.
#
# STROKES GAINED compares each shot with a benchmark golfer:
#
#   strokes gained = expected strokes BEFORE the shot
#                  - expected strokes AFTER the shot
#                  - 1 (the shot itself)
#                  - any penalty strokes
#
# Example (vs a tour pro): from 150 yards in the fairway a pro needs about
# 2.95 strokes. You hit it to 20 feet, where a pro needs about 1.87. So that
# shot gained 2.95 - 1.87 - 1 = +0.08 strokes: slightly better than average.
#
# Adding up every shot in a category (off the tee, approach, around the
# green, putting) shows where you gain and lose strokes.
#
# HOW TO ENTER A ROUND: one line per hole, e.g.
#   1 par4: T410 F152 G24 G3
# Each shot is a letter for where it was hit FROM, then the distance to the
# hole (yards; FEET on the green). The last shot is assumed to be holed.
#   T = tee   F = fairway   R = rough   S = sand   X = recovery (trees etc.)
#   G = green (distance in feet)
# Add P after a shot for each penalty stroke it caused, e.g. T420P (water).
# -----------------------------------------------------------------------------

ROUNDS_DIR   <- "rounds"
EXAMPLES_DIR <- file.path("examples", "rounds")

LIE_CODES <- c(T = "tee", F = "fairway", R = "rough", S = "sand", X = "recovery", G = "green")
AROUND_GREEN_YARDS <- 30   # inside this (and off the green) = "around the green"


# 1. Reading the shorthand -----------------------------------------------------

# Returns list(shots = data frame, errors = character vector).
parse_round_text <- function(text) {
  lines <- strsplit(text, "\n", fixed = TRUE)[[1]]
  shots <- list()
  errors <- character(0)
  seen_holes <- integer(0)

  for (line_no in seq_along(lines)) {
    line <- trimws(sub("#.*$", "", lines[line_no]))   # allow # comments
    if (line == "") next

    m <- regmatches(line, regexec("^(\\d+)\\s*par\\s*([345])\\s*[:\\-]\\s*(.*)$", line, ignore.case = TRUE))[[1]]
    if (length(m) == 0) {
      errors <- c(errors, sprintf("Line %d: start with the hole and par, like \"1 par4: T410 F150 G20 G3\".", line_no))
      next
    }
    hole <- as.integer(m[2]); par <- as.integer(m[3])
    if (hole %in% seen_holes) errors <- c(errors, sprintf("Line %d: hole %d is entered twice.", line_no, hole))
    seen_holes <- c(seen_holes, hole)

    tokens <- strsplit(trimws(m[4]), "[\\s,]+", perl = TRUE)[[1]]
    tokens <- tokens[tokens != ""]
    if (length(tokens) == 0) {
      errors <- c(errors, sprintf("Line %d: no shots entered for hole %d.", line_no, hole))
      next
    }

    ok <- TRUE
    rows <- list()
    for (k in seq_along(tokens)) {
      tok <- toupper(tokens[k])
      t <- regmatches(tok, regexec("^([TFRSXG])(\\d+(?:\\.\\d+)?)(P*)$", tok))[[1]]
      if (length(t) == 0) {
        errors <- c(errors, sprintf("Line %d (hole %d): couldn't read \"%s\". Use a letter (T F R S X G) then a distance, e.g. F150.",
                                    line_no, hole, tokens[k]))
        ok <- FALSE
        next
      }
      dist <- as.numeric(t[3])
      if (dist <= 0) {
        errors <- c(errors, sprintf("Line %d (hole %d): distance in \"%s\" must be more than 0.", line_no, hole, tokens[k]))
        ok <- FALSE
      }
      rows[[k]] <- data.frame(hole = hole, par = par, shot = k,
                              lie = unname(LIE_CODES[t[2]]), distance = dist,
                              penalty = nchar(t[4]))
    }
    if (!ok) next
    if (rows[[1]]$lie != "tee") {
      errors <- c(errors, sprintf("Line %d (hole %d): the first shot should be from the tee (T).", line_no, hole))
      next
    }
    shots <- c(shots, rows)
  }

  shots_df <- if (length(shots) > 0) do.call(rbind, shots) else
    data.frame(hole = integer(0), par = integer(0), shot = integer(0), lie = character(0),
               distance = numeric(0), penalty = integer(0))
  list(shots = shots_df[order(shots_df$hole, shots_df$shot), ], errors = errors)
}

# Score for each hole: shots + penalty strokes.
hole_scores <- function(shots) {
  if (nrow(shots) == 0) return(data.frame(hole = integer(0), par = integer(0), score = integer(0)))
  do.call(rbind, lapply(split(shots, shots$hole), function(d) {
    data.frame(hole = d$hole[1], par = d$par[1], score = nrow(d) + sum(d$penalty))
  }))
}


# 2. Expected strokes by lie and distance -----------------------------------------
# Same baselines as the simulator, scaled for the benchmark's skill level.

expected_strokes <- function(lie, distance, p = default_params) {
  out <- rep(NA_real_, length(lie))
  green <- lie == "green"
  out[green] <- 1 + (putts_expected(distance[green]) - 1) * p$putt_mult      # feet
  grass <- !green
  base <- grass_strokes(distance[grass], p)                                     # yards
  pen <- c(tee = 0, fairway = 0, rough = p$lie_penalty[["rough"]],
           sand = p$lie_penalty[["bunker"]], recovery = p$lie_penalty[["trees"]])
  out[grass] <- base + pen[lie[grass]]
  out
}

# The benchmark settings for a skill level ("Tour pro", "10 handicap", ...).
benchmark_params <- function(level) player_params(new_player(level, level))


# 3. Strokes gained for every shot --------------------------------------------

shot_category <- function(lie, distance, par) {
  ifelse(lie == "green", "Putting",
  ifelse(lie == "tee" & par >= 4, "Off the tee",
  ifelse(distance <= AROUND_GREEN_YARDS, "Around the green", "Approach")))
}

add_strokes_gained <- function(shots, p) {
  if (nrow(shots) == 0) return(cbind(shots, expected_before = numeric(0),
                                     expected_after = numeric(0),
                                     strokes_gained = numeric(0), category = character(0)))
  shots <- shots[order(shots$round_id, shots$hole, shots$shot), ]
  shots$expected_before <- expected_strokes(shots$lie, shots$distance, p)

  # "After" = the next shot's "before" on the same hole; 0 once it's holed.
  key <- paste(shots$round_id, shots$hole)
  nxt <- c(shots$expected_before[-1], 0)
  last_on_hole <- c(key[-1] != key[-length(key)], TRUE)
  shots$expected_after <- ifelse(last_on_hole, 0, nxt)

  shots$strokes_gained <- shots$expected_before - shots$expected_after - 1 - shots$penalty
  shots$category <- shot_category(shots$lie, shots$distance, shots$par)
  shots
}

CATEGORIES <- c("Off the tee", "Approach", "Around the green", "Putting")

# One row per round: score and strokes gained by category.
round_summary <- function(sg_shots, rounds) {
  if (nrow(sg_shots) == 0) return(NULL)
  per <- lapply(split(sg_shots, sg_shots$round_id), function(d) {
    cat_sg <- sapply(CATEGORIES, function(cat) sum(d$strokes_gained[d$category == cat]))
    info <- rounds[rounds$round_id == d$round_id[1], ]
    data.frame(
      round_id = d$round_id[1], date = info$date, course = info$course,
      holes = length(unique(d$hole)),
      score = nrow(d) + sum(d$penalty),
      par = sum(tapply(d$par, d$hole, `[`, 1)),
      `Off the tee` = cat_sg[["Off the tee"]], Approach = cat_sg[["Approach"]],
      `Around the green` = cat_sg[["Around the green"]], Putting = cat_sg[["Putting"]],
      Total = sum(d$strokes_gained),
      check.names = FALSE
    )
  })
  out <- do.call(rbind, per)
  out[order(out$date), ]
}


# 4. Saving and loading ------------------------------------------------------------

round_file_name <- function(date, course) {
  slug <- tolower(gsub("[^A-Za-z0-9]+", "-", course))
  slug <- gsub("^-|-$", "", slug)
  base <- file.path(ROUNDS_DIR, sprintf("%s_%s", format(as.Date(date)), slug))
  path <- paste0(base, ".csv")
  i <- 2
  while (file.exists(path)) { path <- sprintf("%s_%d.csv", base, i); i <- i + 1 }
  path
}

# Saves a round. Give `path` to overwrite a round you're editing.
save_round <- function(shots, date, course, path = NULL) {
  dir.create(ROUNDS_DIR, showWarnings = FALSE)
  if (is.null(path)) path <- round_file_name(date, course)
  cols <- c("hole", "par", "shot", "lie", "distance", "penalty")
  out <- cbind(date = format(as.Date(date)), course = course, shots[, cols])
  write.csv(out, path, row.names = FALSE)
  path
}

# Removing a round moves its file into rounds/removed/ instead of deleting
# it, so a mistake can be undone by moving the file back.
remove_round <- function(path) {
  bin <- file.path(ROUNDS_DIR, "removed")
  dir.create(bin, showWarnings = FALSE, recursive = TRUE)
  file.rename(path, file.path(bin, basename(path)))
}

# The reverse of parse_round_text(): shots back into the shorthand, so a
# saved round can be edited.
shots_to_text <- function(shots) {
  code <- setNames(names(LIE_CODES), LIE_CODES)
  shots <- shots[order(shots$hole, shots$shot), ]
  lines <- vapply(split(shots, shots$hole), function(d) {
    toks <- paste0(code[d$lie], format(d$distance, trim = TRUE, drop0trailing = TRUE),
                   strrep("P", d$penalty))
    sprintf("%d par%d: %s", d$hole[1], d$par[1], paste(toks, collapse = " "))
  }, "")
  paste(lines[order(as.integer(names(lines)))], collapse = "\n")
}

# Every saved round (and optionally the made-up examples) as one shot table.
load_rounds <- function(include_examples = FALSE) {
  files <- list.files(ROUNDS_DIR, pattern = "\\.csv$", full.names = TRUE)
  if (include_examples) files <- c(files, list.files(EXAMPLES_DIR, pattern = "\\.csv$", full.names = TRUE))
  files <- unique(normalizePath(files))
  if (length(files) == 0) return(NULL)
  shots <- do.call(rbind, lapply(files, function(f) {
    d <- read.csv(f, stringsAsFactors = FALSE)
    d$round_id <- f   # the file's full path: unique for every round
    d$example <- grepl("examples[/\\\\]rounds", f)
    d
  }))
  shots$date <- as.Date(shots$date)
  shots
}

rounds_index <- function(shots) {
  if (is.null(shots)) return(NULL)
  unique(shots[, c("round_id", "date", "course", "example")])
}
