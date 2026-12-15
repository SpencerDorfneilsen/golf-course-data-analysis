# Courses and game plans.
#
# A course is just a name plus a list of holes in order (by hole name). The
# holes themselves are the built-in ones or ones you made in Build a hole.
# A game plan finds, for every hole on the course, the best tee club and aim
# and the best plan for the shots after it, for one player.

COURSES_DIR <- "courses"

# The built-in example course: the four built-in holes.
example_course <- function() {
  list(name = "Example Course (built-in holes)",
       holes = vapply(builtin_holes(), function(h) h$name, ""))
}

save_course <- function(name, hole_names) {
  dir.create(COURSES_DIR, showWarnings = FALSE)
  slug <- gsub("[^a-z0-9]+", "-", tolower(name))
  path <- file.path(COURSES_DIR, paste0(gsub("^-|-$", "", slug), ".json"))
  jsonlite::write_json(list(name = name, holes = as.list(hole_names)), path,
                       auto_unbox = TRUE, pretty = TRUE)
  path
}

# The example course first, then every course in courses/.
load_courses <- function() {
  files <- list.files(COURSES_DIR, pattern = "\\.json$", full.names = TRUE)
  saved <- lapply(files, function(f) {
    d <- tryCatch(jsonlite::read_json(f, simplifyVector = TRUE), error = function(e) NULL)
    if (is.null(d$name) || length(d$holes) == 0) return(NULL)
    list(name = d$name, holes = as.character(d$holes))
  })
  courses <- c(list(example_course()), Filter(Negate(is.null), saved))
  setNames(courses, vapply(courses, function(cr) cr$name, ""))
}

# Turns a course's hole names into hole objects. Holes that no longer exist
# (e.g. a deleted hole file) are skipped and reported in the "missing" attribute.
course_holes <- function(course, holes) {
  by_name <- setNames(holes, vapply(holes, function(h) h$name, ""))
  found <- by_name[course$holes[course$holes %in% names(by_name)]]
  attr(found, "missing") <- setdiff(course$holes, names(by_name))
  unname(found)
}

aim_words <- function(a) {
  ifelse(a == 0, "at the middle", sprintf("%d yds %s", abs(a), ifelse(a > 0, "left", "right")))
}

# The best tee shot and follow-up plan on every hole.
# Returns one row per hole.
make_game_plan <- function(holes, bag, p = default_params, n = 300,
                           aims = seq(-30, 30, by = 10), progress = NULL) {
  step <- function(x) if (!is.null(progress)) progress(x)
  rows <- lapply(seq_along(holes), function(i) {
    h <- holes[[i]]
    share <- 1 / length(holes)
    tee <- best_per_club(find_best_strategy(h, bag, aims = aims, n = n, p = p,
                                            progress = function(x) step(x * share * 0.6)))
    top <- tee[1, ]
    club <- bag[bag$club == as.character(top$club), ]
    plan <- find_best_plan(h, club, top$aim, n = n, p = p,
                           progress = function(x) step(x * share * 0.4))[1, ]
    data.frame(
      hole = i, name = h$name, par = h$par, yards = h$yards,
      club = as.character(top$club), aim = top$aim, aim_text = aim_words(top$aim),
      backup = if (nrow(tee) > 1) as.character(tee$club[2]) else NA,
      approach_target = plan$approach_target, go_max = plan$go_max,
      layup_yards = plan$layup_yards, plan = plan$plan,
      expected_score = plan$expected_score,
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

# Short, plain advice for the shots after the tee shot. On par 3s the tee
# shot IS the approach, so only the aim matters there.
plan_advice <- function(gp) {
  aim <- c("0" = "Approach: aim at the pin.", "0.5" = "Approach: aim between the pin and the middle.",
           "1" = "Approach: aim at the middle of the green.")[as.character(gp$approach_target)]
  layup <- ifelse(gp$par < 5, "",
           ifelse(is.infinite(gp$go_max), " Go for the green when you can reach it.",
           ifelse(gp$go_max == 0, sprintf(" Lay up to %d yds.", gp$layup_yards),
                  sprintf(" Go for it from %d yds or closer; otherwise lay up to %d yds.",
                          as.integer(pmin(gp$go_max, 999)), as.integer(gp$layup_yards)))))
  ifelse(gp$par == 3, "", paste0(aim, layup))
}

# The summary page of the printable game plan.
draw_summary_page <- function(gp, player_name, course_name) {
  tab <- data.frame(
    Hole = gp$hole, Name = sub("^Hole [0-9]+: ", "", gp$name), Par = gp$par, Yards = gp$yards,
    `Tee shot` = paste0(gp$club, ", aim ", gp$aim_text),
    Expected = sprintf("%.2f", gp$expected_score), check.names = FALSE)
  tab <- rbind(tab, data.frame(Hole = "", Name = "Total", Par = sum(gp$par), Yards = sum(gp$yards),
                               `Tee shot` = "", Expected = sprintf("%.1f", sum(gp$expected_score)),
                               check.names = FALSE))
  grid::grid.newpage()
  grid::grid.draw(gridExtra::arrangeGrob(
    grid::textGrob(sprintf("Game plan: %s", course_name),
                   gp = grid::gpar(fontsize = 20, fontface = "bold")),
    grid::textGrob(sprintf("For %s. Expected score %.1f (par %d).", player_name,
                           sum(gp$expected_score), sum(gp$par)), gp = grid::gpar(fontsize = 12)),
    gridExtra::tableGrob(tab, rows = NULL, theme = gridExtra::ttheme_minimal(base_size = 11)),
    grid::textGrob("Made with the Golf hole simulator. Expected scores come from simulation and are estimates.",
                   gp = grid::gpar(fontsize = 8, col = "grey40")),
    ncol = 1, heights = grid::unit(c(0.8, 0.4, 6.4, 0.4), "in")))
}

# The hole map with the recommended tee shot: simulated shots plus a dashed
# arrow showing the aim line.
game_plan_map <- function(g, h, bag, p) {
  club <- bag[bag$club == g$club, ]
  pp <- p; pp$approach_target <- g$approach_target; pp$go_max <- g$go_max; pp$layup_yards <- g$layup_yards
  set.seed(2024)
  s <- simulate_hole(club$club, club$distance, club$sd_distance, club$sd_side,
                     h, n = 300, aim = g$aim, p = pp)
  carry <- min(club$distance, h$yards)
  draw_hole(h, s, show_paths = TRUE) +
    annotate("segment", x = h$tee["x"], y = h$tee["y"],
             xend = h$tee["x"] + carry, yend = h$tee["y"] + g$aim,
             colour = "white", linewidth = 1, linetype = "dashed",
             arrow = grid::arrow(length = grid::unit(0.15, "in")))
}

hole_advice <- function(g) {
  paste0(sprintf("Tee shot: %s, aim %s.", g$club, g$aim_text),
         if (!is.na(g$backup)) sprintf("  (Next best: %s.)", g$backup) else "",
         if (nzchar(plan_advice(g))) paste0("\n", plan_advice(g)) else "",
         sprintf("\nExpected score: %.2f", g$expected_score))
}

# One page per hole of the printable game plan.
draw_hole_page <- function(g, h, bag, p) {
  grid::grid.newpage()
  grid::grid.draw(gridExtra::arrangeGrob(
    grid::textGrob(sprintf("%s   |   Par %d   |   %d yds", g$name, g$par, g$yards),
                   gp = grid::gpar(fontsize = 18, fontface = "bold")),
    ggplotGrob(game_plan_map(g, h, bag, p)),
    grid::textGrob(hole_advice(g), gp = grid::gpar(fontsize = 13, lineheight = 1.3)),
    ncol = 1, heights = grid::unit(c(0.7, 5.9, 1.4), "in")))
}

# The printable PDF: the summary page, then one page per hole.
game_plan_pdf <- function(gp, holes, bag, p, file, player_name, course_name) {
  grDevices::pdf(file, width = 11, height = 8.5)   # landscape: holes are long and thin
  on.exit(grDevices::dev.off())
  draw_summary_page(gp, player_name, course_name)
  for (i in seq_len(nrow(gp))) draw_hole_page(gp[i, ], holes[[i]], bag, p)
  invisible(file)
}
