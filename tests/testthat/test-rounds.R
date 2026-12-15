# Tests for R/rounds.R: reading rounds and strokes gained.
# Run all tests with:  Rscript tests/run_tests.R

tour <- benchmark_params("Tour pro")

test_that("a simple hole is read correctly", {
  r <- parse_round_text("1 par4: T400 F150 G20 G2")
  expect_length(r$errors, 0)
  expect_equal(nrow(r$shots), 4)
  expect_equal(r$shots$lie, c("tee", "fairway", "green", "green"))
  expect_equal(r$shots$distance, c(400, 150, 20, 2))
  expect_equal(hole_scores(r$shots)$score, 4)
})

test_that("penalty strokes count toward the score", {
  r <- parse_round_text("3 par4: T420P F230 G30 G4")
  expect_equal(r$shots$penalty, c(1, 0, 0, 0))
  expect_equal(hole_scores(r$shots)$score, 5)
})

test_that("lower case, commas and comments are fine", {
  r <- parse_round_text("# front nine\n2 Par3 - t175, s12, g6  # sandy")
  expect_length(r$errors, 0)
  expect_equal(r$shots$lie, c("tee", "sand", "green"))
})

test_that("mistakes give helpful errors", {
  expect_match(parse_round_text("1: T400 G3")$errors, "hole and par")
  expect_match(parse_round_text("1 par4: T400 Q150 G3")$errors, "Q150")
  expect_match(parse_round_text("1 par4: F150 G3")$errors, "first shot")
  expect_match(parse_round_text("1 par4: T400 G3\n1 par4: T400 G3")$errors, "twice")
})

test_that("strokes gained matches the worked example", {
  r <- parse_round_text("1 par4: T400 F150 G20 G2")$shots
  r$round_id <- "test"
  sg <- add_strokes_gained(r, tour)
  # Tee: 4.00 (400 yds) - 2.945 (150 yds fairway) - 1 = +0.055
  expect_equal(sg$strokes_gained[1], 4.00 - 2.945 - 1, tolerance = 1e-9)
  # Approach to 20 ft: 2.945 - 1.87 - 1 = +0.075
  expect_equal(sg$strokes_gained[2], 2.945 - 1.87 - 1, tolerance = 1e-9)
  # Last putt is holed, so "after" is 0.
  expect_equal(sg$expected_after[4], 0)
})

test_that("strokes gained for a hole adds up to expected minus actual score", {
  r <- parse_round_text("1 par4: T400 R170 S15 G8 G2\n2 par5: T520P F240 F80 G12 G1")$shots
  r$round_id <- "test"
  sg <- add_strokes_gained(r, tour)
  for (h in unique(sg$hole)) {
    d <- sg[sg$hole == h, ]
    expect_equal(sum(d$strokes_gained), d$expected_before[1] - (nrow(d) + sum(d$penalty)),
                 tolerance = 1e-9)
  }
})

test_that("shots are put in the right category", {
  r <- parse_round_text("1 par3: T165 S15 G6\n2 par4: T380 F120 G25 G2")$shots
  r$round_id <- "test"
  sg <- add_strokes_gained(r, tour)
  expect_equal(sg$category,
               c("Approach", "Around the green", "Putting",
                 "Off the tee", "Approach", "Putting", "Putting"))
})

test_that("a weaker benchmark makes the same round look better", {
  r <- parse_round_text("1 par4: T400 F150 G20 G2")$shots
  r$round_id <- "test"
  pro <- sum(add_strokes_gained(r, tour)$strokes_gained)
  ten <- sum(add_strokes_gained(r, benchmark_params("10 handicap"))$strokes_gained)
  expect_gt(ten, pro)
})

test_that("rounds save and load back the same", {
  old <- setwd(tempdir()); on.exit(setwd(old))
  unlink("rounds", recursive = TRUE)
  r <- parse_round_text("1 par4: T400 F150 G20 G2\n2 par3: T170 G30 G3")$shots
  path <- save_round(r, as.Date("2026-06-01"), "Test Course")
  loaded <- load_rounds()
  expect_equal(nrow(loaded), nrow(r))
  expect_equal(loaded$lie, r$lie)
  expect_equal(unique(loaded$course), "Test Course")
  # A second round on the same day gets its own file.
  expect_false(identical(path, save_round(r, as.Date("2026-06-01"), "Test Course")))
  unlink("rounds", recursive = TRUE)
})

test_that("a round turns back into the same shorthand", {
  text <- "1 par4: T400 F150 G20 G2\n2 par3: T170P S12 G6\n10 par5: T520 R250 F90 G15 G2"
  r <- parse_round_text(text)$shots
  expect_equal(shots_to_text(r), text)
  expect_equal(parse_round_text(shots_to_text(r))$shots, r)
})

test_that("editing overwrites a round and removing moves it aside", {
  old <- setwd(tempdir()); on.exit(setwd(old))
  unlink("rounds", recursive = TRUE)
  r <- parse_round_text("1 par4: T400 F150 G20 G2")$shots
  path <- save_round(r, as.Date("2026-06-01"), "Test Course")
  fixed <- parse_round_text("1 par4: T400 F150 G20")$shots
  expect_equal(save_round(fixed, as.Date("2026-06-01"), "Test Course", path = path), path)
  expect_equal(nrow(load_rounds()), 3)
  remove_round(path)
  expect_null(load_rounds())
  expect_true(file.exists(file.path("rounds", "removed", basename(path))))
  unlink("rounds", recursive = TRUE)
})

test_that("courses save, load and find their holes", {
  old <- setwd(tempdir()); on.exit(setwd(old))
  unlink("courses", recursive = TRUE)
  save_course("My Course", c("Hole 4: The Island", "Hole 1: The Pond", "Gone hole"))
  cs <- load_courses()
  expect_equal(names(cs), c("Example Course (built-in holes)", "My Course"))
  hs <- course_holes(cs[["My Course"]], builtin_holes())
  expect_equal(vapply(hs, function(h) h$par, 0), c(3, 4))
  expect_equal(attr(hs, "missing"), "Gone hole")
  unlink("courses", recursive = TRUE)
})

test_that("a tee shot is never planned past the pin", {
  h <- make_hole_island()
  set.seed(1)
  s <- simulate_hole("Driver", 280, 1, 1, h, n = 200, track = 0)
  expect_lt(abs(mean(s$tee_x) - h$yards), 3)
})
