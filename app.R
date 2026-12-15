# app.R: Golf hole simulator (a Shiny app)
# -----------------------------------------------------------------------------
# How to run: open this file in RStudio and click "Run App" (top right of the
# editor). The app opens in a new window.
#
# Tabs:
#   Compare clubs : simulate a hole with two of your clubs and compare them
#   Best strategy : try every club in your bag at every aim point
#   My bag        : your skill level and club distances, saved as a profile
#   Build a hole  : draw your own hole (or trace a real one) and save it
#   Log a round   : enter a real round, shot by shot
#   My stats      : strokes gained from your real rounds
#
# A Shiny app has two parts:
#   ui     = what you SEE (sliders, buttons, pictures, tables)
#   server = what HAPPENS when you change something
# Shiny reruns only the parts that depend on what you changed. This idea is
# called "reactivity".
# -----------------------------------------------------------------------------

library(shiny)
library(ggplot2)

source("R/hole_model.R")    # the model: holes, shots, scoring, strategy
source("R/hole_builder.R")  # drawing your own holes, saving and loading
source("R/player.R")        # skill levels, bags and player profiles
source("R/rounds.R")        # logging rounds and strokes gained
source("R/draw_hole.R")     # drawing holes and shots
source("R/course.R")        # courses and printable game plans

starting_players <- load_players()

# Built-in holes plus any you've saved in the holes/ folder.
hole_label <- function(h) sprintf("%s (par %d, %d yds)", h$name, h$par, h$yards)
name_holes <- function(hs) setNames(hs, vapply(hs, hole_label, ""))
starting_holes <- name_holes(c(builtin_holes(), load_saved_holes()))



# UI --------------------------------------------------------------------------

compare_tab <- tabPanel(
  "Compare clubs",
  br(),
  fluidRow(
    column(4, selectInput("club_a", "Club 1", choices = CLUBS, selected = "Driver")),
    column(4, selectInput("club_b", "Club 2", choices = CLUBS, selected = "3 wood"))
  ),
  plotOutput("hole_plot", height = "380px", click = "hole_click"),
  p(em("Click anywhere on the hole to see what a ball there is worth.",
       "Flags at 100 (red), 150 (white) and 200 (blue) yards from the green.")),
  uiOutput("click_info"),
  h4("Results"),
  uiOutput("verdict"),
  tableOutput("summary_table"),
  p(em("Each ball is played from the tee until it's on or near the green;",
       "the short game and putting use expected strokes for your skill level",
       "(rounded estimates, not official data)."))
)

strategy_tab <- tabPanel(
  "Best strategy",
  br(),
  p("Tries every club in your bag at aim points from 30 yards right to 30 yards left,",
    "and finds the lowest expected score. Change your clubs in the My bag tab."),
  tableOutput("bag_table"),
  fluidRow(
    column(4, numericInput("strat_n", "Balls per option", 500, min = 200, max = 2000, step = 100)),
    column(8, br(), actionButton("find_best", "Find best strategy", class = "btn-primary"))
  ),
  uiOutput("strat_verdict"),
  plotOutput("strat_plot", height = "300px"),
  plotOutput("strat_hole", height = "340px"),
  tableOutput("strat_table"),
  hr(),
  h4("Then: how to play the next shots"),
  p("Using the best tee shot above, tries", nrow(plan_options), "plans: where to aim approach shots,",
    "when to go for the green, and where to lay up."),
  actionButton("find_plan", "Find best plan", class = "btn-primary"),
  uiOutput("plan_verdict"),
  tableOutput("plan_table"),
  p(em("Every option uses the same random swings (\"common random numbers\"),",
       "so the differences come from the strategy, not from luck."))
)

# One row of inputs per club.
start_bag <- starting_players[[1]]$bag
club_row <- function(i) {
  fluidRow(
    column(3, checkboxInput(paste0("inbag_", i), CLUBS[i], start_bag$in_bag[i])),
    column(3, numericInput(paste0("dist_", i), NULL, start_bag$distance[i], min = 50, max = 350, step = 5)),
    column(3, numericInput(paste0("sdl_", i), NULL, start_bag$sd_distance[i], min = 1, max = 60)),
    column(3, numericInput(paste0("sds_", i), NULL, start_bag$sd_side[i], min = 1, max = 60))
  )
}

bag_tab <- tabPanel(
  "My bag",
  br(),
  fluidRow(
    column(4, textInput("p_name", "Player name", starting_players[[1]]$name)),
    column(4, selectInput("p_level", "Skill level", skill_levels$level,
                          selected = starting_players[[1]]$level)),
    column(4, br(), actionButton("p_reset", "Use typical clubs for this level"))
  ),
  uiOutput("skill_info"),
  h4("Clubs"),
  fluidRow(
    column(3, strong("In bag")),
    column(3, strong("Average distance (yds)")),
    column(3, strong("Long/short scatter (yds)")),
    column(3, strong("Left/right scatter (yds)"))
  ),
  lapply(seq_along(CLUBS), club_row),
  helpText(
    "Scatter: about 2 in 3 of your shots finish within this many yards of your",
    "average distance (long/short) or your target line (left/right).",
    "Not sure? Hit 10 balls on a range or launch monitor: the spread of your",
    "middle 7 shots is roughly twice the scatter."
  ),
  actionButton("p_save", "Save player", class = "btn-success"),
  uiOutput("p_status")
)

builder_tab <- tabPanel(
  "Build a hole",
  br(),
  fluidRow(
    column(
      4,
      fileInput("bg_image", "1. Screenshot of the hole (optional, PNG or JPG)",
                accept = c(".png", ".jpg", ".jpeg")),
      textInput("b_name", "Hole name", placeholder = "e.g. Home Course #7"),
      fluidRow(
        column(5, numericInput("b_par", "Par", 4, min = 3, max = 5)),
        column(7, numericInput("b_yards", "Yards, tee to pin", NA, min = 50, max = 700))
      ),
      radioButtons("b_place", "2. What are you placing?",
                   choices = c("Tee" = "tee", "Pin" = "pin", "Fairway" = "fairway",
                               "Green" = "green", "Bunker" = "bunker", "Water" = "water",
                               "Out-of-bounds area" = "ob", "Tree" = "tree")),
      sliderInput("b_tree_r", "Tree size (radius, yards)", 3, 12, 6),
      actionButton("b_finish", "Finish shape"),
      actionButton("b_undo", "Undo"),
      actionButton("b_clear", "Clear all"),
      hr(),
      actionButton("b_save", "3. Save hole", class = "btn-success"),
      uiOutput("b_status")
    ),
    column(
      8,
      plotOutput("builder_plot", height = "560px", click = "builder_click"),
      helpText(
        "Click the tee, then the pin. For a shape, pick its type and click around",
        "its edge point by point, then press Finish shape (switching type also",
        "finishes it). Trees: one click per tree. Anything you don't draw is rough.",
        "With a screenshot, type the scorecard yardage so the app knows the scale.",
        "Without one, you're drawing in yards."
      )
    )
  )
)

round_example <- paste(
  "1 par4: T410 F152 G24 G3",
  "2 par3: T175 S12 G6",
  "3 par5: T530 R250P F95 G12 G2",
  sep = "\n")

log_tab <- tabPanel(
  "Log a round",
  br(),
  fluidRow(
    column(
      5,
      selectInput("r_edit", "Round", c("New round" = "new")),
      fluidRow(
        column(6, dateInput("r_date", "Date", value = Sys.Date())),
        column(6, textInput("r_course", "Course", placeholder = "e.g. Home Course"))
      ),
      textAreaInput("r_text", "Shots: one line per hole", rows = 16, width = "100%",
                    placeholder = round_example),
      actionButton("r_save", "Save round", class = "btn-success"),
      conditionalPanel("input.r_edit != 'new'",
        actionButton("r_remove", "Remove this round", class = "btn-outline-danger")),
      uiOutput("r_status"),
      hr(),
      h5("How to write a hole"),
      tags$pre(round_example),
      helpText(
        "Start each line with the hole number and par. Then, for every shot, a letter",
        "for where it was hit FROM and its distance to the hole:",
        tags$b("T"), "tee,", tags$b("F"), "fairway,", tags$b("R"), "rough,",
        tags$b("S"), "sand,", tags$b("X"), "recovery (trees etc.),",
        tags$b("G"), "green (distance in FEET; everything else in yards).",
        "Add", tags$b("P"), "after a shot for each penalty stroke it caused (water, OB).",
        "The last shot on each line is assumed to be holed."
      )
    ),
    column(
      7,
      h4("Check"),
      uiOutput("r_errors"),
      uiOutput("r_total"),
      tableOutput("r_preview")
    )
  )
)

starting_courses <- load_courses()
hole_names <- function(hs) unname(vapply(hs, function(h) h$name, ""))

plan_tab <- tabPanel(
  "Game plan",
  br(),
  p("Pick a course, and the app finds the best tee club, aim and plan for every hole for the",
    "player chosen on the left. Then download it as a PDF to take to the course."),
  fluidRow(
    column(
      4,
      selectInput("gp_course", "Course", choices = names(starting_courses)),
      tags$details(
        tags$summary("Make or change a course"),
        selectizeInput("gp_holes", "Holes, in playing order", multiple = TRUE,
                       choices = hole_names(starting_holes),
                       selected = starting_courses[[1]]$holes,
                       options = list(plugins = list("remove_button"))),
        textInput("gp_name", "Course name", placeholder = "e.g. Home Course"),
        actionButton("gp_save", "Save course"),
        uiOutput("gp_save_status"),
        helpText("Make holes in the Build a hole tab first. Add holes in the order you play them;",
                 "click the x on a hole to remove it.")
      ),
      numericInput("gp_n", "Balls per option (more = slower but steadier)", 300,
                   min = 100, max = 1000, step = 100),
      actionButton("gp_make", "Make game plan", class = "btn-primary"),
      br(), br(),
      uiOutput("gp_download_ui")
    ),
    column(
      8,
      uiOutput("gp_summary")
    )
  ),
  tableOutput("gp_table"),
  uiOutput("gp_show_ui"),
  plotOutput("gp_map", height = "380px"),
  uiOutput("gp_advice")
)

stats_tab <- tabPanel(
  "My stats",
  br(),
  fluidRow(
    column(4, selectInput("sg_bench", "Compare me with", skill_levels$level, selected = "10 handicap")),
    column(8, br(), checkboxInput("sg_examples", "Include example rounds (made up, for trying the app)",
                                  value = length(list.files(ROUNDS_DIR, pattern = "\\.csv$")) == 0))
  ),
  uiOutput("sg_headline"),
  fluidRow(
    column(6, plotOutput("sg_bar", height = "280px")),
    column(6, plotOutput("sg_trend", height = "280px"))
  ),
  h4("Rounds"),
  tableOutput("sg_rounds"),
  h4("Strokes gained by distance"),
  helpText("Average strokes gained per shot, and how many shots, for each kind of shot."),
  tableOutput("sg_bands"),
  h4("Your 10 costliest shots"),
  tableOutput("sg_worst"),
  p(em("Strokes gained = expected strokes before a shot, minus expected strokes after it,",
       "minus 1. Positive = better than the benchmark golfer. Amateur benchmarks are",
       "rough estimates scaled from tour averages."))
)

ui <- fluidPage(
  titlePanel("Golf hole simulator"),
  sidebarLayout(
    sidebarPanel(
      width = 3,
      selectInput("player", "Player", choices = names(starting_players)),
      selectInput("hole", "Hole", choices = names(starting_holes)),
      sliderInput("aim", "Tee shot aim (yards: + left, - right)", -30, 30, 0),

      tags$details(
        tags$summary("Plan for the next shots"),
        radioButtons("plan_target", "Approach shots: aim at",
                     c("The pin" = 0, "Between pin and middle" = 0.5, "Middle of the green" = 1)),
        selectInput("plan_go", "Go for the green",
                    c("Whenever I can reach it" = "Inf", "From 200 yds or closer" = "200",
                      "From 170 yds or closer" = "170", "Never: always lay up" = "0")),
        numericInput("plan_layup", "When laying up, leave (yds)", 100, min = 40, max = 160, step = 10),
        helpText("Matters most on long par 4s and par 5s. Best strategy can pick these for you.")
      ),

      tags$details(
        tags$summary("Advanced settings"),
        sliderInput("rough_mult", "Rough makes approach misses ___ times bigger", 1, 3, 1.6, step = 0.1),
        sliderInput("bunker_mult", "Fairway bunker makes approach misses ___ times bigger", 1, 3.5, 2, step = 0.1)
      ),

      hr(),
      numericInput("n_shots", "Balls per club", 1000, min = 100, max = 5000, step = 100),
      checkboxInput("show_paths", "Show shot paths", TRUE),
      checkboxInput("show_map", "Show expected-strokes map", FALSE),
      actionButton("rehit", "Hit new shots", class = "btn-primary")
    ),
    mainPanel(
      width = 9,
      tabsetPanel(id = "tabs", compare_tab, strategy_tab, bag_tab, builder_tab, log_tab, stats_tab, plan_tab)
    )
  )
)


# Server ----------------------------------------------------------------------
server <- function(input, output, session) {

  # All holes (grows when you save a new one).
  all_holes <- reactiveVal(starting_holes)
  hole <- reactive({
    req(input$hole %in% names(all_holes()))
    all_holes()[[input$hole]]
  })

  # ---- The player (from the My bag tab) ------------------------------------

  all_players <- reactiveVal(starting_players)

  # The player as currently shown in the My bag tab. debounce() waits until
  # you stop typing for a moment before re-simulating.
  current_player <- debounce(reactive({
    vals <- lapply(seq_along(CLUBS), function(i) c(
      input[[paste0("dist_", i)]], input[[paste0("sdl_", i)]], input[[paste0("sds_", i)]]))
    req(all(vapply(vals, function(v) length(v) == 3 && all(!is.na(v)) && all(v > 0), logical(1))))
    list(
      name  = input$p_name,
      level = input$p_level,
      bag   = data.frame(
        club        = CLUBS,
        in_bag      = vapply(seq_along(CLUBS), function(i) isTRUE(input[[paste0("inbag_", i)]]), logical(1)),
        distance    = vapply(vals, `[`, 0, 1),
        sd_distance = vapply(vals, `[`, 0, 2),
        sd_side     = vapply(vals, `[`, 0, 3)
      )
    )
  }), 600)

  # Fill the My bag tab with a player's details.
  show_player <- function(pl) {
    updateTextInput(session, "p_name", value = pl$name)
    updateSelectInput(session, "p_level", selected = pl$level)
    fill_bag(pl$bag)
  }
  fill_bag <- function(b) {
    for (i in seq_along(CLUBS)) {
      row <- b[b$club == CLUBS[i], ]
      if (nrow(row) == 0) next
      updateCheckboxInput(session, paste0("inbag_", i), value = isTRUE(row$in_bag))
      updateNumericInput(session, paste0("dist_", i), value = row$distance)
      updateNumericInput(session, paste0("sdl_", i), value = row$sd_distance)
      updateNumericInput(session, paste0("sds_", i), value = row$sd_side)
    }
  }

  observeEvent(input$player, {
    req(input$player %in% names(all_players()))
    show_player(all_players()[[input$player]])
  }, ignoreInit = TRUE)

  observeEvent(input$p_reset, fill_bag(preset_bag(input$p_level)))

  output$skill_info <- renderUI({
    s <- skill_levels[skill_levels$level == input$p_level, ]
    helpText(sprintf(
      "%s: approach shots miss by about %.1f%% of their length; short game and putting are scaled to this level (rough estimates).",
      s$level, 100 * s$approach_scatter))
  })

  observeEvent(input$p_save, {
    pl <- current_player()
    if (!nzchar(trimws(pl$name))) {
      output$p_status <- renderUI(tags$p(style = "color:#c62828", "Give the player a name."))
      return()
    }
    pl$name <- trimws(pl$name)
    path <- save_player(pl)
    players <- all_players()
    players[[pl$name]] <- pl
    all_players(players)
    updateSelectInput(session, "player", choices = names(players), selected = pl$name)
    output$p_status <- renderUI(tags$p(style = "color:#2e7d32; margin-top:10px",
                                       sprintf("Saved to %s. Pick this player from the sidebar any time.", path)))
  })

  params <- reactive({
    p <- player_params(current_player(), input$rough_mult, input$bunker_mult)
    p$approach_target <- as.numeric(input$plan_target)
    p$go_max          <- as.numeric(input$plan_go)
    p$layup_yards     <- if (is.numeric(input$plan_layup) && !is.na(input$plan_layup)) input$plan_layup else 100
    p
  })
  bag <- reactive(player_bag(current_player()))

  # Keep the Compare tab's club lists in step with what's in the bag.
  observe({
    clubs <- bag()$club
    a <- if (isolate(input$club_a) %in% clubs) isolate(input$club_a) else clubs[1]
    b <- if (isolate(input$club_b) %in% clubs) isolate(input$club_b) else clubs[min(2, length(clubs))]
    updateSelectInput(session, "club_a", choices = clubs, selected = a)
    updateSelectInput(session, "club_b", choices = clubs, selected = b)
  })

  # ---- Tab 1: Compare clubs ---------------------------------------------------

  shots <- reactive({
    input$rehit
    n <- max(100, min(5000, input$n_shots))
    h <- hole()
    p <- params()
    b <- bag()
    req(input$club_a %in% b$club, input$club_b %in% b$club, input$club_a != input$club_b)
    sims <- lapply(c(input$club_a, input$club_b), function(cl) {
      c_row <- b[b$club == cl, ]
      simulate_hole(cl, c_row$distance, c_row$sd_distance, c_row$sd_side, h,
                    n = n, aim = input$aim, p = p)
    })
    out <- rbind(sims[[1]], sims[[2]])
    attr(out, "paths") <- rbind(attr(sims[[1]], "paths"), attr(sims[[2]], "paths"))
    out
  })

  output$hole_plot <- renderPlot({
    map <- if (input$show_map) strokes_grid(hole(), params()) else NULL
    draw_hole(hole(), shots(), input$show_paths, map)
  })

  output$summary_table <- renderTable(summarise_shots(shots()), align = "l", digits = 0)

  output$verdict <- renderUI({
    s <- shots()
    a_name <- input$club_a; b_name <- input$club_b
    d <- s[s$club == a_name, ]
    w <- s[s$club == b_name, ]
    in_play <- function(x) mean(x$approach_yards[!(x$tee_lie %in% c("water", "OB"))])
    diff <- mean(w$score) - mean(d$score)
    se <- sqrt(var(d$score) / nrow(d) + var(w$score) / nrow(w))

    distances <- sprintf("%s leaves about <b>%.0f yards</b> in; %s leaves about <b>%.0f yards</b>.",
                         a_name, in_play(d), b_name, in_play(w))
    if (abs(diff) < 2 * se) {
      verdict <- sprintf("<b>Too close to call:</b> the difference (%.3f strokes) is within the simulation's random noise. Try more balls.", abs(diff))
    } else {
      better <- if (diff > 0) a_name else b_name
      verdict <- sprintf("<b>%s is better here</b>, by %.2f strokes per hole (about %.0f strokes if you played this hole 100 times).",
                         better, abs(diff), abs(diff) * 100)
    }
    HTML(paste0("<p style='font-size:16px'>", distances, "<br>", verdict, "</p>"))
  })

  output$click_info <- renderUI({
    click <- input$hole_click
    if (is.null(click)) return(NULL)
    h <- hole()
    lie <- classify_lie(click$x, click$y, h)
    finish <- strokes_to_finish(click$x, click$y, lie, h, params())
    yards <- yards_to_pin(click$x, click$y, h)
    HTML(sprintf(
      "<p>Clicked spot: <b>%s</b>, %.0f yards from the pin. A %s player averages about <b>%.2f</b> strokes to finish from here.</p>",
      lie, yards, tolower(current_player()$level), finish))
  })

  # ---- Tab 2: Best strategy -------------------------------------------------

  output$bag_table <- renderTable({
    b <- bag()
    data.frame(Club = b$club, `Distance (yds)` = b$distance,
               `Long/short scatter` = b$sd_distance, `Left/right scatter` = b$sd_side,
               check.names = FALSE)
  }, digits = 0)

  strategy <- eventReactive(input$find_best, {
    h <- hole()
    withProgress(message = "Trying every club and aim...", value = 0, {
      res <- find_best_strategy(h, bag(), n = input$strat_n, p = params(),
                                progress = function(step) incProgress(step))
    })
    list(hole = h, results = res, best = best_per_club(res))
  })

  output$strat_verdict <- renderUI({
    st <- strategy()
    top <- st$best[1, ]
    second <- st$best[2, ]
    aim_text <- function(a) if (a == 0) "straight at the middle" else
      sprintf("%d yards %s", abs(a), if (a > 0) "left" else "right")
    HTML(sprintf(
      "<p style='font-size:16px'>On <b>%s</b>, the best tee shot is <b>%s, aimed %s</b>: expected score <b>%.2f</b>, leaving about %.0f yards in.<br>Next best: %s aimed %s (%.2f).</p>",
      st$hole$name, top$club, aim_text(top$aim), top$expected_score, top$approach_yards,
      second$club, aim_text(second$aim), second$expected_score))
  })

  output$strat_plot <- renderPlot({
    st <- strategy()
    ggplot(st$results, aes(aim, expected_score, colour = club)) +
      geom_line(linewidth = 1) +
      geom_point(data = st$best, size = 3) +
      scale_colour_manual(values = line_colours, name = NULL) +
      scale_x_continuous(breaks = seq(-30, 30, 10),
                         labels = function(a) ifelse(a == 0, "0", ifelse(a > 0, paste(a, "L"), paste(-a, "R")))) +
      labs(x = "Aim (yards right / left of centre)", y = "Expected score",
           title = "Expected score by club and aim (lower is better; dots = best aim)") +
      theme_minimal(base_size = 13) +
      theme(legend.position = "right")
  })

  # The winning strategy drawn on the hole.
  output$strat_hole <- renderPlot({
    st <- strategy()
    top <- st$best[1, ]
    b <- bag()
    club <- b[b$club == as.character(top$club), ]
    set.seed(2024)
    s <- simulate_hole(club$club, club$distance, club$sd_distance, club$sd_side,
                       st$hole, n = 500, aim = top$aim, p = params())
    draw_hole(st$hole, s, show_paths = TRUE) +
      ggtitle(sprintf("Best option: %s, aim %+d yards", top$club, top$aim))
  })

  output$strat_table <- renderTable({
    best <- strategy()$best
    data.frame(Club = best$club,
               `Best aim` = ifelse(best$aim == 0, "Centre",
                                   ifelse(best$aim > 0, paste(best$aim, "yds left"), paste(-best$aim, "yds right"))),
               `Expected score` = sprintf("%.2f", best$expected_score),
               `Approach left (yds)` = round(best$approach_yards),
               `Fairway hit %` = round(best$fairway_pct),
               check.names = FALSE)
  }, digits = 0)

  best_plan <- eventReactive(input$find_plan, {
    st <- tryCatch(strategy(), error = function(e) NULL)
    validate(need(!is.null(st), "Click 'Find best strategy' first, to pick the tee shot."))
    top <- st$best[1, ]
    b <- bag()
    club <- b[b$club == as.character(top$club), ]
    withProgress(message = "Trying every plan...", value = 0, {
      res <- find_best_plan(st$hole, club, top$aim, n = input$strat_n, p = params(),
                            progress = function(step) incProgress(step))
    })
    list(hole = st$hole, tee = top, results = res)
  })

  output$plan_verdict <- renderUI({
    bp <- best_plan()
    r <- bp$results
    current <- r$expected_score[r$approach_target == as.numeric(input$plan_target) &
                                r$go_max == as.numeric(input$plan_go) &
                                r$layup_yards == input$plan_layup]
    in_use <- length(current) == 1 && current - r$expected_score[1] < 0.005
    gain <- if (in_use) " You're using this plan." else if (length(current) == 1)
      sprintf(" That's %.2f strokes better than your current plan.", current - r$expected_score[1]) else ""
    tagList(
      HTML(sprintf("<p style='font-size:16px'>Best plan after %s: <b>%s</b> (expected score <b>%.2f</b>).%s</p>",
                   bp$tee$club, r$plan[1], r$expected_score[1], gain)),
      if (!in_use) actionButton("use_plan", "Use this plan")
    )
  })

  output$plan_table <- renderTable({
    r <- head(best_plan()$results, 8)
    data.frame(Plan = r$plan, `Expected score` = sprintf("%.2f", r$expected_score), check.names = FALSE)
  })

  observeEvent(input$use_plan, {
    top <- best_plan()$results[1, ]
    updateRadioButtons(session, "plan_target", selected = as.character(top$approach_target))
    updateSelectInput(session, "plan_go", selected = as.character(top$go_max))
    updateNumericInput(session, "plan_layup", value = top$layup_yards)
  })

  # ---- Tab 3: Build a hole ---------------------------------------------------

  drawing <- reactiveValues(
    tee = NULL, pin = NULL, shapes = list(),
    current = data.frame(x = numeric(0), y = numeric(0)), current_type = NULL,
    trees = data.frame(x = numeric(0), y = numeric(0), r = numeric(0)),
    history = character(0), status = NULL
  )

  bg <- reactive({
    f <- input$bg_image
    if (is.null(f)) return(NULL)
    tryCatch(read_hole_image(f$datapath, f$name), error = function(e) NULL)
  })

  # Close the shape being drawn (needs at least 3 points).
  finish_current <- function() {
    if (nrow(drawing$current) >= 3) {
      drawing$shapes[[length(drawing$shapes) + 1]] <-
        list(type = drawing$current_type, x = drawing$current$x, y = drawing$current$y)
      drawing$history <- c(drawing$history, "shape")
    }
    drawing$current <- data.frame(x = numeric(0), y = numeric(0))
    drawing$current_type <- NULL
  }

  observeEvent(input$builder_click, {
    pt <- c(input$builder_click$x, input$builder_click$y)
    type <- input$b_place
    if (type == "tee") {
      drawing$tee <- pt
    } else if (type == "pin") {
      drawing$pin <- pt
    } else if (type == "tree") {
      drawing$trees <- rbind(drawing$trees, data.frame(x = pt[1], y = pt[2], r = input$b_tree_r))
      drawing$history <- c(drawing$history, "tree")
    } else {
      drawing$current <- rbind(drawing$current, data.frame(x = pt[1], y = pt[2]))
      drawing$current_type <- type
    }
  })

  observeEvent(input$b_place, finish_current())
  observeEvent(input$b_finish, finish_current())

  observeEvent(input$b_undo, {
    if (nrow(drawing$current) > 0) {
      drawing$current <- head(drawing$current, -1)
    } else if (length(drawing$history) > 0) {
      last <- tail(drawing$history, 1)
      if (last == "shape") drawing$shapes <- head(drawing$shapes, -1)
      if (last == "tree")  drawing$trees  <- head(drawing$trees, -1)
      drawing$history <- head(drawing$history, -1)
    }
  })

  observeEvent(input$b_clear, {
    drawing$tee <- NULL; drawing$pin <- NULL; drawing$shapes <- list()
    drawing$current <- data.frame(x = numeric(0), y = numeric(0))
    drawing$trees <- data.frame(x = numeric(0), y = numeric(0), r = numeric(0))
    drawing$history <- character(0); drawing$status <- NULL
  })

  observeEvent(input$b_save, {
    finish_current()
    if (!is.null(bg()) && is.na(input$b_yards)) {
      drawing$status <- list(ok = FALSE, msg = "With a screenshot, enter the yardage (tee to pin) so the app knows the scale.")
      return()
    }
    res <- drawing_to_spec(input$b_name, input$b_par, input$b_yards,
                           drawing$tee, drawing$pin, drawing$shapes, drawing$trees)
    if (!is.null(res$error)) {
      drawing$status <- list(ok = FALSE, msg = res$error)
      return()
    }
    path <- save_spec(res$spec)
    new_hole <- hole_from_spec(res$spec)
    holes <- all_holes()
    holes <- holes[vapply(holes, function(h) h$name != new_hole$name, logical(1))]  # replace same name
    holes <- name_holes(c(holes, list(new_hole)))
    all_holes(holes)
    updateSelectInput(session, "hole", choices = names(holes), selected = hole_label(new_hole))
    drawing$status <- list(ok = TRUE, msg = sprintf(
      "Saved to %s (%d yards). It's now selected in the Hole list: open the other tabs to play it.",
      path, new_hole$yards))
  })

  output$b_status <- renderUI({
    s <- drawing$status
    if (is.null(s)) return(NULL)
    tags$p(style = paste0("margin-top:10px; color:", if (s$ok) "#2e7d32" else "#c62828"), s$msg)
  })

  output$builder_plot <- renderPlot({
    img <- bg()
    if (!is.null(img)) {
      w <- dim(img)[2]; h <- dim(img)[1]
      p <- ggplot() +
        geom_blank(data = data.frame(x = c(0, w), y = c(0, h)), aes(x, y)) +
        annotation_raster(img, xmin = 0, xmax = w, ymin = 0, ymax = h) +
        coord_fixed(xlim = c(0, w), ylim = c(0, h), expand = FALSE) +
        labs(x = "pixels", y = "pixels")
      tree_size <- 3
    } else {
      len <- max(500, ifelse(is.na(input$b_yards), 0, input$b_yards) + 60)
      p <- ggplot() +
        geom_blank(data = data.frame(x = c(-20, len), y = c(-100, 100)), aes(x, y)) +
        coord_fixed(xlim = c(-20, len), ylim = c(-100, 100), expand = FALSE) +
        scale_x_continuous(breaks = seq(0, len, 50)) +
        labs(x = "Yards (tee at 0)", y = "Yards left (+) / right (-)") +
        theme(panel.background = element_rect(fill = "#4b8a35"),
              panel.grid.major = element_line(colour = "#5e9c47"),
              panel.grid.minor = element_blank())
      tree_size <- 3
    }

    if (length(drawing$shapes) > 0) {
      shapes <- do.call(rbind, lapply(seq_along(drawing$shapes), function(i) {
        s <- drawing$shapes[[i]]
        data.frame(id = i, type = s$type, x = s$x, y = s$y)
      }))
      p <- p + geom_polygon(data = shapes, aes(x, y, group = id, fill = type),
                            colour = "black", linewidth = 0.3, alpha = 0.6) +
        scale_fill_manual(values = builder_colours, name = NULL)
    }
    if (nrow(drawing$trees) > 0) {
      p <- p + geom_point(data = drawing$trees, aes(x, y), shape = 21, size = tree_size + 2,
                          fill = "#2c5a22", colour = "black")
    }
    if (nrow(drawing$current) > 0) {
      p <- p + geom_path(data = drawing$current, aes(x, y), colour = "#e53935", linewidth = 0.8) +
        geom_point(data = drawing$current, aes(x, y), colour = "#e53935", size = 2)
    }
    if (!is.null(drawing$tee)) {
      p <- p + annotate("point", x = drawing$tee[1], y = drawing$tee[2], shape = 22,
                        size = 5, fill = "white", colour = "black") +
        annotate("text", x = drawing$tee[1], y = drawing$tee[2], label = "TEE",
                 vjust = -1.4, fontface = "bold", colour = "white")
    }
    if (!is.null(drawing$pin)) {
      p <- p + annotate("point", x = drawing$pin[1], y = drawing$pin[2], shape = 24,
                        size = 4, fill = "#e53935", colour = "black") +
        annotate("text", x = drawing$pin[1], y = drawing$pin[2], label = "PIN",
                 vjust = -1.4, fontface = "bold", colour = "white")
    }
    if (!is.null(drawing$tee) && !is.null(drawing$pin)) {
      p <- p + annotate("segment", x = drawing$tee[1], y = drawing$tee[2],
                        xend = drawing$pin[1], yend = drawing$pin[2],
                        linetype = "dashed", colour = "white")
    }
    p + theme(legend.position = "bottom")
  })
  # ---- Tab 5: Log a round -----------------------------------------------------

  rounds_version <- reactiveVal(0)   # bumped after saving, so stats reload

  parsed_round <- reactive(parse_round_text(input$r_text))

  # Your saved rounds (not the examples), newest first, for the Round menu.
  my_rounds <- reactive({
    rounds_version()
    load_rounds(include_examples = FALSE)
  })
  refresh_round_menu <- function(selected = "new") {
    s <- my_rounds()
    idx <- rounds_index(s)
    choices <- c("New round" = "new")
    if (!is.null(idx)) {
      idx <- idx[order(idx$date, decreasing = TRUE), ]
      choices <- c(choices, setNames(idx$round_id,
                                     paste("Edit:", format(idx$date, "%b %d, %Y"), "-", idx$course)))
    }
    updateSelectInput(session, "r_edit", choices = choices, selected = selected)
  }
  # Rebuild the menu whenever rounds change. After saving or removing we go
  # back to "New round"; otherwise keep whatever was selected.
  reset_menu <- FALSE
  observe({
    ids <- rounds_index(my_rounds())$round_id
    keep <- isolate(input$r_edit)
    sel <- if (!reset_menu && !is.null(keep) && keep %in% ids) keep else "new"
    reset_menu <<- FALSE
    refresh_round_menu(sel)
  })

  # Picking a saved round loads it for editing; "New round" clears the form.
  observeEvent(input$r_edit, {
    if (input$r_edit == "new") {
      updateTextAreaInput(session, "r_text", value = "")
      updateTextInput(session, "r_course", value = "")
      updateDateInput(session, "r_date", value = Sys.Date())
      return()
    }
    s <- isolate(my_rounds())
    d <- s[s$round_id == input$r_edit, ]
    if (nrow(d) == 0) return()
    output$r_status <- renderUI(NULL)
    updateTextAreaInput(session, "r_text", value = shots_to_text(d))
    updateTextInput(session, "r_course", value = d$course[1])
    updateDateInput(session, "r_date", value = d$date[1])
  }, ignoreInit = TRUE)

  observeEvent(input$r_remove, {
    req(input$r_edit != "new")
    remove_round(input$r_edit)
    reset_menu <<- TRUE
    rounds_version(rounds_version() + 1)
    output$r_status <- renderUI(tags$p(style = "color:#2e7d32; margin-top:10px",
      "Round removed (moved to rounds/removed/, so you can get it back)."))
  })

  describe_shot <- function(lie, distance) {
    unit <- ifelse(lie == "green", "ft", "yds")
    sprintf("%s %s %s", tools::toTitleCase(lie), format(distance), unit)
  }

  output$r_errors <- renderUI({
    errs <- parsed_round()$errors
    if (length(errs) == 0) return(NULL)
    tags$div(style = "color:#c62828", tags$b("Fix these lines:"), tags$ul(lapply(errs, tags$li)))
  })

  output$r_total <- renderUI({
    sc <- hole_scores(parsed_round()$shots)
    if (nrow(sc) == 0) return(helpText("Start typing on the left and your round appears here."))
    diff <- sum(sc$score) - sum(sc$par)
    tags$p(style = "font-size:16px", sprintf("%d holes: %d strokes (%s)", nrow(sc), sum(sc$score),
                                             if (diff == 0) "even par" else sprintf("%+d", diff)))
  })

  output$r_preview <- renderTable({
    shots <- parsed_round()$shots
    if (nrow(shots) == 0) return(NULL)
    sc <- hole_scores(shots)
    sc$`To par` <- sprintf("%+d", sc$score - sc$par)
    sc$Shots <- vapply(sc$hole, function(h) {
      d <- shots[shots$hole == h, ]
      paste0(paste(paste0(describe_shot(d$lie, d$distance), ifelse(d$penalty > 0, " (+penalty)", "")),
                   collapse = " → "), " → holed")
    }, "")
    names(sc)[1:3] <- c("Hole", "Par", "Score")
    sc
  })

  observeEvent(input$r_save, {
    r <- parsed_round()
    msg <- NULL
    if (length(r$errors) > 0) msg <- "Fix the lines marked in red first."
    else if (nrow(r$shots) == 0) msg <- "Enter at least one hole."
    else if (!nzchar(trimws(input$r_course))) msg <- "Enter the course name."
    if (!is.null(msg)) {
      output$r_status <- renderUI(tags$p(style = "color:#c62828; margin-top:10px", msg))
      return()
    }
    editing <- input$r_edit != "new"
    path <- save_round(r$shots, input$r_date, trimws(input$r_course),
                       path = if (editing) input$r_edit else NULL)
    reset_menu <<- TRUE
    rounds_version(rounds_version() + 1)
    updateTextAreaInput(session, "r_text", value = "")
    output$r_status <- renderUI(tags$p(style = "color:#2e7d32; margin-top:10px",
      sprintf("%s %s. See it in the My stats tab.", if (editing) "Updated" else "Saved to",
              basename(path))))
  })

  # ---- Tab 6: My stats ------------------------------------------------------------

  all_shots <- reactive({
    rounds_version()
    load_rounds(include_examples = input$sg_examples)
  })

  sg_shots <- reactive({
    s <- all_shots()
    validate(need(!is.null(s), "No rounds yet. Log one in the Log a round tab, or tick 'Include example rounds'."))
    add_strokes_gained(s, benchmark_params(input$sg_bench))
  })

  sg_rounds <- reactive(round_summary(sg_shots(), rounds_index(all_shots())))

  # Strokes gained per 18 holes, so 9-hole and partial rounds count fairly.
  per_18 <- function(rs, cols) vapply(cols, function(cl) sum(rs[[cl]]) / sum(rs$holes) * 18, 0)

  output$sg_headline <- renderUI({
    rs <- sg_rounds()
    per_round <- per_18(rs, CATEGORIES)
    worst <- names(which.min(per_round)); best <- names(which.max(per_round))
    total <- per_18(rs, "Total")[[1]]
    full <- rs[rs$holes == 18, ]
    avg <- if (nrow(full) > 0) sprintf(", average 18-hole score %.1f", mean(full$score)) else ""
    HTML(sprintf(
      "<p style='font-size:16px'>Over <b>%d round%s</b> (%d holes%s), compared with a %s you %s <b>%.1f strokes per 18 holes</b>.<br>Biggest strength: <b>%s</b> (%+.1f). Biggest weakness: <b>%s</b> (%+.1f).</p>",
      nrow(rs), if (nrow(rs) == 1) "" else "s", sum(rs$holes), avg, tolower(input$sg_bench),
      if (total >= 0) "gain" else "lose", abs(total),
      best, per_round[[best]], worst, per_round[[worst]]))
  })

  output$sg_bar <- renderPlot({
    rs <- sg_rounds()
    d <- data.frame(category = factor(CATEGORIES, levels = rev(CATEGORIES)),
                    sg = per_18(rs, CATEGORIES))
    ggplot(d, aes(sg, category, fill = sg >= 0)) +
      geom_col(width = 0.6) +
      geom_vline(xintercept = 0, colour = "grey30") +
      geom_text(aes(label = sprintf("%+.1f", sg), hjust = ifelse(sg >= 0, -0.15, 1.15)), size = 4.5) +
      scale_fill_manual(values = c(`TRUE` = "#2e7d32", `FALSE` = "#c62828"), guide = "none") +
      scale_x_continuous(expand = expansion(mult = 0.3)) +
      labs(x = "Strokes gained per 18 holes", y = NULL, title = "Where you gain and lose") +
      theme_minimal(base_size = 13)
  })

  output$sg_trend <- renderPlot({
    rs <- sg_rounds()
    long <- do.call(rbind, lapply(c(CATEGORIES, "Total"), function(cat)
      data.frame(date = rs$date, category = cat, sg = rs[[cat]])))
    long$category <- factor(long$category, levels = c("Total", CATEGORIES))
    ggplot(long, aes(date, sg, colour = category, linewidth = category == "Total")) +
      geom_hline(yintercept = 0, colour = "grey50") +
      geom_line() + geom_point(size = 2) +
      scale_linewidth_manual(values = c(`TRUE` = 1.6, `FALSE` = 0.7), guide = "none") +
      scale_colour_manual(values = c(Total = "black", `Off the tee` = "#f9a825", Approach = "#0288d1",
                                     `Around the green` = "#8e24aa", Putting = "#d81b60"), name = NULL) +
      labs(x = NULL, y = "Strokes gained", title = "Round by round") +
      theme_minimal(base_size = 13) + theme(legend.position = "bottom") +
      guides(colour = guide_legend(nrow = 2))
  })

  output$sg_rounds <- renderTable({
    rs <- sg_rounds()
    out <- data.frame(Date = format(rs$date, "%b %d, %Y"), Course = rs$course, Holes = rs$holes,
                      Score = rs$score, `To par` = sprintf("%+d", rs$score - rs$par), check.names = FALSE)
    for (cat in c(CATEGORIES, "Total")) out[[cat]] <- sprintf("%+.2f", rs[[cat]])
    out[order(rs$date, decreasing = TRUE), ]
  })

  output$sg_bands <- renderTable({
    s <- sg_shots()
    band <- ifelse(s$category == "Putting",
                   as.character(cut(s$distance, c(0, 3, 6, 10, 20, 40, Inf),
                                    labels = c("0-3 ft", "3-6 ft", "6-10 ft", "10-20 ft", "20-40 ft", "40+ ft"))),
            ifelse(s$category == "Approach",
                   as.character(cut(s$distance, c(30, 100, 150, 200, Inf),
                                    labels = c("30-100 yds", "100-150 yds", "150-200 yds", "200+ yds"))),
            ifelse(s$category == "Around the green",
                   ifelse(s$lie == "sand", "Bunker shots", "Chips and pitches"), "Tee shots")))
    s$band <- band
    out <- do.call(rbind, lapply(split(s, paste(s$category, s$band)), function(d) data.frame(
      Category = d$category[1], Shot = d$band[1],
      Shots = nrow(d), `Avg strokes gained` = sprintf("%+.2f", mean(d$strokes_gained)),
      check.names = FALSE)))
    band_order <- c("Tee shots", "30-100 yds", "100-150 yds", "150-200 yds", "200+ yds",
                    "Chips and pitches", "Bunker shots",
                    "0-3 ft", "3-6 ft", "6-10 ft", "10-20 ft", "20-40 ft", "40+ ft")
    out[order(match(out$Shot, band_order)), ]
  })

  output$sg_worst <- renderTable({
    s <- sg_shots()
    key <- paste(s$round_id, s$hole)
    next_desc <- c(describe_shot(s$lie[-1], s$distance[-1]), "")
    last <- c(key[-1] != key[-length(key)], TRUE)
    s$result <- ifelse(last, "Holed", next_desc)
    w <- head(s[order(s$strokes_gained), ], 10)
    data.frame(Date = format(w$date, "%b %d"), Hole = w$hole, Shot = w$shot,
               From = describe_shot(w$lie, w$distance),
               `Finished` = paste0(w$result, ifelse(w$penalty > 0, sprintf(" (+%d penalty)", w$penalty), "")),
               `Strokes gained` = sprintf("%+.2f", w$strokes_gained), check.names = FALSE)
  })

  # ---- Tab 7: Game plan ---------------------------------------------------------

  all_courses <- reactiveVal(starting_courses)

  # Keep the hole list up to date when you build new holes.
  observe({
    updateSelectizeInput(session, "gp_holes", choices = hole_names(all_holes()),
                         selected = isolate(input$gp_holes))
  })

  # Picking a course fills in its holes and name.
  observeEvent(input$gp_course, {
    cr <- all_courses()[[input$gp_course]]
    req(cr)
    updateSelectizeInput(session, "gp_holes", selected = cr$holes)
    updateTextInput(session, "gp_name", value = if (grepl("built-in", cr$name)) "" else cr$name)
  })

  observeEvent(input$gp_save, {
    msg <- if (length(input$gp_holes) == 0) "Add at least one hole." else
      if (!nzchar(trimws(input$gp_name))) "Give the course a name." else NULL
    if (!is.null(msg)) {
      output$gp_save_status <- renderUI(tags$p(style = "color:#c62828", msg))
      return()
    }
    path <- save_course(trimws(input$gp_name), input$gp_holes)
    courses <- load_courses()
    all_courses(courses)
    updateSelectInput(session, "gp_course", choices = names(courses), selected = trimws(input$gp_name))
    output$gp_save_status <- renderUI(tags$p(style = "color:#2e7d32", paste("Saved to", path)))
  })

  game_plan <- eventReactive(input$gp_make, {
    validate(need(length(input$gp_holes) > 0, "Add some holes to the course first."))
    holes <- course_holes(list(holes = input$gp_holes), unname(all_holes()))
    player <- current_player()
    b <- bag()
    p <- params()
    withProgress(message = sprintf("Planning %d holes...", length(holes)), value = 0, {
      gp <- make_game_plan(holes, b, p, n = input$gp_n,
                           progress = function(step) incProgress(step))
    })
    course <- if (nzchar(trimws(input$gp_name))) trimws(input$gp_name) else input$gp_course
    list(plan = gp, holes = holes, bag = b, params = p,
         player = if (nzchar(player$name)) player$name else player$level, course = course)
  })

  output$gp_summary <- renderUI({
    g <- game_plan()
    gp <- g$plan
    diff <- sum(gp$expected_score) - sum(gp$par)
    HTML(sprintf(
      "<p style='font-size:16px'>Game plan for <b>%s</b> at <b>%s</b>: expected score <b>%.1f</b> (%+.1f over %d holes).<br>Toughest hole for you: <b>%s</b> (%+.2f over par).</p>",
      g$player, g$course, sum(gp$expected_score), diff, nrow(gp),
      gp$name[which.max(gp$expected_score - gp$par)], max(gp$expected_score - gp$par)))
  })

  output$gp_table <- renderTable({
    gp <- game_plan()$plan
    data.frame(Hole = gp$hole, Name = sub("^Hole [0-9]+: ", "", gp$name), Par = as.integer(gp$par),
               Yards = as.integer(gp$yards), `Tee shot` = paste0(gp$club, ", aim ", gp$aim_text),
               `Next shots` = ifelse(nzchar(plan_advice(gp)), plan_advice(gp), "-"),
               Expected = sprintf("%.2f", gp$expected_score), check.names = FALSE)
  })

  output$gp_show_ui <- renderUI({
    gp <- game_plan()$plan
    selectInput("gp_show", "Show hole", choices = setNames(seq_len(nrow(gp)), gp$name))
  })

  output$gp_map <- renderPlot({
    g <- game_plan()
    i <- as.integer(req(input$gp_show))
    req(i <= nrow(g$plan))
    game_plan_map(g$plan[i, ], g$holes[[i]], g$bag, g$params)
  })

  output$gp_advice <- renderUI({
    g <- game_plan()
    i <- as.integer(req(input$gp_show))
    req(i <= nrow(g$plan))
    tags$p(style = "font-size:15px; white-space:pre-line", hole_advice(g$plan[i, ]))
  })

  output$gp_download_ui <- renderUI({
    game_plan()
    downloadButton("gp_pdf", "Download PDF")
  })

  output$gp_pdf <- downloadHandler(
    filename = function() {
      slug <- gsub("^-|-$", "", gsub("[^a-z0-9]+", "-", tolower(game_plan()$course)))
      paste0("game-plan-", slug, ".pdf")
    },
    content = function(file) {
      g <- game_plan()
      game_plan_pdf(g$plan, g$holes, g$bag, g$params, file, g$player, g$course)
    }
  )
}

shinyApp(ui, server)
