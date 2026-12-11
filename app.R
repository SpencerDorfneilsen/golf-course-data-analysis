# app.R: Golf hole simulator (a Shiny app)
# -----------------------------------------------------------------------------
# How to run: open this file in RStudio and click "Run App" (top right of the
# editor). The app opens in a new window.
#
# A Shiny app has two parts:
#   ui     = what you SEE (sliders, buttons, the chart, the table)
#   server = what HAPPENS when you change something (re-simulate, redraw)
# Shiny reruns only the parts that depend on whatever you changed. This
# idea is called "reactivity".
# -----------------------------------------------------------------------------

library(shiny)
library(ggplot2)

source("R/hole_model.R")  # the model: hole layout, shot scatter, scoring

hole <- make_hole()

surface_colours <- c(
  rough   = "#4f8a3c",
  fairway = "#86c766",
  green   = "#b5e59a",
  bunker  = "#eedfb3",
  water   = "#5b9bd5"
)
club_colours <- c(Driver = "#ffb300", `3 wood` = "#ffffff")


# UI: the layout of the page --------------------------------------------------
ui <- fluidPage(
  titlePanel("Golf hole simulator: Driver or 3 wood?"),

  sidebarLayout(
    sidebarPanel(
      width = 3,

      h4("Driver"),
      sliderInput("driver_dist", "Average distance (yards)", 220, 320, 285, step = 5),
      sliderInput("driver_sd", "Left/right scatter (yards)", 4, 30, 16),

      h4("3 wood"),
      sliderInput("wood_dist", "Average distance (yards)", 200, 290, 255, step = 5),
      sliderInput("wood_sd", "Left/right scatter (yards)", 4, 30, 11),

      h4("Strategy"),
      sliderInput("aim", "Aim (yards: + left, - right)", -20, 20, 0),

      h4("Penalties"),
      sliderInput("rough_penalty", "Extra strokes from rough", 0, 0.8, 0.25, step = 0.05),
      sliderInput("sand_penalty", "Extra strokes from a bunker", 0, 1, 0.35, step = 0.05),

      hr(),
      numericInput("n_shots", "Shots per club", 1000, min = 100, max = 5000, step = 100),
      checkboxInput("show_map", "Show expected-strokes map", FALSE),
      actionButton("rehit", "Hit new shots", class = "btn-primary")
    ),

    mainPanel(
      width = 9,
      plotOutput("hole_plot", height = "340px", click = "hole_click"),
      p(em("Click anywhere on the hole to see what a ball there is worth.")),
      uiOutput("click_info"),
      h4("Results"),
      uiOutput("verdict"),
      tableOutput("summary_table"),
      p(em("Expected score = average strokes to finish the hole, for a tour-level player,",
           "based on where each tee shot ended up. Baseline values are rounded estimates."))
    )
  )
)


# Server: what happens when inputs change -------------------------------------
server <- function(input, output, session) {

  # Re-simulate whenever a slider changes or "Hit new shots" is clicked.
  shots <- reactive({
    input$rehit           # listening to the button makes it trigger a rerun
    n <- max(100, min(5000, input$n_shots))

    rbind(
      simulate_tee_shots("Driver", input$driver_dist, sd_distance = 12,
                         sd_side = input$driver_sd, hole = hole, n = n, aim = input$aim,
                         rough_penalty = input$rough_penalty, sand_penalty = input$sand_penalty),
      simulate_tee_shots("3 wood", input$wood_dist, sd_distance = 10,
                         sd_side = input$wood_sd, hole = hole, n = n, aim = input$aim,
                         rough_penalty = input$rough_penalty, sand_penalty = input$sand_penalty)
    )
  })

  grid <- reactive({
    strokes_grid(hole, input$rough_penalty, input$sand_penalty)
  })

  # The hole picture.
  output$hole_plot <- renderPlot({
    s <- shots()
    b <- hole$bounds

    p <- ggplot() +
      # Rough covers everything inside the bounds.
      annotate("rect", xmin = b$x[1], xmax = b$x[2], ymin = b$y[1], ymax = b$y[2],
               fill = surface_colours[["rough"]])

    if (input$show_map) {
      p <- p +
        geom_raster(data = grid(), aes(x, y, fill = strokes), alpha = 0.95) +
        scale_fill_viridis_c(name = "Strokes to\nfinish", option = "magma",
                             direction = -1, limits = c(1, 4.5)) +
        geom_polygon(data = hole$shapes, aes(x, y, group = id),
                     fill = NA, colour = "white", linewidth = 0.5)
    } else {
      p <- p +
        geom_polygon(data = hole$shapes, aes(x, y, group = id, fill = type),
                     colour = "grey20", linewidth = 0.2) +
        scale_fill_manual(values = surface_colours, guide = "none")
    }

    # Draw at most 300 shots per club so the hole stays visible
    # (the results table still uses every shot).
    s_plot <- do.call(rbind, lapply(split(s, s$club), function(d) head(d, 300)))

    p +
      geom_point(data = s_plot, aes(x, y, colour = club), size = 1.2, alpha = 0.6) +
      scale_colour_manual(values = club_colours, name = NULL) +
      annotate("point", x = hole$tee["x"], y = hole$tee["y"], shape = 22,
               size = 4, fill = "white", colour = "black") +
      annotate("segment", x = hole$pin["x"], xend = hole$pin["x"],
               y = hole$pin["y"], yend = hole$pin["y"] + 10, linewidth = 0.8) +
      annotate("point", x = hole$pin["x"], y = hole$pin["y"] + 10, shape = 17,
               size = 3, colour = "red") +
      coord_fixed(xlim = b$x, ylim = b$y, expand = FALSE) +
      labs(x = "Yards from tee", y = "Yards left (+) / right (-)") +
      theme_minimal(base_size = 13) +
      theme(legend.position = "bottom",
            panel.background = element_rect(fill = "grey85", colour = NA)) +
      guides(colour = guide_legend(override.aes = list(size = 4, alpha = 1)))
  })

  # Summary table.
  output$summary_table <- renderTable(summarise_shots(shots()), digits = 2)

  # Plain-English verdict.
  output$verdict <- renderUI({
    s <- shots()
    d <- s$expected_score[s$club == "Driver"]
    w <- s$expected_score[s$club == "3 wood"]
    diff <- mean(w) - mean(d)
    # Random simulations wobble a little, so check whether the gap is bigger
    # than the wobble (about 2 standard errors).
    se <- sqrt(var(d) / length(d) + var(w) / length(w))

    if (abs(diff) < 2 * se) {
      msg <- sprintf("Too close to call: the difference (%.3f strokes) is within the simulation's random noise.", abs(diff))
    } else {
      better <- if (diff > 0) "Driver" else "3 wood"
      msg <- sprintf("<b>%s</b> is better here, by %.2f strokes per hole (about %.0f strokes if you played this hole 100 times).",
                     better, abs(diff), abs(diff) * 100)
    }
    HTML(paste0("<p style='font-size:16px'>", msg, "</p>"))
  })

  # Info about a clicked spot.
  output$click_info <- renderUI({
    click <- input$hole_click
    if (is.null(click)) return(NULL)
    lie <- classify_lie(click$x, click$y, hole)
    finish <- strokes_to_finish(click$x, click$y, lie, hole,
                                input$rough_penalty, input$sand_penalty)
    yards <- sqrt((click$x - hole$pin["x"])^2 + (click$y - hole$pin["y"])^2)
    HTML(sprintf(
      "<p>Clicked spot: <b>%s</b>, %.0f yards from the pin. Expected strokes to finish: <b>%.2f</b> (so a tee shot ending here means an expected score of %.2f).</p>",
      lie, yards, finish, 1 + finish))
  })
}

shinyApp(ui, server)
