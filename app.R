# app.R: Golf hole simulator (a Shiny app)
# -----------------------------------------------------------------------------
# How to run: open this file in RStudio and click "Run App" (top right of the
# editor). The app opens in a new window.
#
# A Shiny app has two parts:
#   ui     = what you SEE (sliders, buttons, the picture, the table)
#   server = what HAPPENS when you change something (re-simulate, redraw)
# Shiny reruns only the parts that depend on what you changed. This idea is
# called "reactivity".
# -----------------------------------------------------------------------------

library(shiny)
library(ggplot2)

source("R/hole_model.R")  # the model: holes, shots, scoring

# Build the holes once when the app starts (drawing them takes a moment).
holes <- list(make_hole_pond(), make_hole_bunkers())
names(holes) <- vapply(holes, function(h) sprintf("%s (par %d, %d yds)", h$name, h$par, h$yards), "")

club_colours <- c(Driver = "#ffb300", `3 wood` = "#ffffff")

# Tree outlines and highlights, so the trees look round.
tree_polygons <- function(trees) {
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
map_layer <- function(g) {
  geom_tile(data = g, aes(x, y), fill = map_colour(g$strokes),
            width = 2, height = 2, alpha = 0.8)
}


# UI --------------------------------------------------------------------------
ui <- fluidPage(
  titlePanel("Golf hole simulator: Driver or 3 wood?"),

  sidebarLayout(
    sidebarPanel(
      width = 3,
      selectInput("hole", "Hole", choices = names(holes)),

      h4("Driver"),
      sliderInput("driver_dist", "Average distance (yards)", 220, 320, 285, step = 5),
      sliderInput("driver_sd", "Left/right scatter (yards)", 4, 30, 16),

      h4("3 wood"),
      sliderInput("wood_dist", "Average distance (yards)", 200, 290, 255, step = 5),
      sliderInput("wood_sd", "Left/right scatter (yards)", 4, 30, 11),

      sliderInput("aim", "Tee shot aim (yards: + left, - right)", -20, 20, 0),

      h4("Approach shots"),
      sliderInput("approach_scatter", "Approach scatter (% of shot length)",
                  2.5, 8, 4.5, step = 0.5),
      sliderInput("rough_mult", "Rough makes misses ___ times bigger", 1, 3, 1.6, step = 0.1),
      sliderInput("bunker_mult", "Fairway bunker makes misses ___ times bigger", 1, 3.5, 2, step = 0.1),

      hr(),
      numericInput("n_shots", "Balls per club", 1000, min = 100, max = 5000, step = 100),
      checkboxInput("show_paths", "Show shot paths", TRUE),
      checkboxInput("show_map", "Show expected-strokes map", FALSE),
      actionButton("rehit", "Hit new shots", class = "btn-primary")
    ),

    mainPanel(
      width = 9,
      plotOutput("hole_plot", height = "380px", click = "hole_click"),
      p(em("Click anywhere on the hole to see what a ball there is worth.",
           "Flags at 100 (red), 150 (white) and 200 (blue) yards from the green.")),
      uiOutput("click_info"),
      h4("Results"),
      uiOutput("verdict"),
      tableOutput("summary_table"),
      p(em("Each ball is played from the tee until it's on or near the green;",
           "the short game and putting use tour-average expected strokes.",
           "Approach scatter of 4.5% is calibrated to roughly match tour averages",
           "(rounded estimates, not official data)."))
    )
  )
)


# Server ----------------------------------------------------------------------
server <- function(input, output, session) {

  hole <- reactive(holes[[input$hole]])

  params <- reactive({
    p <- default_params
    p$approach_scatter <- input$approach_scatter / 100
    p$rough_mult  <- input$rough_mult
    p$bunker_mult <- input$bunker_mult
    p
  })

  # Re-simulate whenever an input changes or "Hit new shots" is clicked.
  shots <- reactive({
    input$rehit
    n <- max(100, min(5000, input$n_shots))
    h <- hole()
    p <- params()
    driver <- simulate_hole("Driver", input$driver_dist, 12, input$driver_sd, h,
                            n = n, aim = input$aim, p = p)
    wood   <- simulate_hole("3 wood", input$wood_dist, 10, input$wood_sd, h,
                            n = n, aim = input$aim, p = p)
    out <- rbind(driver, wood)
    attr(out, "paths") <- rbind(attr(driver, "paths"), attr(wood, "paths"))
    out
  })

  grid <- reactive(strokes_grid(hole()))
  trees_df <- reactive(tree_polygons(hole()$trees))

  # The hole picture.
  output$hole_plot <- renderPlot({
    h <- hole()
    s <- shots()
    b <- h$bounds

    p <- ggplot() +
      geom_blank(data = data.frame(x = b$x, y = b$y), aes(x, y)) +
      annotation_raster(h$raster, xmin = b$x[1], xmax = b$x[2],
                        ymin = b$y[1], ymax = b$y[2], interpolate = TRUE) +
      geom_polygon(data = trees_df(), aes(x, y, group = id, fill = part),
                   colour = NA, show.legend = FALSE) +
      scale_fill_manual(values = c(canopy = "#2c5a22", highlight = "#3f7a31"))

    if (input$show_map) {
      p <- p +
        map_layer(grid())
    }

    # Tee-shot landing spots (up to 300 per club, so the hole stays visible).
    landings <- do.call(rbind, lapply(split(s, s$club), function(d) head(d, 300)))
    p <- p + geom_point(data = landings, aes(tee_x, tee_y, colour = club),
                        size = 0.8, alpha = 0.5)

    if (input$show_paths) {
      # Approach shots only (from where the tee shot landed), 15 balls per club.
      paths <- attr(s, "paths")
      paths <- paths[paths$step >= 1 & paths$ball <= 15, ]
      p <- p + geom_path(data = paths,
                         aes(x, y, group = interaction(club, ball), colour = club),
                         linewidth = 0.4, alpha = 0.7)
    }

    p +
      scale_colour_manual(values = club_colours, name = NULL) +
      # Yardage markers.
      geom_point(data = h$markers, aes(x, y), fill = h$markers$colour,
                 shape = 21, size = 2.5, colour = "grey20") +
      # Tee.
      annotate("point", x = h$tee["x"], y = h$tee["y"], shape = 22, size = 3,
               fill = "white", colour = "black") +
      # Pin and flag.
      annotate("segment", x = h$pin["x"], xend = h$pin["x"],
               y = h$pin["y"], yend = h$pin["y"] + 11, linewidth = 0.7) +
      annotate("polygon",
               x = h$pin["x"] + c(0, 7, 0), y = h$pin["y"] + c(11, 9, 7),
               fill = "#e53935", colour = NA) +
      annotate("point", x = h$pin["x"], y = h$pin["y"], size = 1.2) +
      coord_fixed(xlim = b$x, ylim = b$y, expand = FALSE) +
      labs(x = "Yards from tee", y = "Yards left (+) / right (-)") +
      theme_minimal(base_size = 13) +
      theme(legend.position = "bottom") +
      guides(colour = guide_legend(override.aes = list(size = 4, alpha = 1, linewidth = 1)))
  })

  output$summary_table <- renderTable(summarise_shots(shots()), align = "l", digits = 0)

  # Plain-English verdict.
  output$verdict <- renderUI({
    s <- shots()
    d <- s[s$club == "Driver", ]
    w <- s[s$club == "3 wood", ]
    in_play <- function(x) mean(x$approach_yards[!(x$tee_lie %in% c("water", "OB"))])
    diff <- mean(w$score) - mean(d$score)
    se <- sqrt(var(d$score) / nrow(d) + var(w$score) / nrow(w))

    distances <- sprintf("Driver leaves about <b>%.0f yards</b> in; 3 wood leaves about <b>%.0f yards</b>.",
                         in_play(d), in_play(w))
    if (abs(diff) < 2 * se) {
      verdict <- sprintf("<b>Too close to call:</b> the difference (%.3f strokes) is within the simulation's random noise. Try more balls.", abs(diff))
    } else {
      better <- if (diff > 0) "Driver" else "3 wood"
      verdict <- sprintf("<b>%s is better here</b>, by %.2f strokes per hole (about %.0f strokes if you played this hole 100 times).",
                         better, abs(diff), abs(diff) * 100)
    }
    HTML(paste0("<p style='font-size:16px'>", distances, "<br>", verdict, "</p>"))
  })

  # Info about a clicked spot.
  output$click_info <- renderUI({
    click <- input$hole_click
    if (is.null(click)) return(NULL)
    h <- hole()
    lie <- classify_lie(click$x, click$y, h)
    finish <- strokes_to_finish(click$x, click$y, lie, h)
    yards <- yards_to_pin(click$x, click$y, h)
    HTML(sprintf(
      "<p>Clicked spot: <b>%s</b>, %.0f yards from the pin. Tour players average <b>%.2f</b> strokes to finish from here.</p>",
      lie, yards, finish))
  })
}

shinyApp(ui, server)
