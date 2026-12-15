# Old Faithful eruptions: a small Shiny app that goes with the chapter "Adding interactivity".
# Run it in RStudio: open this file and click "Run App", or run shiny::runApp("shiny/faithful-app").

library(shiny)
library(bslib)
library(dplyr)
library(ggplot2)

# User interface: a sidebar with the inputs, and the outputs in the main area.
ui <- page_sidebar(
  title = "Old Faithful geyser eruptions",
  sidebar = sidebar(
    selectInput("n_breaks",
                label = "Number of bins:",
                choices = seq(5, 50, 5),
                selected = 20),
    sliderInput("bw_adjust",
                label = "Bandwidth adjustment:",
                min = 0.1, max = 2, value = 0.6, step = 0.1),
    sliderInput("min_waiting",
                label = "Minimum waiting time (minutes):",
                min = 40, max = 90, value = 40, step = 5)
  ),
  textOutput("n_eruptions"),
  plotOutput("eruptions_plot")
)

# Server: computes the outputs from the inputs.
server <- function(input, output, session) {
  # A reactive expression: recalculated only when input$min_waiting changes,
  # and used by both outputs below.
  selected <- reactive({
    faithful |>
      filter(waiting >= input$min_waiting)
  })

  output$n_eruptions <- renderText({
    paste("Eruptions shown:", nrow(selected()))
  })

  output$eruptions_plot <- renderPlot({
    ggplot(data = selected(), mapping = aes(x = eruptions)) +
      geom_histogram(mapping = aes(y = after_stat(density)),
                     bins = as.numeric(input$n_breaks),   # selectInput() returns text
                     fill = "lightgreen", colour = "black") +
      geom_density(adjust = input$bw_adjust, colour = "darkblue", linewidth = 1.2) +
      labs(x = "Duration (minutes)", y = "Density") +
      theme_minimal()
  })
}

shinyApp(ui = ui, server = server)
