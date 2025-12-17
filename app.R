library(shiny)
library(bslib)
library(ggplot2)
library(gganimate)
library(gifski)
library(tidyr)

# include SIR model functions
source("sir_model.R")

# --- UI ---
sir_ui <- fluidPage(
  titlePanel("SIR Model Simulation"),
  sidebarLayout(
    sidebarPanel(
      numericInput("num", "Enter a Population:", value = 1000, min = 1),
      numericInput("num_infected", "Enter the number of Infected:", value = 1, min = 1),
      numericInput("num_recovered", "Enter the number of Recovered:", value = 0, min = 0),
      numericInput("days", "Enter number of days to simulate:", value = 160, min = 1),
      numericInput("alpha", "Enter the transmission rate (alpha):", value = 0, min = 0, max = 1),
      numericInput("beta", "Enter the recovery rate (beta):", value = 0, min = 0, max = 1),
      actionButton("simulate", "Simulate SIR Model")
    ),
    mainPanel(
      imageOutput("sir_plot")
    )
  )
)

ui <- fluidPage(
  titlePanel("Epidemics Problem Simulation"),
  navset_tab(
    nav_panel("SIR Model", sir_ui),
    nav_panel("SEIR Model", "Page B content"),
  ),
  id = "tab"
)

# --- Server ---
server <- function(input, output) {
  observeEvent(input$simulate, {
    initial_values <- initial(N = input$num, I0 = input$num_infected, R0 = input$num_recovered)
    times <- time_values(days = input$days)
    params <- parameters(alpha = input$alpha, beta = input$beta)
    sir_result <- simulate_sir(initial_values, times, params)

    df_long <- pivot_longer(sir_result, cols = c(S, I, R),
                            names_to = "compartment", values_to = "count")

    p <- ggplot(df_long, aes(x = time, y = count, color = compartment)) +
      geom_line(size = 1.2) +
      labs(x = "Time (days)", y = "Population", color = "Compartment") +
      theme_minimal() +
      transition_reveal(time)

    anim <- animate(p, fps = 20, width = 800, height = 500, renderer = gifski_renderer())
    gif_path <- tempfile(fileext = ".gif")
    anim_save(gif_path, animation = anim)

    output$sir_plot <- renderImage({
      list(src = gif_path, contentType = "image/gif")
    }, deleteFile = TRUE)
  })
}

# --- Run App ---
shinyApp(ui = ui, server = server)