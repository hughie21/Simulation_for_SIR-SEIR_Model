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
        input_task_button("simulate", "Simulate SIR Model")
    ),
    mainPanel(
              fluidRow(
        column(12, imageOutput("sir_plot", height = "500px"))
      ),
      fluidRow(
        column(12, tableOutput("sir_table"))
      )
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
  sir_task <- ExtendedTask$new(function(num, num_infected, num_recovered, days, alpha, beta) {
    initial_values <- initial(N = num, I0 = num_infected, R0 = num_recovered)
    times <- time_values(days = days)
    params <- parameters(alpha = alpha, beta = beta)
    sir_result <- simulate_sir(initial_values, times, params)

    df_long <- pivot_longer(sir_result$sim_data, cols = c(S, I, R),
                            names_to = "compartment", values_to = "count")

    p <- ggplot(df_long, aes(x = time, y = count, color = compartment)) +
      geom_line(size = 1.2) +
      labs(x = "Time (days)", y = "Population", color = "Compartment") +
      theme_minimal() +
      transition_reveal(time)

    anim <- animate(p, fps = 20, width = 800, height = 500, renderer = gifski_renderer())
    gif_path <- tempfile(fileext = ".gif")
    anim_save(gif_path, animation = anim)
    
    return(list(
        gif_path = gif_path, 
        R0 = sir_result$R0, 
        peak_infected = sir_result$peak_infected, 
        final_removed = sir_result$final_removed
    ))
  })
  
  observeEvent(input$simulate, {
    sir_task$invoke(
      input$num,
      input$num_infected,
      input$num_recovered,
      input$days,
      input$alpha,
      input$beta
    )
  })
  
  res <- reactive({
    req(sir_task$result())
    sir_task$result()
  })
  output$sir_plot <- renderImage({
    list(src = res()$gif_path, contentType = "image/gif")
  }, deleteFile = TRUE)

    output$sir_table <- renderTable({
        data.frame(
        Metric = c("Basic Reproduction Number (R0)", "Peak Infected", "Final Removed"),
        Value = c(round(res()$R0, 2), res()$peak_infected, res()$final_removed)
        )
    })
}

# --- Run App ---
shinyApp(ui = ui, server = server)