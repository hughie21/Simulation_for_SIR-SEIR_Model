library(shiny)
library(bslib)
library(ggplot2)
library(gganimate)
library(gifski)
library(tidyr)

# include SIR model functions
source("sir_model.R")

# include SEIR model functions
source("seir_model.R")
source("seir_agent_model.R")

# --- UI ---
sir_ui <- fluidPage(
  titlePanel("SIR Model Simulation"),
  sidebarLayout(
    sidebarPanel(
        numericInput("sir_num", "Enter a Population:", value = 1000, min = 1),
        numericInput("sir_num_infected", "Enter the number of Infected:", value = 1, min = 1),
        numericInput("sir_num_recovered", "Enter the number of Recovered:", value = 0, min = 0),
        numericInput("sir_days", "Enter number of days to simulate:", value = 160, min = 1),
        numericInput("sir_alpha", "Enter the transmission rate (alpha):", value = 0, min = 0, max = 1),
        numericInput("sir_beta", "Enter the recovery rate (beta):", value = 0, min = 0, max = 1),
        input_task_button("sir_simulate", "Simulate SIR Model")
    ),
    mainPanel(
      fluidRow(
        column(12, uiOutput("sir_plot"))
      ),
      fluidRow(
        column(12, tableOutput("sir_table"))
      )
    )
  )
)

seir_ui <- fluidPage(
  titlePanel("SEIR Model Simulation"),
  sidebarLayout(
    sidebarPanel(
        numericInput("seir_num", "Enter a Population:", value = 1000, min = 1),
        numericInput("seir_num_infected", "Enter the number of Infected:", value = 1, min = 1),
        numericInput("seir_num_recovered", "Enter the number of Recovered:", value = 0, min = 0),
        numericInput("seir_days", "Enter number of days to simulate:", value = 160, min = 1),
        numericInput("seir_alpha", "Enter the transmission rate (alpha):", value = 0, min = 0, max = 1),
        numericInput("seir_beta", "Enter the recovery rate (beta):", value = 0, min = 0, max = 1),
        numericInput("seir_sigma", "Enter the progression rate (sigma):", value = 0, min = 0, max = 1),
        input_task_button("seir_simulate", "Simulate SEIR Model")
    ),
    mainPanel(
      fluidRow(
        column(12, uiOutput("seir_plot"))
      ),
      fluidRow(
        column(12, tableOutput("seir_table"))
      )
    )
  )
)

ui <- fluidPage(
  tags$script(src = "js/gif.js"),
  titlePanel("Epidemics Problem Simulation"),
  navset_tab(
    nav_panel("SIR Model", sir_ui),
    nav_panel("SEIR Model", seir_ui),
    nav_panel("Agent-based SEIR Model", "")
  ),
  id = "tab"
)

#--- Task ---
sir_task <- ExtendedTask$new(function(num, num_infected, num_recovered, days, alpha, beta) {
  initial_values <- initial_sir(N = num, I0 = num_infected, R0 = num_recovered)
  times <- time_values(days = days)
  params <- parameters_sir(alpha = alpha, beta = beta)
  sir_result <- simulate_sir(initial_values, times, params)

  df_long <- pivot_longer(sir_result$sim_data, cols = c(S, I, R),
                          names_to = "compartment", values_to = "count")

  p <- ggplot(df_long, aes(x = time, y = count, color = compartment)) +
    geom_line(size = 1.2) +
    labs(x = "Time (days)", y = "Population", color = "Compartment") +
    theme_minimal() +
    transition_reveal(time)

  anim <- animate(p, fps = 20, width = 800, height = 500, renderer = av_renderer())
  dir.create("www", showWarnings = FALSE)
  video_path <- file.path("www", "sir_plot.mp4")
  anim_save(video_path, animation = anim)
  
  return(list(
      video_src = "sir_plot.mp4", 
      R0 = sir_result$R0, 
      peak_infected = sir_result$peak_infected, 
      final_removed = sir_result$final_removed
  ))
})

seir_task <- ExtendedTask$new(function(num, num_infected, num_recovered, days, alpha, beta, sigma) {
  initial_values <- initial_seir(N = num, E0 = 0, I0 = num_infected, R0 = num_recovered)
  times <- time_values(days = days)
  params <- parameters_seir(alpha = alpha, beta = beta, sigma = sigma)
  seir_result <- simulate_seir(initial_values, times, params)

  df_long <- pivot_longer(seir_result$sim_data, cols = c(S, E, I, R),
                          names_to = "compartment", values_to = "count")

  p <- ggplot(df_long, aes(x = time, y = count, color = compartment)) +
    geom_line(size = 1.2) +
    labs(x = "Time (days)", y = "Population", color = "Compartment") +
    theme_minimal() +
    transition_reveal(time)

  anim <- animate(p, fps = 20, width = 800, height = 500, renderer = av_renderer())
  dir.create("www", showWarnings = FALSE)
  video_path <- file.path("www", "seir_plot.mp4")
  anim_save(video_path, animation = anim)
  
  return(list(
      video_src = "seir_plot.mp4", 
      R0 = seir_result$R0, 
      peak_infected = seir_result$peak_infected, 
      final_removed = seir_result$final_removed
  ))
})

# --- Server ---
server <- function(input, output) {
  observeEvent(input$seir_simulate, {
    seir_task$invoke(
      input$seir_num,
      input$seir_num_infected,
      input$seir_num_recovered,
      input$seir_days,
      input$seir_alpha,
      input$seir_beta,
      input$seir_sigma
    )
  })
  
  observeEvent(input$sir_simulate, {
    sir_task$invoke(
      input$sir_num,
      input$sir_num_infected,
      input$sir_num_recovered,
      input$sir_days,
      input$sir_alpha,
      input$sir_beta
    )
  })
  
  sir_res <- reactive({
    req(sir_task$result())
    sir_task$result()
  })

  seir_res <- reactive({
    req(seir_task$result())
    seir_task$result()
  })

  output$sir_plot <- renderUI({
    tags$video(
      controls = NA, autoplay = NA, loop = NA, style = "width:100%;height:auto;",
      tags$source(src = sir_res()$video_src, type = "video/mp4")
    )
  })

  output$sir_table <- renderTable({
      data.frame(
      Metric = c("Basic Reproduction Number (R0)", "Peak Infected", "Final Removed"),
      Value = c(sir_res()$R0, sir_res()$peak_infected, sir_res()$final_removed)
      )
  })

  output$seir_plot <- renderUI({
    tags$video(
      controls = NA, autoplay = NA, loop = NA, style = "width:100%;height:auto;",
      tags$source(src = seir_res()$video_src, type = "video/mp4")
    )
  })

  output$seir_table <- renderTable({
      data.frame(
      Metric = c("Basic Reproduction Number (R0)", "Peak Infected", "Final Removed"),
      Value = c(seir_res()$R0, seir_res()$peak_infected, seir_res()$final_removed)
      )
  })
}

# --- Run App ---
shinyApp(ui = ui, server = server)