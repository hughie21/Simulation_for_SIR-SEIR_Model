library(shiny)
library(bslib)
library(ggplot2)
library(gganimate)
library(gifski)
library(tidyr)
library(dplyr)

# include SIR model functions
source("sir_model.R")

# include SEIR model functions
source("seir_model.R")
source("seir_agent_model.R")
source("seir_agent_muti_model.R")

clear_video_folder <- function() {
  video_files <- list.files("www", pattern = "\\.mp4$", full.names = TRUE)
  if (length(video_files) > 0) {
    file.remove(video_files)
  }
}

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

agent_seir_ui_s <- fluidPage(
  titlePanel("Agent-based SEIR Model Simulation (Single Block)"),
  sidebarLayout(
    sidebarPanel(
        numericInput("agent_seir_s_pop_size", "Total Population:", value = 200, min = 1),
        numericInput("agent_seir_s_init_infected", "Initial Infected Individuals:", value = 5, min = 1),
        numericInput("agent_seir_s_contact_radius", "Contact Radius for Exposure:", value = 2, min = 0.1),
        numericInput("agent_seir_s_alpha", "Transmission Rate (alpha):", value = 0.3, min = 0, max = 1),
        numericInput("agent_seir_s_sigma", "Progression Rate (sigma):", value = 0.2, min = 0, max = 1),
        numericInput("agent_seir_s_beta", "Recovery Rate (beta):", value = 0.1, min = 0, max = 1),
        numericInput("agent_seir_s_days", "Number of Days to Simulate:", value = 100, min = 1),
        numericInput("agent_seir_s_concentration", "Concentration Factor:", value = 2, min = 2, max = 10),
        sliderInput("agent_seir_s_p_concentration", "Proportion Practicing Concentration:", min = 0, max = 1, value = 0, step = 0.05),
        input_switch("agent_seir_s_isolate", "Isolate Infected Agents", value = FALSE), 
        sliderInput("agent_seir_s_isolate_rate", "Isolation Rate of Infected Agents:", min = 0, max = 1, value = 0.0, step = 0.05),
        input_task_button("agent_seir_s_simulate", "Simulate Agent-based SEIR Model")
    ),
    mainPanel(
      fluidRow(
        column(12, uiOutput("agent_seir_s_plot_scatter"))
      ),
      fluidRow(
        column(12, uiOutput("agent_seir_s_plot_line"))
      ),
      fluidRow(
        column(12, tableOutput("agent_seir_s_table")
        )
      )
    )
  )
)

agent_seir_ui_m <- fluidPage(
  titlePanel("Agent-based SEIR Model Simulation (Mutiple Block)"),
  sidebarLayout(
    sidebarPanel(
        numericInput("agent_seir_m_pop_size", "Total Population:", value = 200, min = 1),
        numericInput("agent_seir_m_row", "Number of Rows:", value = 3, min = 1),
        numericInput("agent_seir_m_col", "Number of Columns:", value = 3, min = 1),
        numericInput("agent_seir_m_init_infected", "Initial Infected Individuals:", value = 5, min = 1),
        numericInput("agent_seir_m_contact_radius", "Contact Radius for Exposure:", value = 2, min = 0.1),
        numericInput("agent_seir_m_alpha", "Transmission Rate (alpha):", value = 0.3, min = 0, max = 1),
        numericInput("agent_seir_m_sigma", "Progression Rate (sigma):", value = 0.2, min = 0, max = 1),
        numericInput("agent_seir_m_beta", "Recovery Rate (beta):", value = 0.1, min = 0, max = 1),
        numericInput("agent_seir_m_days", "Number of Days to Simulate:", value = 100, min = 1),
        sliderInput("agent_seir_m_travller_rate", "Travel rate:", min = 0, max = 1, value = 0.0, step = 0.1),
        input_switch("agent_seir_m_isolate", "Isolate Infected Agents", value = FALSE), 
        sliderInput("agent_seir_m_isolate_rate", "Isolation Rate of Infected Agents:", min = 0, max = 1, value = 0.0, step = 0.05),
        input_task_button("agent_seir_m_simulate", "Simulate Agent-based SEIR Model")
    ),
    mainPanel(
      fluidRow(
        column(12, uiOutput("agent_seir_m_plot_scatter"))
      ),
      fluidRow(
        column(12, uiOutput("agent_seir_m_plot_line"))
      ),
      fluidRow(
        column(12, tableOutput("agent_seir_m_table")
        )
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
    nav_panel("Agent-based SEIR Model (Single Block)", agent_seir_ui_s),
    nav_panel("Agent-based SEIR Model (Multi Block)", agent_seir_ui_m)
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
  stamp <- format(Sys.time(), "%Y%m%d%H%M%S")
  v.name <- paste0("sir_plot_", stamp, ".mp4")
  video_path <- file.path("www", v.name)
  anim_save(video_path, animation = anim)
  
  return(list(
      video_src = v.name, 
      R0 = sir_result$R0, 
      peak_infected = sir_result$peak_infected, 
      final_removed = sir_result$final_removed,
      duration = sir_result$duration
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
  stamp <- format(Sys.time(), "%Y%m%d%H%M%S")
  v.name <- paste0("seir_plot_", stamp, ".mp4")
  video_path <- file.path("www", v.name)
  anim_save(video_path, animation = anim)
  
  return(list(
      video_src = v.name, 
      R0 = seir_result$R0, 
      peak_infected = seir_result$peak_infected, 
      final_removed = seir_result$final_removed,
      duration = seir_result$duration
  ))
})

seir_agent_s_task <- ExtendedTask$new(function(
  pop_size, 
  init_infected, 
  contact_radius, 
  alpha, sigma, beta, 
  days, 
  concentration, 
  p.concentration, 
  isolate, 
  isolate_rate
) {
  sim_result <- simulate_seir_agents(
    pop_size = pop_size,
    init_infected = init_infected,
    area_size = 100,
    step_size = 1,
    contact_radius = contact_radius,
    alpha = alpha,
    sigma = sigma,
    beta = beta,
    days = days,
    concentration = concentration,
    p.concentration = p.concentration,
    isolate = isolate,
    isolate_rate = isolate_rate
  )

  plot_data <- sim_result$agent_all_time

  border_x <- ifelse(isolate, 105, 100)
  border_y <- ifelse(isolate, 105, 100)

  if (isolate) {
    plot_data <- plot_data %>%
        mutate(
            status = ifelse(
                status == "I" & (x > 100 | y > 100),
                "Isolated",
                status
            )
        )
    p1 = ggplot(plot_data, aes(x = x, y = y, color = status)) +
    geom_point(size = 1.5, alpha = 0.8) +
    scale_color_manual(
      values = c("S" = "#27e236", "E" = "#ff7f0e", "I" = "#d62728", "R" = "#818181")
    ) +
    xlim(0, border_x) +
    ylim(0, border_y) +
    annotate(
      "rect",
      xmin = 101, xmax = border_x, ymin = 101, ymax = border_y,
      fill = "#ffffff", alpha = 0.3, color = "darkgrey", linewidth = 1
    ) +
    annotate(
      "text",
      x = 102, y = border_y - 2,
      label = "Isolation Area",
      hjust = 0, vjust = 1,
      color = "darkgrey",
      size = 5
    )+
    labs(
      x = "X Coordinate", y = "Y Coordinate",
      color = "Agent Status",
      title = "SEIR Agent-based Random Walk Simulation",
      subtitle = "Time Step: {ceiling(frame_time)} Days"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(size = 16, hjust = 0.5),
      plot.subtitle = element_text(size = 14, hjust = 0.5),
      legend.position = "bottom",
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank(),
    ) +
    transition_time(time) +
    ease_aes("linear")
  } else {
    p1 = ggplot(plot_data, aes(x = x, y = y, color = status)) +
    geom_point(size = 1.5, alpha = 0.8) +
    scale_color_manual(
      values = c("S" = "#27e236", "E" = "#ff7f0e", "I" = "#d62728", "R" = "#818181")
    ) +
    xlim(0, border_x) +
    ylim(0, border_y) +
    labs(
      x = "X Coordinate", y = "Y Coordinate",
      color = "Agent Status",
      title = "SEIR Agent-based Random Walk Simulation",
      subtitle = "Time Step: {ceiling(frame_time)} Days"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(size = 16, hjust = 0.5),
      plot.subtitle = element_text(size = 14, hjust = 0.5),
      legend.position = "bottom",
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank(),
    ) +
    transition_time(time) +
    ease_aes("linear")
  }

  anim1 <- animate(
    p1,
    fps = 10,
    width = 800,
    height = 600,
    renderer = av_renderer()
  )

  line_data <- sim_result$sim_data |>
    tidyr::pivot_longer(cols = c(S, E, I, R), names_to = "status", values_to = "count")

  p2 <- ggplot(line_data, aes(x = time, y = count, color = status)) +
    geom_line(linewidth = 1.2) +
    labs(
      x = "Time (days)", y = "Population",
      color = "Agent Status",
      title = "SEIR Agent-based Population Dynamics Over Time"
    ) +
    theme_minimal() +
    transition_reveal(time)

  anim2 <- animate(
    p2,
    fps = 20,
    width = 800,
    height = 500,
    renderer = av_renderer()
  )
  stamp <- format(Sys.time(), "%Y%m%d%H%M%S")

  dir.create("www", showWarnings = FALSE)
  v1.name <- paste0("seir_agent_s_plot_scatter_", stamp, ".mp4")
  video_path1 <- file.path("www", v1.name)
  anim_save(video_path1, animation = anim1)

  v2.name <- paste0("seir_agent_s_plot_line_", stamp, ".mp4")
  video_path2 <- file.path("www", v2.name)
  anim_save(video_path2, animation = anim2)

  return(list(
      video_1_src = v1.name,
      video_2_src = v2.name,
      R0 = sim_result$R0,
      peak_infected = sim_result$peak_infected,
      final_removed = sim_result$final_removed,
      duration = sim_result$duration
  ))
})

seir_agent_m_task <- ExtendedTask$new(function(
  pop_size, 
  block_row,
  block_col,
  init_infected, 
  contact_radius, 
  alpha, sigma, beta, 
  days, 
  p.traveller, 
  isolate, 
  isolate_rate
) {
  sim_result <- simulate_seir_agents_m(
    pop_size = pop_size,
    init_infected = init_infected,
    block_row = block_row,
    block_col = block_col,
    contact_radius = contact_radius,
    alpha = alpha,
    sigma = sigma,
    beta = beta,
    days = days,
    p_travel = p.traveller,
    isolate = isolate,
    isolate_rate = isolate_rate
  )

  blocks_df <- build_blocks_df(sim_result$playground)
  plot_data <- sim_result$agent_all_time

  border_x <- max(sim_result$playground$x$max)
  border_y <- max(sim_result$playground$y$max)

  border_x = ifelse(isolate, border_x + 5, border_x)
  border_y = ifelse(isolate, border_y + 5, border_y)

  if (isolate) {
    plot_data <- plot_data %>%
        mutate(
            status = ifelse(
                status == "I" & (x > (border_x - 5) | y > (border_y -5)),
                "Isolated",
                status
            )
        )
    p_scatter <- ggplot(plot_data, aes(x = x, y = y, color = status)) +
      geom_rect(
        data = blocks_df,
        aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
        inherit.aes = FALSE,
        fill = NA, color = "#cccccc", size = 0.4
      ) +
      
      geom_point(size = 1.5, alpha = 0.8) +
      scale_color_manual(values = c("S"="#27e236","E"="#ff7f0e","I"="#d62728","R"="#818181")) +
      xlim(0, border_x) + ylim(0, border_y) +
      labs(x="X Coordinate", y="Y Coordinate", color="Agent Status",
          title="SEIR Agent-based Random Walk (Multi-block)",
          subtitle="Day: {closest_state}") +
      annotate(
        "rect",
        xmin = border_x - 4, xmax = border_x, ymin = border_y - 4, ymax = border_y,
        fill = "#ffffff", alpha = 0.3, color = "darkgrey", linewidth = 1
      ) +
      theme_minimal() +
      theme(plot.title=element_text(size=16,hjust=0.5),
            plot.subtitle=element_text(size=14,hjust=0.5),
            legend.position="bottom",
            panel.grid.major=element_blank(),
            panel.grid.minor=element_blank()) +
      transition_states(time, transition_length = 0, state_length = 2, wrap = FALSE) +
      ease_aes("linear")
  } else {
    p_scatter <- ggplot(plot_data, aes(x = x, y = y, color = status)) +
    geom_rect(
      data = blocks_df,
      aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
      inherit.aes = FALSE,
      fill = NA, color = "#cccccc", size = 0.4
    ) +
    geom_point(size = 1.5, alpha = 0.8) +
    scale_color_manual(values = c("S"="#27e236","E"="#ff7f0e","I"="#d62728","R"="#818181")) +
    xlim(0, border_x) + ylim(0, border_y) +
    labs(x="X Coordinate", y="Y Coordinate", color="Agent Status",
        title="SEIR Agent-based Random Walk (Multi-block)",
        subtitle="Day: {closest_state}") +
    theme_minimal() +
    theme(plot.title=element_text(size=16,hjust=0.5),
          plot.subtitle=element_text(size=14,hjust=0.5),
          legend.position="bottom",
          panel.grid.major=element_blank(),
          panel.grid.minor=element_blank()) +
    transition_states(time, transition_length = 0, state_length = 2, wrap = FALSE) +
    ease_aes("linear")
  }

  anim1 <- animate(
    p_scatter,
    fps = 10,
    width = 800,
    height = 600,
    renderer = av_renderer()
  )

  line_data <- sim_result$sim_data |>
    tidyr::pivot_longer(cols = c(S, E, I, R), names_to = "status", values_to = "count")

  p_line <- ggplot(line_data, aes(x = time, y = count, color = status)) +
    geom_line(linewidth = 1.2) +
    labs(
      x = "Time (days)", y = "Population",
      color = "Agent Status",
      title = "SEIR Agent-based Population Dynamics Over Time"
    ) +
    theme_minimal() +
    transition_reveal(time)


  anim2 <- animate(
    p_line,
    fps = 20,
    width = 800,
    height = 500,
    renderer = av_renderer()
  )

  stamp <- format(Sys.time(), "%Y%m%d%H%M%S")

  dir.create("www", showWarnings = FALSE)
  v1.name <- paste0("seir_agent_s_plot_scatter_", stamp, ".mp4")
  video_path1 <- file.path("www", v1.name)
  anim_save(video_path1, animation = anim1)

  v2.name <- paste0("seir_agent_s_plot_line_", stamp, ".mp4")
  video_path2 <- file.path("www", v2.name)
  anim_save(video_path2, animation = anim2)

  return(list(
      video_1_src = v1.name,
      video_2_src = v2.name,
      R0 = sim_result$R0,
      peak_infected = sim_result$peak_infected,
      final_removed = sim_result$final_removed,
      duration = sim_result$duration
  ))
})

# --- Server ---
server <- function(input, output) {
  observeEvent(input$seir_simulate, {
    clear_video_folder()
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
    clear_video_folder()
    sir_task$invoke(
      input$sir_num,
      input$sir_num_infected,
      input$sir_num_recovered,
      input$sir_days,
      input$sir_alpha,
      input$sir_beta
    )
  })

  observeEvent(input$agent_seir_s_simulate, {
    clear_video_folder()
    seir_agent_s_task$invoke(
      input$agent_seir_s_pop_size,
      input$agent_seir_s_init_infected,
      input$agent_seir_s_contact_radius,
      input$agent_seir_s_alpha,
      input$agent_seir_s_sigma,
      input$agent_seir_s_beta,
      input$agent_seir_s_days,
      input$agent_seir_s_concentration,
      input$agent_seir_s_p_concentration,
      input$agent_seir_s_isolate,
      input$agent_seir_s_isolate_rate
    )
  })

  observeEvent(input$agent_seir_m_simulate, {
    clear_video_folder()
    seir_agent_m_task$invoke(
      input$agent_seir_m_pop_size,
      input$agent_seir_m_row,
      input$agent_seir_m_col,
      input$agent_seir_m_init_infected,
      input$agent_seir_m_contact_radius,
      input$agent_seir_m_alpha,
      input$agent_seir_m_sigma,
      input$agent_seir_m_beta,
      input$agent_seir_m_days,
      input$agent_seir_m_travller_rate,
      input$agent_seir_m_isolate,
      input$agent_seir_m_isolate_rate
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

  seir_agent_s_res <- reactive({
    req(seir_agent_s_task$result())
    seir_agent_s_task$result()
  })

  seir_agent_m_res <- reactive({
    req(seir_agent_m_task$result())
    seir_agent_m_task$result()
  })

  output$sir_plot <- renderUI({
    tags$video(
      controls = NA, autoplay = NA, loop = NA, style = "width:100%;height:auto;",
      tags$source(src = sir_res()$video_src, type = "video/mp4")
    )
  })

  output$sir_table <- renderTable({
      data.frame(
      Metric = c("Basic Reproduction Number (R0)", "Peak Infected", "Final Removed", "Epidemic Duration (days)"),
      Value = c(sir_res()$R0, sir_res()$peak_infected, sir_res()$final_removed, sir_res()$duration)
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
      Metric = c("Basic Reproduction Number (R0)", "Peak Infected", "Final Removed", "Epidemic Duration (days)"),
      Value = c(seir_res()$R0, seir_res()$peak_infected, seir_res()$final_removed, seir_res()$duration)
      )
  })

  output$agent_seir_s_plot_scatter  <- renderUI({
    tags$video(
      controls = NA, autoplay = NA, loop = NA, style = "width:100%;height:auto;",
      tags$source(src = seir_agent_s_res()$video_1_src, type = "video/mp4")
    )
  })

  output$agent_seir_s_plot_line <- renderUI({
    tags$video(
      controls = NA, autoplay = NA, loop = NA, style = "width:100%;height:auto;",
      tags$source(src = seir_agent_s_res()$video_2_src, type = "video/mp4")
    )
  })

  output$agent_seir_s_table <- renderTable({
      data.frame(
      Metric = c("Basic Reproduction Number (R0)", "Peak Infected", "Final Removed", "Epidemic Duration (days)"),
      Value = c(seir_agent_s_res()$R0, seir_agent_s_res()$peak_infected, seir_agent_s_res()$final_removed, seir_agent_s_res()$duration)
      )
  })

  output$agent_seir_m_plot_scatter  <- renderUI({
    tags$video(
      controls = NA, autoplay = NA, loop = NA, style = "width:100%;height:auto;",
      tags$source(src = seir_agent_m_res()$video_1_src, type = "video/mp4")
    )
  })

  output$agent_seir_m_plot_line <- renderUI({
    tags$video(
      controls = NA, autoplay = NA, loop = NA, style = "width:100%;height:auto;",
      tags$source(src = seir_agent_m_res()$video_2_src, type = "video/mp4")
    )
  })

  output$agent_seir_m_table <- renderTable({
      data.frame(
      Metric = c("Basic Reproduction Number (R0)", "Peak Infected", "Final Removed", "Epidemic Duration (days)"),
      Value = c(seir_agent_m_res()$R0, seir_agent_m_res()$peak_infected, seir_agent_m_res()$final_removed, seir_agent_m_res()$duration)
      )
  })
}

# --- Run App ---
shinyApp(ui = ui, server = server)