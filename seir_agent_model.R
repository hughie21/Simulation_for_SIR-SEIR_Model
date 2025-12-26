library(ggplot2)
library(reshape2)
library(gganimate)
library(dplyr)
library(tidyr)

# SEIR model simulation functions
# S: Number of susceptible individuals
# E: Number of exposed individuals
# I: Number of infected individuals
# R: Number of recovered individuals
# alpha: Transmission rate
# beta: Recovery rate
# sigma: Rate of progression from exposed to infected

#' @title Initial Values for SEIR Model
#' @description This function sets the initial values for the SEIR model.
#' @param pop_size Total population
#' @param init_infected Initial number of infected individuals
#' @param area_size Initial area size for agent placement
#' @export 
init_agents <- function(pop_size, init_infected, area_size) {
    agents <- data.frame(
        id = 1:pop_size,
        status = rep("S", pop_size),  # initialize all agents to susceptible
        x = runif(pop_size, 0, area_size),  # randomized the initial positions
        y = runif(pop_size, 0, area_size)
    )
    init_inf_ids <- sample(agents$id, init_infected)

    agents$status[agents$id %in% init_inf_ids] <- "I"

    return(agents)
}

#' @title Random Walk Movement
#' @description This function updates the positions of agents using a random walk.
#' @param agents Data frame of agents with x and y positions
#' @param area_size Size of the area (to limit positions)
#' @param step_size Maximum step size for movement
#' @return Updated data frame of agents with new positions
#' 
#' @export
random_walk <- function(agents, area_size, step_size, social_distancing = 1, p.social_distancing = 0) {
    agents$x <- agents$x + rnorm(nrow(agents), 0, step_size)
    agents$y <- agents$y + rnorm(nrow(agents), 0, step_size)
    
    # limit the position at 0 ~ area_size
    agents$x <- pmax(pmin(agents$x, area_size), 0)
    agents$y <- pmax(pmin(agents$y, area_size), 0)

    return(agents)
}

#' @title Contact Exposure
#' @description This function updates the status of susceptible agents based on proximity to infected agents.
#' @param agents Data frame of agents with status and positions
#' @param contact_radius Distance threshold for exposure
#' @param alpha Transmission rate
#' @return Updated data frame of agents with new statuses
#' @export
contact_exposure <- function(agents, contact_radius, alpha) {
    s_agents <- agents[agents$status == "S", ]
    i_agents <- agents[agents$status == "I", ]

    if (nrow(s_agents) == 0 || nrow(i_agents) == 0) {
        return(agents)
    }

    for (s_id in s_agents$id) {
        s_x = agents$x[agents$id == s_id]
        s_y = agents$y[agents$id == s_id]

        distances <- sqrt((i_agents$x - s_x)^2 + (i_agents$y - s_y)^2)

        if (any(distances <= contact_radius)) {
            if (runif(1) <= alpha) {
                agents$status[agents$id == s_id] <- "E"
            }
        }
    }

    return(agents)
}

#' @title Status Transition
#' @description This function updates the status of exposed and infected agents based on transition probabilities.
#' @param agents Data frame of agents with status
#' @param sigma Rate of progression from exposed to infected
#' @param beta Recovery rate
#' @return Updated data frame of agents with new statuses
#' @export
status_transition <- function(agents, sigma, beta) {
    e_ids <- agents$id[agents$status == "E"]

    for (e_id in e_ids) {
        if (runif(1) <= sigma) {
        agents$status[agents$id == e_id] <- "I"
        }
    }

    i_ids <- agents$id[agents$status == "I"]
    for (i_id in i_ids) {
        if (runif(1) <= beta) {
        agents$status[agents$id == i_id] <- "R"
        }
    }

    return(agents)
}

#' @title Simulate Agent-based SEIR Model
#' @description This function simulates the SEIR model using an agent-based approach over the specified time period.
#' @param pop_size Total population
#' @param init_infected Initial number of infected individuals
#' @param area_size Size of the area for agent placement
#' @param step_size Maximum step size for movement
#' @param contact_radius Distance threshold for exposure
#' @param alpha Transmission rate
#' @param sigma Rate of progression from exposed to infected
#' @param beta Recovery rate
#' @param days Number of days to simulate
#' @return A list containing simulation data and key metrics
#' @export
simulate_seir_agents <- function(
    pop_size,
    init_infected,
    area_size,
    step_size,
    contact_radius,
    alpha,
    sigma,
    beta,
    days,
    social_distancing = 1,
    p.social_distancing = 0
) {
    set.seed(123)

    agents <- init_agents(pop_size, init_infected, area_size)

    agent_time_series <- list()
    agent_time_series[[1]] <- agents %>% mutate(time = 0)

    results <- data.frame(
        time = 0:days,
        S = NA, E = NA, I = NA, R = NA
    )

    results[1, c("S", "E", "I", "R")] <- table(factor(agents$status, levels = c("S", "E", "I", "R")))

    for (t in 1:days) {
        agents <- random_walk(agents, area_size, step_size, social_distancing, p.social_distancing)

        agents <- contact_exposure(agents, contact_radius, alpha)

        agents <- status_transition(agents, sigma, beta)

        agent_time_series[[t+1]] <- agents %>% mutate(time = t)
        
        status_counts <- table(factor(agents$status, levels = c("S", "E", "I", "R")))
        results[t+1, c("S", "E", "I", "R")] <- status_counts   
    }

    agent_all_time <- bind_rows(agent_time_series)
    peak_infected <- max(results$I)
    final_removed <- results$R[days+1]

    return(list(
        sim_data = results,
        peak_infected = peak_infected,
        final_removed = final_removed,
        final_agents = agents,
        agent_all_time = agent_all_time
    ))
}

sim_result <- simulate_seir_agents(
  pop_size = 1000,
  init_infected = 10,
  area_size = 100,
  step_size = 1,
  contact_radius = 4,
  alpha = 0.5,
  sigma = 0.2,
  beta = 1/7,
  days = 360,
  center = TRUE,
  p.walkCenter = 0.3
)

head(sim_result$sim_data, 10)

cat("Peak infeated: ", sim_result$peak_infected, "\n")
cat("Final cured: ", sim_result$final_removed, "\n")

plot_data <-sim_result$agent_all_time %>% filter(time <= 100)

p <- ggplot(plot_data, aes(x = x, y = y, color = status)) +
    # 散点：大小适中，轻微透明（避免点重叠）
  geom_point(size = 1.5, alpha = 0.8) +
  # 颜色设置（S:蓝, E:橙, I:红, R:绿）
  scale_color_manual(
    values = c("S" = "#1f77b4", "E" = "#ff7f0e", "I" = "#d62728", "R" = "#2ca02c"),
    labels = c("易感者", "暴露者", "感染者", "治愈者")
  ) +
  # 坐标轴限制（与模拟区域一致）
  xlim(0, 100) +
  ylim(0, 100) +
  # 标题和标签（中文适配）
  labs(
    x = "X坐标", y = "Y坐标",
    color = "个体状态",
    title = "SEIR模型个体随机游走动态模拟",
    subtitle = "时间步: {frame_time} 天" # 动画帧标题（显示当前时间）
  ) +
  # 主题优化
  theme_minimal() +
  theme(
    plot.title = element_text(size = 16, hjust = 0.5),
    plot.subtitle = element_text(size = 14, hjust = 0.5),
    legend.position = "bottom"
  ) +
  # 动画设置（核心）
  transition_time(time) + # 按time列切换帧
  ease_aes("linear")     # 过渡效果（线性）

animate(
  p,
  nframes = 100,        # 帧数（与天数一致）
  fps = 10,             # 每秒帧数（越大越快）
  width = 800,          # 宽度
  height = 600,         # 高度
  renderer = gifski_renderer() # 输出GIF格式
)

anim_save("seir_agent_animation_2.gif", animation = last_animation())