# General Method for SEIR Model

library(dplyr)
library(tidyr)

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
        s_idx <- which(agents$id == s_id)
        s_x = agents$x[agents$id == s_id]
        s_y = agents$y[agents$id == s_id]

        distances <- sqrt((i_agents$x - s_x)^2 + (i_agents$y - s_y)^2)
        close_inf <- i_agents[distances <= contact_radius, ]

        if (nrow(close_inf) > 0) {
            if (runif(1) <= alpha) {
                agents$status[s_idx] <- "E"
                infector_id <- sample(close_inf$id, 1)
                agents$infected_by[s_idx] <- infector_id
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

#' @title Isolate Infected Agents
#' @description This function isolates a proportion of infected agents by moving them out of the main area.
#' @param agents Data frame of agents with status and positions
#' @param isolate_rate Proportion of infected agents to isolate
#' @param area_size Size of the area (to move isolated agents outside)
#' @return Updated data frame of agents with isolated infected agents
#' @export
isolate_agents <- function(agents, isolate_rate, area_size) {
    infected_ids <- agents %>%
        dplyr::filter(status == "I") %>%
        dplyr::pull(id)
    n_isolate <- round(length(infected_ids) * isolate_rate)
    if (n_isolate > 0) {
        isolate_ids <- sample(infected_ids, n_isolate)
        agents$x[agents$id %in% isolate_ids] <- area_size + 2.5
        agents$y[agents$id %in% isolate_ids] <- area_size + 2.5
        agents$isolation[agents$id %in% isolate_ids] <- TRUE
    }
    return(agents)
}

#' @title Calculate Realized R0
#' @description This function calculates the realized basic reproduction number (R0) from the infection history of agents.
#' @param agent_all_time Data frame of agents with infection history (including infected_by)
#' @param init_infected_ids Vector of initial infected agent IDs
#' @return Realized R0 value
#' @export
calculate_R0 <- function(agent_all_time, init_infected_ids) {
    infection_edges <- agent_all_time %>%
        filter(!is.na(infected_by), infected_by != 0) %>%  # 排除初始感染者（infected_by=0）
        distinct(id, infected_by) %>%
        mutate(generation = NA_integer_)
    
    infection_edges$generation[infection_edges$infected_by %in% init_infected_ids] <- 1

    max_gen <- 1
    while (any(is.na(infection_edges$generation))) {
        current_gen <- infection_edges %>% filter(generation == max_gen) %>% pull(id)
        if (length(current_gen) == 0) break
        infection_edges$generation[infection_edges$infected_by %in% current_gen] <- max_gen + 1
        max_gen <- max_gen + 1
    }

    infector_counts <- infection_edges %>%
        count(infected_by, name = "secondary_cases")
    
    all_infectors <- c(init_infected_ids, infector_counts$infected_by) %>% unique()

    all_infector_counts <- data.frame(infected_by = all_infectors) %>%
        left_join(infector_counts, by = "infected_by") %>%
        mutate(secondary_cases = replace_na(secondary_cases, 0))

    R0_realized <- mean(all_infector_counts$secondary_cases)
    return(R0_realized)
}