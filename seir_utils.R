# General Method for SEIR Model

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