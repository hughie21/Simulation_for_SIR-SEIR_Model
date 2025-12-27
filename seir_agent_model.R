library(dplyr)
library(tidyr)

source("seir_utils.R")

# SEIR model simulation functions (Single Block)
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
init_agents <- function(pop_size, init_infected, area_size) {
    agents <- data.frame(
        id = 1:pop_size,
        status = rep("S", pop_size),  # initialize all agents to susceptible
        x = runif(pop_size, 0, area_size),  # randomized the initial positions
        y = runif(pop_size, 0, area_size),
        isolation = rep(FALSE, pop_size), # initialize all agents to not isolated
        infected_by = rep(NA, pop_size)  # track who infected whom
    )
    init_inf_ids <- sample(agents$id, init_infected)

    agents$status[agents$id %in% init_inf_ids] <- "I"
    agents$infected_by[agents$status == "I"] <- 0  # initially infected by "0" (not by any agent)

    return(agents)
}

#' @title Random Walk Movement
#' @description This function updates the positions of agents using a random walk.
#' @param agents Data frame of agents with x and y positions
#' @param area_size Size of the area (to limit positions)
#' @param step_size Maximum step size for movement
#' @param concentration Concentration factor for agents practicing concentration. The larger the concentration radius, the smaller the concentration radius
#' @param p.concentration Proportion of agents practicing concentration. The larger the center, the more central points there are
#' @return Updated data frame of agents with new positions
#' 
#' @export
random_walk <- function(agents, area_size, step_size, concentration = 5, p.concentration = 0) {
    move_mask <- !agents$isolation
    
    agents$x[move_mask] <- agents$x[move_mask] + rnorm(sum(move_mask), 0, step_size)
    agents$y[move_mask] <- agents$y[move_mask] + rnorm(sum(move_mask), 0, step_size)
    if (p.concentration > 0 && concentration > 0) {
        n_conc <- round(sum(move_mask) * p.concentration)
        if (n_conc > 0) {
            conc_ids <- sample(agents$id[move_mask], size = n_conc, replace = FALSE)
            for (id_i in conc_ids) {
                idx_i <- which(agents$id == id_i)
                x_i <- agents$x[idx_i]
                y_i <- agents$y[idx_i]

                other_idx <- which(agents$id != id_i)
                if (length(other_idx) == 0) next

                dx <- agents$x[other_idx] - x_i
                dy <- agents$y[other_idx] - y_i
                distances <- sqrt(dx^2 + dy^2)

                close_idx <- which(distances > 0 & distances < concentration)
                if (length(close_idx) == 0) next

                dx_close <- dx[close_idx]
                dy_close <- dy[close_idx]
                dist_close <- distances[close_idx]

                unit_dx <- dx_close / dist_close
                unit_dy <- dy_close / dist_close

                repel_strength <- (concentration - dist_close) / concentration * step_size * 0.5
                total_repel_x <- sum(unit_dx * repel_strength)
                total_repel_y <- sum(unit_dy * repel_strength)

                agents$x[idx_i] <- agents$x[idx_i] + total_repel_x
                agents$y[idx_i] <- agents$y[idx_i] + total_repel_y
            }
        }
    }

    # limit the position at 0 ~ area_size
    if (any(move_mask)) {
        agents$x[move_mask] <- pmax(pmin(agents$x[move_mask], area_size), 0)
        agents$y[move_mask] <- pmax(pmin(agents$y[move_mask], area_size), 0)
    }
    if (any(!move_mask)) {
        agents$x[!move_mask] <- pmax(pmin(agents$x[!move_mask], area_size + 5), 0)
        agents$y[!move_mask] <- pmax(pmin(agents$y[!move_mask], area_size + 5), 0)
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
#' @param concentration Concentration factor for agents practicing concentration.
#' @param p.concentration Proportion of agents practicing concentration.
#' @param isolate Boolean indicating whether to isolate infected agents
#' @param isolate_rate Proportion of infected agents to isolate
#' @return A list containing simulation data and key metrics
#' @export
simulate_seir_agents <- function(
    pop_size,
    init_infected,
    area_size = 100,
    step_size = 1,
    contact_radius,
    alpha,
    sigma,
    beta,
    days,
    concentration = 1,
    p.concentration = 0,
    isolate = FALSE,
    isolate_rate = 0.0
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
        agents <- random_walk(agents, area_size, step_size, concentration, p.concentration)

        agents <- contact_exposure(agents, contact_radius, alpha)

        agents <- status_transition(agents, sigma, beta)
        
        if (isolate) {
            agents <- isolate_agents(agents, isolate_rate, area_size)
        }

        agent_time_series[[t+1]] <- agents %>% mutate(time = t)

        status_counts <- table(factor(agents$status, levels = c("S", "E", "I", "R")))
        results[t+1, c("S", "E", "I", "R")] <- status_counts
    }

    agent_all_time <- bind_rows(agent_time_series)
    peak_infected <- max(results$I)
    final_removed <- results$R[days+1]
    
    initial_infected_ids <- agent_all_time %>%
        filter(time == 0, status == "I") %>%
        pull(id)
    
    get_all_secondary <- function(initial_ids, all_agents) {
        infected_ids <- initial_ids
        new_infected <- TRUE
        while (new_infected) {
            next_infected <- all_agents %>%
                filter(infected_by %in% infected_ids, 
                       !id %in% infected_ids,  # exclude already counted
                       status %in% c("E", "I", "R")) %>%  # all infected statuses
                pull(id)
            if (length(next_infected) == 0) {
                new_infected <- FALSE
            } else {
                infected_ids <- c(infected_ids, next_infected)
            }
        }
        return(setdiff(infected_ids, initial_ids))
    }

    all_secondary_ids <- get_all_secondary(initial_infected_ids, agent_all_time)
    total_secondary <- length(all_secondary_ids)

    R0_realized <- ifelse(length(initial_infected_ids) > 0,
                          total_secondary / length(initial_infected_ids),
                          NA)
    return(list(
        sim_data = results,
        peak_infected = peak_infected,
        final_removed = final_removed,
        final_agents = agents,
        agent_all_time = agent_all_time,
        R0 = R0_realized
    ))
}