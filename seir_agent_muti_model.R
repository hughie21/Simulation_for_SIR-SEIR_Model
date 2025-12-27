library(dplyr)
library(tidyr)

source("seir_utils.R")

# SEIR model simulation functions (Mutiple Block)
# S: Number of susceptible individuals
# E: Number of exposed individuals
# I: Number of infected individuals
# R: Number of recovered individuals
# alpha: Transmission rate
# beta: Recovery rate
# sigma: Rate of progression from exposed to infected

#' @title Find Block Row Index
#' @description This function finds the row index of a block in the grid layout.
#' @param n Block number
#' @param m Number of columns in the grid
#' @return Row index of the block
#' @export
find_position_row <- function(n, m) {
    ceiling(n / m)
}

#' @title Find Block Column Index
#' @description This function finds the column index of a block in the grid layout.
#' @param n Block number
#' @param m Number of columns in the grid
#' @return Column index of the block
#' @export
find_position_col <- function(n, m) {
    (n - 1) %% m + 1
}

#' @title Initialize Playground
#' @description This function initializes the playground with multiple blocks.
#' @param pop_size Total population
#' @param area_size Size of each block
#' @param block_row Number of block rows
#' @param block_col Number of block columns
#' @return A list containing playground information
#' @export
init_playground <- function(pop_size, area_size, block_row, block_col) {
    span <- 5 # spacing between blocks
    b_x <- list(
        min = seq(0, by = area_size + span, length.out = block_row),
        max = seq(area_size, by = area_size + span, length.out = block_row)
    )
    b_y <- list(
        min = seq(0, by = area_size + span, length.out = block_col),
        max = seq(area_size, by = area_size + span, length.out = block_col)
    )

    return(list(
        x = b_x, 
        y = b_y, 
        initial_block = sample(1:(block_row * block_col), pop_size, replace = TRUE),
        size = block_row * block_col,
        row = block_row,
        col = block_col
    ))
}

#' @title Initial Values for SEIR Model with Multiple Blocks
#' @description This function sets the initial values for the SEIR model with multiple blocks.
#' @param pop_size Total population
#' @param init_infected Initial number of infected individuals
#' @param area_size Initial area size for agent placement
#' @param block_row Number of block rows
#' @param block_col Number of block columns
#' @return A data frame containing initial agent information
#' @export
init_agents <- function(pop_size, init_infected, area_size, block_row, block_col) {
    playground <- init_playground(pop_size, area_size, block_row, block_col)

    r_idx <- find_position_row(playground$initial_block, block_col)
    c_idx <- find_position_col(playground$initial_block, block_col)

    agents <- data.frame(
        id = 1:pop_size,
        status = rep("S", pop_size),  # initialize all agents to susceptible
        x = mapply(function(r) runif(1, playground$x$min[r], playground$x$max[r]), r_idx),
        y = mapply(function(c) runif(1, playground$y$min[c], playground$y$max[c]), c_idx),
        isolation = rep(FALSE, pop_size), # initialize all agents to not isolated
        infected_by = rep(NA, pop_size),  # track who infected whom
        block = playground$initial_block
    )

    init_inf_ids <- sample(agents$id, init_infected)
    agents$status[agents$id %in% init_inf_ids] <- "I"
    agents$infected_by[agents$status == "I"] <- 0  # initially infected by "0" (not by any agent)

    return(list(
        agents = agents,
        playground = playground))
}

#' @title Random Walk Movement with Multiple Blocks
#' @description This function updates the positions of agents using a random walk within multiple blocks.
#' @param agents Data frame of agents with x and y positions
#' @param playground Playground information with block layout
#' @param area_size Size of the area (to limit positions)
#' @param step_size Maximum step size for movement
#' @param p_travel Probability of an agent traveling to another block
#' @return Updated data frame of agents with new positions
#' @export
random_walk <- function(agents, playground, area_size, step_size, p_travel) {
    move_mask <- !agents$isolation

    # determine which agents will travel to another block
    travel_mask <- move_mask & runif(nrow(agents)) < p_travel
    stay_mask   <- move_mask & !travel_mask

    if (any(stay_mask)) {
        r_idx <- find_position_row(agents$block[stay_mask], playground$col)
        c_idx <- find_position_col(agents$block[stay_mask], playground$col)

        agents$x[stay_mask] <- agents$x[stay_mask] + rnorm(sum(stay_mask), 0, step_size)
        agents$y[stay_mask] <- agents$y[stay_mask] + rnorm(sum(stay_mask), 0, step_size)

        xmin <- playground$x$min[r_idx]; xmax <- playground$x$max[r_idx]
        ymin <- playground$y$min[c_idx]; ymax <- playground$y$max[c_idx]

        agents$x[stay_mask] <- pmin(pmax(agents$x[stay_mask], xmin), xmax)
        agents$y[stay_mask] <- pmin(pmax(agents$y[stay_mask], ymin), ymax)
    }

    if (any(travel_mask)) {
        new_block <- sapply(agents$block[travel_mask], function(b) {
            sample(setdiff(1:playground$size, b), 1)
        })

        agents$block[travel_mask] <- new_block

        r_idx <- find_position_row(new_block, playground$col)
        c_idx <- find_position_col(new_block, playground$col)

        agents$x[travel_mask] <- mapply(function(r) runif(1, playground$x$min[r], playground$x$max[r]), r_idx)
        agents$y[travel_mask] <- mapply(function(c) runif(1, playground$y$min[c], playground$y$max[c]), c_idx)
    }

    return(agents)
}

#' @title Simulate SEIR Agent-based Model with Multiple Blocks
#' @description This function simulates the SEIR agent-based model over multiple blocks.
#' @param pop_size Total population
#' @param init_infected Initial number of infected individuals
#' @param area_size Size of each block
#' @param block_row Number of block rows
#' @param block_col Number of block columns
#' @param contact_radius Contact radius for exposure
#' @param alpha Transmission rate
#' @param sigma Rate of progression from exposed to infected
#' @param beta Recovery rate
#' @param days Number of days to simulate
#' @param p_travel Probability of an agent traveling to another block
#' @param isolate Whether to isolate infected agents
#' @param isolate_rate Proportion of infected agents to isolate
#' @return A list containing simulation data and key metrics
#' @export
simulate_seir_agents_m <- function(
    pop_size,
    init_infected,
    area_size = 50,
    step_size = 1,
    block_row, 
    block_col,
    contact_radius,
    alpha,
    sigma,
    beta,
    days,
    p_travel,
    isolate = FALSE,
    isolate_rate = 0.0
) {
    set.seed(123)

    init_set <- init_agents(pop_size, init_infected, area_size, block_row, block_col)

    agents <- init_set$agents
    playground <- init_set$playground

    agent_time_series <- list()
    agent_time_series[[1]] <- agents %>% mutate(time = 0)

    results <- data.frame(
        time = 0:days,
        S = NA, E = NA, I = NA, R = NA
    )

    results[1, c("S", "E", "I", "R")] <- table(factor(agents$status, levels = c("S", "E", "I", "R")))

    for (t in 1:days) {
        agents <- random_walk(agents, playground, area_size, step_size, p_travel)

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
        R0 = R0_realized,
        playground = playground
    ))
}

#' @title Build Blocks Data Frame
#' @description This function builds a data frame representing the blocks in the playground.
#' @param playground Playground information with block layout
#' @return A data frame containing block boundaries
#' @export
build_blocks_df <- function(playground) {
  grid <- expand.grid(
    r = 1:playground$row,
    c = 1:playground$col
  )
  grid$block <- (grid$r - 1) * playground$col + grid$c
  data.frame(
    block = grid$block,
    xmin = playground$x$min[grid$r],
    xmax = playground$x$max[grid$r],
    ymin = playground$y$min[grid$c],
    ymax = playground$y$max[grid$c]
  )
}