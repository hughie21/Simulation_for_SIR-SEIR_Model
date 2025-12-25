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
#' 
#' @param N Total population
#' @param E0 Initial number of exposed individuals
#' @param I0 Initial number of infected individuals
#' @param R0 Initial number of recovered individuals
#' @return A list containing initial values of S, E, I, and R
#' @export
initial_seir <- function(N, E0=0, I0=1, R0=0) {
  S0 <- N - E0 - I0 - R0
  return(list(S = S0, E = E0, I = I0, R = R0))
}

#' @title Time Values for SEIR Model
#' @description This function generates a sequence of time values for the simulation.
#' 
#' @param days Number of days to simulate
#' @return A vector of time values
#' @export
#' 
#' @examples
#' times <- time_values(days = 160)
time_values <- function(days) {
  return(seq(0, days, by = 1))
}

#' @title Parameters for SEIR Model
#' @description This function sets the parameters for the SEIR model.
#' 
#' @param alpha Transmission rate
#' @param beta Recovery rate
#' @param sigma Rate of progression from exposed to infected
#' 
#' @return A list containing parameters alpha, beta, and sigma
#' @export
parameters_seir <- function(alpha, beta, sigma) {
  return(list(alpha = alpha, beta = beta, sigma = sigma))
}


#' @title Simulate SEIR Model
#' @description This function simulates the SEIR model over the specified time period.
#' @param initial_values A list containing initial values of S, E, I, and R \code{initial_seir()}
#' @param times A vector of time values \code{time_values()}
#' @param params A list containing parameters alpha, beta, and sigma \code{parameters_seir()}
#' 
#' @return A list containing simulation data and key metrics
#' @export
simulate_seir <- function(initial_values, times, params) {
    S <- numeric(length(times))
    E <- numeric(length(times))
    I <- numeric(length(times))
    R <- numeric(length(times))

    S[1] <- initial_values$S
    E[1] <- initial_values$E
    I[1] <- initial_values$I
    R[1] <- initial_values$R

    alpha <- params$alpha
    beta <- params$beta
    sigma <- params$sigma

    R0 <- (alpha / beta) * (1/sigma) # Basic reproduction number

    set.seed(123)

    for (t in 2:length(times)) {
        N_t <- S[t-1] + E[t-1] + I[t-1] + R[t-1]
        if (N_t == 0) break

        prob_expose <- 1 - exp(-alpha * I[t-1] / N_t) # Probability of exposure
        new_exposed <- rbinom(1, size = S[t-1], prob = prob_expose)
        new_exposed <- min(new_exposed, S[t-1]) # Ensure we don't expose more than susceptible

        prob_infect <- 1 - exp(-beta)
        new_infected <- rbinom(1, size = E[t-1], prob = prob_infect)
        new_infected <- min(new_infected, E[t-1]) # Ensure we don't infect more than exposed

        prob_recover <- 1 - exp(-sigma)
        new_recovered <- rbinom(1, size = I[t-1], prob = prob_recover)
        new_recovered <- min(new_recovered, I[t-1]) # Ensure we don't recover more than infected


        S[t] <- max(S[t-1] - new_exposed, 0)
        E[t] <- max(E[t-1] + new_exposed - new_infected, 0)
        I[t] <- max(I[t-1] + new_infected - new_recovered, 0)
        R[t] <- max(R[t-1] + new_recovered, 0)
    }

    peak_infected <- max(I)
    final_removed <- R[length(R)]
    sim_data <- data.frame(time = times, S = S, E = E, I = I, R = R)
    return(list(sim_data = sim_data, R0 = R0, peak_infected = peak_infected, final_removed = final_removed))
}

inited <- initial_seir(N = 1000, E0 = 0, I0 = 10, R0 = 0)
times <- time_values(days = 360)
params <- parameters_seir(alpha = 0.5, beta = 1/7, sigma = 0.2)
print(simulate_seir(inited, times, params))