# SIR Model Simulation
# This script simulates the spread of an infectious disease using the SIR model.
# Basic symbols:
# N: Total population
# S: Number of susceptible individuals
# I: Number of infected individuals
# R: Number of recovered individuals
# alpha: Transmission rate
# beta: Recovery rate


#' @title Initial Values for SIR Model
#' @description This function sets the initial values for the SIR model.
#' 
#' @param N Total population
#' @param I0 Initial number of infected individuals
#' @param R0 Initial number of recovered individuals
#' 
#' @return A list containing initial values of S, I, and R
#' @export
#' 
#' @examples
#' initial_values <- initial_sir(N = 1000, I0 = 10, R0 = 0)
initial_sir <- function(N, I0=1, R0=0) {
  S0 <- N - I0 - R0
  return(list(S = S0, I = I0, R = R0))
}

#' @title Time Values for SIR Model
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

#' @title Parameters for SIR Model
#' @description This function sets the parameters for the SIR model.
#' 
#' @param alpha Transmission rate
#' @param beta Recovery rate
#' 
#' @return A list containing parameters alpha and beta
#' @export 
#' @examples
#' params <- parameters_sir(alpha = 0.3, beta = 0.1)
parameters_sir <- function(alpha, beta) {
  return(list(alpha = alpha, beta = beta))
}

#' @title Simulate SIR Model
#' @description This function simulates the SIR model over the specified time period.
#' @param initial_values A list containing initial values of S, I, and R \code{initial_sir()}
#' @param times A vector of time values \code{time_values()}
#' @param params A list containing parameters alpha and beta \code{parameters_sir()}
#' 
#' @return A data frame with columns time, S, I, and R
#' 
#' @export
#' @examples
#' initial_values <- initial(N = 1000, I0 = 10, R
simulate_sir <- function(initial_values, times, params) {
    S <- numeric(length(times)) # Susceptible
    I <- numeric(length(times)) # Infected
    R <- numeric(length(times)) # Recovered

    S[1] <- initial_values$S
    I[1] <- initial_values$I
    R[1] <- initial_values$R

    N <- S[1] + I[1] + R[1] # Total population

    alpha <- params[["alpha"]] # Transmission rate
    beta  <- params[["beta"]] # Recovery rate
    R0 <- (N * alpha) / beta

    # set.seed(123)
  
    for (t in 2:length(times)) {
        prob_infection <- 1 - (1 - alpha) ^ I[t-1]

        new_infections <- rbinom(1, S[t-1], prob_infection)
        new_recoveries <- rbinom(1, I[t-1], beta)

        S[t] <- S[t-1] - new_infections
        R[t] <- R[t-1] + new_recoveries
        I[t] <- N - S[t] - R[t]

        if(I[t] < 0) I[t] <- 0
    }
  
    peak_infected <- max(I)
    final_removed <- tail(R, 1)
    duration <- which(I == 0)[1] - 1
    if (is.na(duration)) {
        duration <- length(times) - 1
    }
    return(list(
        sim_data = data.frame(time = times, S = S, I = I, R = R),
        R0 = R0,
        peak_infected = peak_infected,
        final_removed = final_removed,
        duration = duration
    ))
}
