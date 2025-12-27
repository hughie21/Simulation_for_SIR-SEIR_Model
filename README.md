# Simulation for Epidemics problem by SIR/SEIR model

## Project objective and functions
- Simulate infectious disease transmission and intervention effects using **SIR/SEIR differential models** and **single-region/multi-region Agent-Based models**.
- Generate time-series curves and animated videos to observe metrics such as $R_0$, peak infection levels, and final number of individuals removed.

## Directory Structure
- [app.R](app.R): Shiny main application and task encapsulation.
- [sir_model.R](sir_model.R): Core functions for the SIR model.
- [seir_model.R](seir_model.R): Core functions for the SEIR model.
- [seir_agent_model.R](seir_agent_model.R): Single-region Agent-Based SEIR.
- [seir_agent_muti_model.R](seir_agent_muti_model.R): Multi-region Agent-Based SEIR.
- [seir_utils.R](seir_utils.R): General utilities for Agent models.
- [outline.rmd](report.rmd): Outline of the report, including the drawing procedures for certain figures appearing in the report.
- [run.bat](run.bat): Windows one-click launch script.
- `www/`: Directory for generated MP4 animations.

## Required packages
```r
install.packages(c(
  "shiny","ggplot2","gganimate","gifski","tidyr","dplyr","av","bslib"
))
```

## Running Steps
1. Navigate to the project directory.
2. On Windows, double-click [run.bat](run.bat) directly, or execute in R/terminal:
   ```r
   shiny::runApp(‘app.R’, launch.browser = TRUE)
   ```
3. Within the browser UI, select different tabs, input parameters, then click the ‘Simulate …’ button to generate animations and metric tables.
4. Generated videos are saved in `www/`; each new run will overwrite existing MP4 files.

## Core Function Documentation
### SIR（[sir_model.R](sir_model.R)）
- [`initial_sir(N, I0=1, R0=0)`](sir_model.R): Return initial `list(S, I, R)`.
- [`time_values(days)`](sir_model.R)：Generate time series `0:days`.
- [`parameters_sir(alpha, beta)`](sir_model.R)：Return parameters `list(alpha, beta)`.
- [`simulate_sir(initial_values, times, params)`](sir_model.R)：Return `list(sim_data, R0, peak_infected, final_removed)`: `sim_data` include `time,S,I,R`.

### SEIR（[seir_model.R](seir_model.R)）
- [`initial_seir(N, E0=0, I0=1, R0=0)`](seir_model.R): Return initial `list(S, E, I, R)`.
- [`time_values(days)`](seir_model.R)：Generate time series `0:days`。
- [`parameters_seir(alpha, beta, sigma)`](seir_model.R)：Return parameters `list(alpha, beta, sigma)`.
- [`simulate_seir(initial_values, times, params)`](seir_model.R)：Return `list(sim_data, R0, peak_infected, final_removed)`， `sim_data` include `time,S,E,I,R`.

### Agent-Based General functions（[seir_utils.R](seir_utils.R)）
- [`contact_exposure(agents, contact_radius, alpha)`](seir_utils.R)：Convert susceptible agents to exposed agents based on distance, returning the updated `agents` array.
- [`status_transition(agents, sigma, beta)`](seir_utils.R)：`E→I` and `I→R` transitions, returning the updated `agents`.
- [`isolate_agents(agents, isolate_rate, area_size)`](seir_utils.R)：Isolate partially infected individuals and relocate them to the quarantine zone, then return to update the `agents` array.

### Single Block Agent-Based SEIR（[seir_agent_model.R](seir_agent_model.R)）
- [`init_agents(pop_size, init_infected, area_size)`](seir_agent_model.R)：Generate the initial `agents` data frame.
- [`random_walk(agents, area_size, step_size, concentration=1, p.concentration=0)`](seir_agent_model.R)：Random walk with exclusion of “concentration”, returning the updated `agents`.
- [`simulate_seir_agents(pop_size, init_infected, area_size, step_size, contact_radius, alpha, sigma, beta, days, concentration=1, p.concentration=0, isolate=FALSE, isolate_rate=0)`](seir_agent_model.R)：Return `list(sim_data, peak_infected, final_removed, final_agents, agent_all_time, R0)`。

### Multiple Block Agent-Based SEIR（[seir_agent_muti_model.R](seir_agent_muti_model.R)）
- [`find_position_row(n, m)`](seir_agent_muti_model.R) / [`find_position_col(n, m)`](seir_agent_muti_model.R)：Calculate the row and column.
- [`init_playground(pop_size, area_size, block_row, block_col)`](seir_agent_muti_model.R)：Generate block site information.
- [`init_agents(pop_size, init_infected, area_size, block_row, block_col)`](seir_agent_muti_model.R)：Return `list(agents, playground)`。
- [`random_walk(agents, playground, area_size, step_size, p_travel)`](seir_agent_muti_model.R)：A random walk involving cross-regional travel.
- [`simulate_seir_agents_m(pop_size, init_infected, area_size, step_size, block_row, block_col, contact_radius, alpha, sigma, beta, days, p_travel, isolate=FALSE, isolate_rate=0)`](seir_agent_muti_model.R)：Return `list(sim_data, peak_infected, final_removed, final_agents, agent_all_time, R0, playground)`。
- [`build_blocks_df(playground)`](seir_agent_muti_model.R)：Generate a data frame delineating the boundaries of the parcels.

### Shiny Visualisation Programme ([app.R](app.R))
- `sir_task`/`seir_task`/`seir_agent_s_task`/`seir_agent_m_task`: Invokes the aforementioned simulation functions to generate animated MP4 files and returns metrics such as `R0`, peak infections, and final removals for UI display.

## Notation
- Videos will be saved to `www/`, with older recordings cleared prior to each simulation run.
- Agent-Based SEIR simulations can be time-consuming, particularly when employing the concentration parameter, which incurs substantial computational demands, typically requiring approximately 3-4 minutes.