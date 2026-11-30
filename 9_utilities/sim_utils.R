library(dplyr)
library(stringr)
utils <- new.env()
source("~/research/climate-RL-mod/9_utilities/utils.R", local = utils)

#' A list of parameter bounds used for simulation
sim_param_range <- list(
  LR_group = c(0, 1),
  LR_max_group = c(0, 1),
  sigma_LR_group = c(0.5, 4),
  inv_temp_group = c(0, 5),
  initQ_dev_group = c(0, 3)
)

#' A list of theoretical bounds for parameters such that
#' participant-level settings don't reach impossible values
param_bounds <- list(
  LR = c(0, 1),
  LR_max = c(0, 1),
  sigma_LR = c(0, Inf),
  inv_temp = c(0, Inf),
  initQ_dev = c(0, Inf),
  mu_R = c(1, 10),
  sigma_R = c(0, Inf)
)

#' A list of standard deviations for group-level means of parameters
#' Rule of thumb: std_devs are approximately 1/4 of the parameter range
param_stddevs <- list(
  LR = 0.25,
  LR_max = 0.25,
  sigma_LR = 1,
  inv_temp = 1.25,
  initQ_dev = 0.75,
  mu_R = 2,
  sigma_R = 1
)

#' Randomizes given free parameters according to a uniform
#' distribution
#' 
#' @param param_settings list of parameter settings
#' 
#' @param mod_name name of the model
#' 
#' @param seed random seed to use
#'
#' @return A list of parameter settings with the free parameters randomized
randomize_free_params <- function(param_settings, mod_name, seed) {
  free_params <- utils$free_param_names[[mod_name]]
  
  set.seed(seed)
  for (p in free_params) {
    range <- sim_param_range[[p]]
    draw <- runif(n = length(param_settings[[p]]), 
                  min = range[1], 
                  max = range[2])
    param_settings[[p]] <- draw
  }

  return(param_settings)
}

#' Draws participant-level parameters from the group means for each
#' participant and returns them in one list
#' 
#' @param group_param_settings named list of settings for group parameters
#' 
#' @param n_part number of participants to draw parameters for
#' 
#' @return list of arrays
draw_pp_params <- function(group_param_settings, n_part) {
  pp_params <- list()

  for (p in names(group_param_settings)) {
    group_mean <- group_param_settings[[p]]
    pp_level_name <- str_remove(p, "_group")
    pp_params[[pp_level_name]] <- replicate(n = n_part,
                                            draw_from_group_mean(group_mean, pp_level_name))
  }
  return(pp_params)
}

#' Draws a value from a normal distribution with given group mean
#' 
#' @details uses standard deviation as defined in `param_stddevs`, and
#' bounds to the distribution as defined in `param_bounds`
#' 
#' @param group_mean the group mean for this parameter
#' 
#' @param p the parameter
#' 
#' @return A value from the distribution of parameter `p`
draw_from_group_mean <- function(group_mean, p) {
  draw <- truncnorm::rtruncnorm(n = 1, 
                     a = param_bounds[[p]][1],
                     b = param_bounds[[p]][2],
                     mean = group_mean,
                     sd = param_stddevs[[p]])

  return(draw)
}

#' Saves parameter settings to file `sim_param_settings.json` and
#' saves simulated data to file `sim_dat.json`
#' 
#' @param param_settings: vector of parameter settings
#' 
#' @param sim_dat: data frame of simulated data
#' 
#' @param dat_file_name: file to save data to
#' 
#' @param mod_name: name of the model used to simulate the data
#' 
#' @return nothing
save_sim_dat <- function(param_settings, sim_dat, dat_file_name, mod_name) {
  free_params_pp <- gsub("_group", "", utils$free_param_names[[mod_name]])

  # parameter settings -> group means are already in params, now we
  # add participant-level settings 
  for (p in free_params_pp) {
    param_settings[[p]] <- round(sim_dat[[p]][which(sim_dat$trial == 1)], 4)
  }
  param_file_name <- stringr::str_replace(dat_file_name, "dat_", "param_settings_")
  cmdstanr::write_stan_json(param_settings, file = param_file_name)

  # data
  n_part <- param_settings$n_part
  n_trials <- param_settings$n_trials
  choice_c <- matrix(sim_dat$choice_c,
                   nrow = n_part,
                   ncol = n_trials,
                   byrow = TRUE)
  R <- matrix(sim_dat$R,
              nrow = n_part,
              ncol = n_trials,
              byrow = TRUE)
  mu_R <- round(unique(sim_dat[["mu_R"]]), 2)
  dat_names <- c("n_part", "n_trials", "choice_c", "R", "mu_R")
  list_dat <- setNames(mget(dat_names), dat_names)
  cmdstanr::write_stan_json(list_dat, file = dat_file_name)
}