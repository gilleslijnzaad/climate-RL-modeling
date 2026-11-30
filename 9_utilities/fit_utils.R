library(cmdstanr)
options(mc.cores = parallel::detectCores())

#' -----------------------------
#'        SET DIRECTORIES
#' -----------------------------
main_dir <- "~/research/climate-RL-mod/"
util_dir <- paste0(main_dir, "9_utilities/")
sim_utils <- new.env()
source(paste0(util_dir, "sim_utils.R"), local = sim_utils)
utils <- new.env()
source(paste0(util_dir, "utils.R"), local = utils)

#' ---------------------------
#'        MODEL FITTING
#' ---------------------------

#' Fits the model once, returns draws df or bridgesampling object or 
#' fit object
#' 
#' @param model: the CmdStanModel object
#' 
#' @param dat_file: name of data file to feed to Stan
#' 
#' @param return: data type to return (draws dataframe, bridgesampling object
#' or stanfit object)
#' 
#' @param k: run number (for random seed)
#' 
#' @return data frame of the type specified in return
fit <- function(model, dat_file, return, k = 1) {
  it <- 1000
  fit <- model$sample(
    data = dat_file,
    iter_sampling = it,
    chains = 1,
    thin = 1,
    iter_warmup = it / 2,
    refresh = it / 5,
    seed = k,
    show_messages = FALSE,
  )
  if (return == "draws") {
    free_params <- utils$free_param_names[[model$model_name()]]
    draws <- posterior::as_draws_df(fit$draws()) %>%
      rename(setNames(paste0("means[", seq_along(free_params), "]"),
                      free_params))
    return(draws)
  } else if (return == "bridge") {
    return(bridgesampling::bridge_sampler(fit, silent = TRUE))
  } else {
    return(fit)
  }
}

#' Runs model [n_runs] times and saves fit objects as rds files in the
#' given directory
#' 
#' @param sim_dat_dir directory where simulated data are saved
#' 
#' @param model_path path to the Stan model
#' 
#' @param data type to save
#' 
#' @param fit_dir directory where fit data should be saved
#' 
#' @param n_runs how often to fit the model
#' 
#' @return nothing
fit_many <- function(sim_dat_dir, model_path, fit_data_type, fit_dir, n_runs, model_nums = NULL) {
  # TODO: get model_nums from model_path and sim_dat_dir
  model <- cmdstan_model(model_path, force_recompile = TRUE)
  for (k in 1:n_runs) {
    sim_dat_path <- sprintf("%sdat_%03d.json", sim_dat_dir, k)
    fit_path <- sprintf("%s%s_%03d.rds", fit_dir, fit_data_type, k)
    fit <- fit(model, sim_dat_path, return = fit_data_type, k)
    message(format(Sys.time(), "[%d%b%Y, %H:%M] "), 
            sprintf("run %d of %d ✅ ", k, n_runs),
            sprintf("(sim%d_fit%d)", model_nums[["sim"]], model_nums[["fit"]]))
    saveRDS(fit, file = fit_path)
  }
}