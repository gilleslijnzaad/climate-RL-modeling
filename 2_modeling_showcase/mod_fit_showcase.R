## ----setup, include = FALSE---------------------------------------------------
knitr::knit_hooks$set(purl = knitr::hook_purl) # creates an R file upon knitting the Rmd
knitr::opts_chunk$set(echo = TRUE)
knitr::opts_chunk$set(message = FALSE)
knitr::opts_chunk$set(fig.width = 10, fig.height = 8)

## ----create-data, comment = NA------------------------------------------------
rm(list = ls())
setwd("~/research/climate-RL-mod/2_modeling_showcase")
main_dir <- "~/research/climate-RL-mod/"
utils_dir <- paste0(main_dir, "9_utilities/")
mod_dir <- paste0(main_dir, "0_models/")
mod_name <- "1_std"
model_path <- paste0(mod_dir, mod_name, ".stan")

sim <- new.env()
source(paste0(mod_dir, mod_name, ".R"), local = sim)
param_settings <- list(
  n_part = 50,
  n_trials = 30,
  LR_group = 0.4,
  inv_temp_group = 0.5,
  initQ_dev_group = 2,
  mu_R_group = 5.5,
  sigma_R_group = 2
)

sim_dat <- sim$run(param_settings)

cat(paste0("PARAMETER SETTINGS:"), capture.output(dplyr::glimpse(param_settings)), sep = "\n")
cat(paste0("SIMULATED DATA:"), capture.output(dplyr::glimpse(sim_dat)), sep = "\n")

## ----inspecting-data, fig.height = 4------------------------------------------
plot <- new.env()
source(paste0(utils_dir, "plot_utils.R"), local = plot)

plot$sim_plots(sim_dat, param_settings)

## ----explmod-data, comment = NA-----------------------------------------------
mod_code <- readLines(model_path)
start <- grep("data \\{", mod_code)[1]
end <- grep("transformed data \\{", mod_code) - 2
cat(mod_code[start:end], sep = "\n")

## ----explmod-transf-data, eval = FALSE, comment = NA--------------------------
# start <- grep("transformed data \\{", mod_code)
# end <- grep("parameters \\{", mod_code)[1] - 2
# cat(mod_code[start:end], sep = "\n")

## ----explmod-params, comment = NA---------------------------------------------
start <- grep("parameters \\{", mod_code)[1]
end <- grep("transformed parameters \\{", mod_code) - 2
cat(mod_code[start:end], sep = "\n")

## ----explmod-transf-params, eval = FALSE, comment = NA------------------------
# start <- grep("transformed parameters \\{", mod_code)
# end <- grep("model \\{", mod_code) - 2
# cat(mod_code[start:end], sep = "\n")

## ----explmod-model-priors, comment = NA---------------------------------------
start <- grep("model \\{", mod_code)
end <- grep("participant loop", mod_code)[1] - 2
cat(mod_code[start:end], sep = "\n")

## ----explmod-model-part, comment = NA-----------------------------------------
start <- grep("participant loop", mod_code) + 1
end <- grep("trial loop", mod_code) - 2
cat(mod_code[start:end], sep = "\n")

## ----explmod-model-trial, comment = NA----------------------------------------
start <- grep("trial loop", mod_code) + 1
end <- grep("generated quantities", mod_code) - 2
cat(mod_code[start:end], sep = "\n")

## ----explmod-gen-quant, comment = NA------------------------------------------
start <- grep("generated quantities", mod_code)
end <- length(mod_code)
cat(mod_code[start:end], sep = "\n")

## ----run-model----------------------------------------------------------------
dat_dir <- paste0(main_dir, "3_param_recovery/", mod_name, "/1_run/")
dat_file <- paste0(dat_dir, "dat_001.json")

fitting <- new.env()
source(paste0(utils_dir, "fit_utils.R"), local = fitting)
model <- cmdstan_model(model_path)
draws <- fitting$fit(model, dat_file, return = "draws")
saveRDS(draws, paste0(dat_dir, "draws.rds"))

## ----posterior-plots----------------------------------------------------------
draws <- readRDS(paste0(dat_dir, "draws.rds"))
p <- plot$posterior_densities(draws, mod_name, param_settings)
grid.newpage()
grid.draw(p)

## ----posterior-table----------------------------------------------------------
utils <- new.env()
source(paste0(utils_dir, "utils.R"), local = utils)
utils$print_posterior_table(draws, mod_name, param_settings)

## ----sim-vs-fit---------------------------------------------------------------
participant_param_settings <- rjson::fromJSON(file = paste0(dat_dir, "param_settings_001.json"))
plot$pp_level_param_fit(draws, participant_param_settings, mod_name)

