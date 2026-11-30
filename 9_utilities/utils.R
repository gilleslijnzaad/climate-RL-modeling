#' Named list of free (group-level) parameters that belong to
#' each model
free_param_names <- list(
  "0" = c("inv_temp_group", "initQ_dev_group"),
  "0_nolearning" = c("inv_temp_group", "initQ_dev_group"),
  "1" = c("LR_group", "inv_temp_group", "initQ_dev_group"),
  "1_std" = c("LR_group", "inv_temp_group", "initQ_dev_group"),
  "2" = c("LR_max_group", "sigma_LR_group", "inv_temp_group", "initQ_dev_group"),
  "2_LRN_gauss" = c("LR_max_group", "sigma_LR_group", "inv_temp_group", "initQ_dev_group")
)

#' Calculates 95% credibility interval for a posterior distribution
#' 
#' @param posterior_dist array of posterior distribution draws
#' 
#' @return vector of bounds of the 95% credibility interval
cred_int <- function(posterior_dist) {
  return(as.numeric(quantile(posterior_dist, c(0.025, 0.975))))
}

#' Prints a kable (knitr table) with the simulated value of a
#' parameter and the median of the posterior draws (95% CI)
#' 
#' @param draws: data frame of posterior draws from model
#' 
#' @param mod_name: string indicating which model this is
#' 
#' @param param_settings: named list of parameter settings
#' 
#' @return nothing
print_posterior_table <- function(draws, mod_name, param_settings) {
  to_show <- free_param_names[[mod_name]]
  table_data <- data.frame(parameter = rep(NA, length(to_show)))

  i <- 1
  for (p in to_show) {
    table_data[["parameter"]][i] <- p
    if (p %in% c("LR_disconf_group", "LR_diff_group")) {
      idx <- if (p == "LR_disconf_group") 1 else 2
      table_data[["sim_value"]][i] <- param_settings[["LRs_group"]][idx]
    } else {
      table_data[["sim_value"]][i] <- param_settings[[p]]
    }
    table_data[["median_CI"]][i] <- sprintf("%.2f [%.2f, %.2f]",
                                            median(draws[[p]]),
                                            cred_int(draws[[p]])[1],
                                            cred_int(draws[[p]])[2])
    i <- i + 1
  }
  colnames <- c("Parameter", "Simulated value",
                "Median [95% credibility interval]")
  knitr::kable(table_data,
               col.names = colnames,
               align = "lll",
               caption = "Posteriors for free parameters") %>%
  kableExtra::kable_styling(full_width = FALSE, position = "left")
}

#' Clean clean p-value report
#' 
#' @param p p-value
#' 
#' @return a string
my_p_value <- function(p) {
  if (p < 0.001) {
    return("p < 0.001")
  } else if (p < 0.01) {
    return("p < 0.01")
  } else {
    return(paste0("p = ", round(p, 2)))
  }
}

#' Calculates agreement between simulated and fitted data
#' 
#' @param sim_dat array of simulated values for parameter
#' 
#' @param fit_dat array of median of fitted values for parameter
#' 
#' @return a string
my_icc_report <- function(sim_dat, fit_dat) {
  dat <- cbind(sim_dat, fit_dat)
  icc <- irr::icc(dat, "twoway", "agreement", "single")
  p <- my_p_value(icc$p.value)
  report <- sprintf("ICC = %.2f, %s", icc$value, p)
  return(report)
}
