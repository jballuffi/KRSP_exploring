
#write function to collect covariance draws for density plot that show the distribution of covariance

#arguments are mod = the model, catvar = category of the model (value)
get_draws <- function(mod, catvar){
  draws <- as_draws_df(mod)
  sig_gr <- draws$sigma_growthratestd
  sig_ls <- draws$sigma_littersizestd
  rho  <- draws$rescor__growthratestd__littersizestd
  cov_draws <- as.data.table(rho * sig_gr * sig_ls)
  names(cov_draws) <- c("Covariance")
  cov_draws[, Treatment := catvar]
  return(cov_draws)
}


#examples: cov_draws_lowdens <- get_draws(low_dens_mod, "low")
