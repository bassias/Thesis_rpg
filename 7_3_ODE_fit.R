# ODE run
# === [ packages ] =========================================================
library(cmdstanr)
library(tidyverse)
library(deSolve)

# === [ data prep ] =========================================================
df_all <- df %>% arrange(pixel_nr, day_num) %>% filter(!is.na(adj_weight))

pixel_ids <- as.integer(as.factor(df_all$pixel_nr))
unique_p  <- sort(unique(pixel_ids))
N_pixel   <- length(unique_p) 
N_obs     <- nrow(df_all)

obs_times <- df_all$day_num
y_obs     <- df_all$adj_weight

# Match against present IDs
start_idx <- match(unique_p, pixel_ids)
end_idx   <- c(start_idx[-1] - 1, N_obs)

# === [ model prep ] =========================================================
standata_multi <- list(
  N_obs = N_obs, 
  N_pixel = N_pixel,
  pixel_id = pixel_ids,
  start_idx = start_idx, 
  end_idx = end_idx,
  obs_times = obs_times, 
  y_obs = y_obs,
  N_grid = length(grid_days), 
  grid_t = grid_days, 
  grid_dli = dli_grid_vals,
  y0_obs = y_obs[start_idx]
)

mod2 <- cmdstan_model("7_2_hiearchical_ode.stan")
#mod2$variables()

# === [ model run ] ===========================================================
fit_recover <- mod2$sample(data = standata_multi, chains = 4, iter_warmup = 1000,
                          iter_sampling = 1000, adapt_delta = 0.95,parallel_chains = 4)
saveRDS(fit_recover, 'ODE')
fit_recover<-readRDS('ODE')
#fit_recover<-readRDS('ODE_raw')

fit_recover$summary(c("beta0_mu", "beta0_sigma", 'base_rate_mu','base_rate_sigma','DLI','sigma'))
fit_recover$summary(c("beta0_p", "base_rate_p"))
fit_recover$metadata()


# === [ model eval ] ==========================================================
# RMSE calculations over all pixels
# Evaluate ODE at exact observation times per pixel
eval_preds <- list()

for (p in 1:N_pixel) {
  p_data <- df_all %>% filter(pixel_nr == p)
  if (nrow(p_data) == 0) next
  
  t_obs <- p_data$day_num
  
  # lsoda needs to start integrating from t = 0 to respect beta0_p.
  # We include 0.0 in the time vector, then filter for the actual observation times.
  full_times <- sort(unique(c(0.0, t_obs)))
  
  out <- lsoda(
    y = c(y = beta0_means[p]),
    times = full_times,
    func = weight_ode_r,
    parms = list(base_rate = base_rate_means[p], slope = slope_mean)
  )
  
  # Filter output to match only the observation times
  df_out <- data.frame(out) %>% filter(time %in% t_obs)
  
  eval_preds[[p]] <- data.frame(
    pixel_nr = p,
    day_num = df_out$time,
    pred_weight = df_out$y,
    obs_weight = p_data$adj_weight
  )
}

# Combine predictions and compute RMSE
df_eval <- bind_rows(eval_preds)

rmse <- sqrt(mean((df_eval$obs_weight - df_eval$pred_weight)^2))
print(paste("Plug-in RMSE:", round(rmse, 4)))

# relative rmse with mean weight
rmse/ mean(weight$adj_weight) * 100


# === [ model eval per pixel] ==========================================================
# AI generated
# also not used in the thesis
# potentially in defense presentation
# Extract posterior mean estimates from fit
# summary_stats <- fit_recover$summary(c("beta0_p", "base_rate_p", "DLI"))
# beta0_means     <- summary_stats %>% filter(str_detect(variable, "beta0_p")) %>% pull(mean)
#base_rate_means <- summary_stats %>% filter(str_detect(variable, "base_rate_p")) %>% pull(mean)
#slope_mean      <- summary_stats %>% filter(variable == "DLI") %>% pull(mean)

# Define continuous interpolation for DLI in R
#dli_interp_r <- approxfun(grid_days, dli_grid_vals, rule = 2)

# Define the ODE system for deSolve
#weight_ode_r <- function(t, y, parms) {
#  base_rate <- parms$base_rate
#  slope     <- parms$slope
#  dydt      <- base_rate + slope * dli_interp_r(t)
#  return(list(c(dydt)))
#}

# Integrate ODE trajectory for each pixel in R (< 1 second runtime)
#df_fits_list <- list()

#for (p in 1:N_pixel) {
#  t_seq <- seq(min(grid_days), max(grid_days), length.out = 100)
#  out <- lsoda(
#    y = c(y = beta0_means[p]), 
#    times = t_seq, 
#    func = weight_ode_r, 
#    parms = list(base_rate = base_rate_means[p], slope = slope_mean)
#  )
#  df_fits_list[[p]] <- data.frame(out) %>% mutate(pixel_nr = p)
#}

#df_fits <- bind_rows(df_fits_list)
#unique(df_fits$pixel_nr)
#unique(df_all$pixel_nr)
#df_fits2<-df_fits

#df_fits2$pixel_nr <-df_fits$pixel_nr + as.numeric(df_fits$pixel_nr >= 7)
#df_fits2$pixel_nr <-df_fits2$pixel_nr + as.numeric(df_fits2$pixel_nr >= 13)
#df_fits2$pixel_nr <-df_fits2$pixel_nr + as.numeric(df_fits2$pixel_nr >= 17)


# Plot fitted continuous ODE lines over your actual observations
#ggplot() +
#  geom_point(data = df_all, aes(x = day_num, y = adj_weight), alpha = 0.6) +
#  geom_line(data = df_fits2, aes(x = time, y = y), color = "firebrick", size = 1) +
#  facet_wrap(~ pixel_nr, scales='free_y') +
#  theme_minimal() +
#  labs(title = "ODE Growth Fit across Pixels", x = "Day (number in trial)", y = "Weight (kg)")

