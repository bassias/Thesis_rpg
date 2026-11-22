# submodel performances
# Checks submodels on spatial and temporal predictivity 
#=== [ packages ] ==============================================
library(brms)

#=== [ functions ] ==============================================

# general comparison using cumulative yield
cum_yield_eval <- function(preds, df, dur) {
  pix     <- df$pixel_nr
  pixels  <- unique(pix)
  zone_of <- df$zones[match(pixels, pix)]
  
  # predicted total per draw and pixel (n_draws x n_pixels)
  pred_tot <- sapply(pixels, function(p) rowSums(preds[, pix == p, drop = FALSE]) * dur)
  
  # observed total per pixel
  true_tot <- sapply(pixels, function(p) sum(df$prod_m2[pix == p]) * dur)
  
  summarise_level <- function(idx, label) {
    diff_draws <- sum(true_tot[idx]) - rowSums(pred_tot[, idx, drop = FALSE])  # observed - predicted
    pred_mean  <- colMeans(pred_tot[, idx, drop = FALSE])
    rmse       <- sqrt(mean((true_tot[idx] - pred_mean)^2))
    data.frame(
      level      = label,
      #n_pixels   = length(idx),
      true_total = sum(true_tot[idx]),
      pred_total = sum(pred_mean),
      diff_mean  = mean(diff_draws),
      diff_lower = unname(quantile(diff_draws, 0.025)),
      diff_upper = unname(quantile(diff_draws, 0.975)),
      rmse       = rmse,
      rmse_rel   = rmse / mean(true_tot[idx]),   # RMSE relative to the mean pixel total
      stringsAsFactors = FALSE
    )
  }
  
  zones <- sort(unique(zone_of))
  as_tibble(rbind(
    summarise_level(seq_along(pixels), "compartment"),
    do.call(rbind, lapply(zones, function(z)
      summarise_level(which(zone_of == z), paste("zone", z)))))
  )
}

# function to get spatial cumulative yield predictions
spatial_eval <- function(kfold_obj, df_model, dur) {
  kfold_preds<-kfold_predict(kfold_obj)
  df_eval <- df_model[!is.na(df_model$prod_m2), ]
  if (!isTRUE(all.equal(as.numeric(df_eval$prod_m2), as.numeric(kfold_preds$y))))
    stop("kfold_preds$y does not match df_model$prod_m2: check row order / filtering")
  cum_yield_eval(kfold_preds$yrep, df_eval, dur)
}

# function to get temporal cumulative yield predictions
temporal_eval <- function(fit, df, dur) {
  df$split_num <- as.integer(as.character(df$split))
  n_hold <- 6 / dur # holdout last 6 weeks (divided by block size to get correct splits)                    
  is_test <- df$split_num > max(df$split_num) - n_hold
  train <- df[!is_test, ]
  test  <- df
  
  fit_train <- update(fit, newdata = train)        
  preds <- posterior_predict(fit_train, newdata = test)
  cum_yield_eval(preds, test, dur)
}

# wrapper 
full_eval<-function(res, df_model,dur){
  temp<-temporal_eval(res[[1]],df_model,dur)
  spat<-spatial_eval(res[[2]],df_model,dur)
  list(temp_pred=temp,spat_pred=spat)
}
#=== [ load data ] ==========================================================
full6_projpred_res<-readRDS("full6_projpred_res_new.rds")
window3_projpred_res<-readRDS("window3_projpred_res_new.rds")
window1_projpred_res<-readRDS("window1_projpred_res_new.rds")

#=== [ run evaluation ] =====================================================
res6<-full_eval(full6_projpred_res[[1]], df_split_6_scaled$full, dur = 6)
res3<-full_eval(window3_projpred_res[[1]], df_split_3_scaled$window_6, dur = 3)
res1<-full_eval(window1_projpred_res[[1]], df_week_blocked_scaled$window_6, dur = 1)

res6$temp_pred
res3$temp_pred
res1$temp_pred

res6$spat_pred
res3$spat_pred
res1$spat_pred

#=== [ intercept model evaluation ] =========================================
intercept6<-full_eval(resolution6_intercept, df_split_6_scaled$full, dur = 6)                            
intercept3<-full_eval(resolution3_intercept, df_split_3_scaled$window_6, dur = 3)                            
intercept1<-full_eval(resolution1_intercept, df_week_blocked_scaled$window_6, dur = 1)                            

intercept6$spat_pred
intercept3$spat_pred
intercept1$spat_pred

res3$spat_pred
intercept3$spat_pred
# ----------
#zones3rf<-full_eval(resolution3_intercept_zonesrf, df_split_3_scaled$window_6, dur = 3)                            
#zones3mf<-full_eval(resolution3_intercept_zones, df_split_3_scaled$window_6, dur = 3)                            
#loo_compare(resolution3_intercept_zones[[2]], resolution3_intercept_zonesrf[[2]],resolution3_intercept[[2]])
