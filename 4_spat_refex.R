# check spatial correlation 
# for this row, column, zones (fixed), zones (random) are considered

#=== [packages] ==============================================================
library(tidyverse)

#=== [data loading] ==========================================================
ref_model6<-readRDS("ref_model6.rds")
ref_model3<-readRDS("ref_model3.rds")
ref_model1<-readRDS("ref_model1.rds")

# pixel fold creation ---------------------------------------------------------
# for specific leave-3-pixel-out cross validation 
# ensures that there is never a fold that contains only pixels from one zone
pixel_fold_maker <- function(df, k = 6){
  set.seed(4506987)
  mapping <- df %>%
    distinct(zones, pixel_nr) %>%
    arrange(zones, pixel_nr) %>%
    group_by(zones) %>%
    mutate(slot = row_number()) %>%   
    ungroup() %>%
    group_by(slot) %>%
    mutate(fold = sample(1:k)) %>%    
    ungroup()
  
  folds <- df %>%
    inner_join(mapping, by = c("zones", "pixel_nr")) %>%
    pull(fold)
  return(folds)
}

#=== [fold construction ] =====================================================
folds <- pixel_fold_maker(df_split_3_scaled$from_yield)
#table(folds, df_split_3_scaled$from_yield$zones)

#=== [model construction ] ====================================================
from_yield3_all_vars_zones<- update(ref_model3[[2]], formula. = . ~ . + zones, newdata = df_split_3_scaled$from_yield)
from_yield3_all_vars_zonesrf<- update(ref_model3[[2]], formula. = . ~ . + (1|zones), newdata = df_split_3_scaled$from_yield, prior=prior(exponential(1/0.3),class='sd'))
from_yield3_all_vars_row<- update(ref_model3[[2]], formula. = . ~ . + row, newdata = df_split_3_scaled$from_yield)
from_yield3_all_vars_column<- update(ref_model3[[2]], formula. = . ~ . + column, newdata = df_split_3_scaled$from_yield)
                                    


#=== [kfold ELPD calculation ] ================================================
kfold_yield3_all_vars_raw<-kfold(ref_model3[[2]], folds = folds, save_fits = T, chains=4, cores=10, iter=2000)
kfold_yield3_all_vars_zones<-kfold(from_yield3_all_vars_zones, folds = folds, save_fits = T, chains=4, cores=10,iter=2000)
kfold_yield3_all_vars_zonesrf<-kfold(from_yield3_all_vars_zonesrf, folds = folds, save_fits = T, chains=4, cores=10,iter=2000)
kfold_yield3_all_vars_row<-kfold(from_yield3_all_vars_row, folds = folds, save_fits = T, chains=2, cores=10,iter=2000)
kfold_yield3_all_vars_column<-kfold(from_yield3_all_vars_column, folds = folds, save_fits = T, chains=4, cores=10,iter=2000)

spatialcheck3<-list(kfold_yield3_all_vars_raw,kfold_yield3_all_vars_column,kfold_yield3_all_vars_row,kfold_yield3_all_vars_zones,kfold_yield3_all_vars_zonesrf)
saveRDS(spatialcheck3, 'spaticalcheck3.rds')

spatialcheck3<-readRDS('spaticalcheck3.rds')
#spatialcheck3

#=== [ ELPD comparison ] =====================================================
loo_compare(kfold_yield3_all_vars_column,kfold_yield3_all_vars_row,kfold_yield3_all_vars_zonesrf, kfold_yield3_all_vars_zones,kfold_yield3_all_vars_raw)
loo_compare(spatialcheck3[[1]],spatialcheck3[[2]],spatialcheck3[[3]],spatialcheck3[[4]],spatialcheck3[[5]])

priors_horse1_spat<-c(          
  prior(normal(1.07, 3*0.4), class = Intercept),
  prior(exponential(1/0.4), class = sigma),
  prior(horseshoe(3), class = b),
  prior(exponential(1/0.4), class = sd)
)

#=== [ adding names to objects in list] ======================================
model_names <- c("from_yield3_all_vars_zones",'from_yield3_all_vars_zonesrf','from_yield3_all_vars_row','from_yield3_all_vars_column')
for (nm in model_names) {
  if (exists(nm)) {
    obj <- get(nm)
    if (!is.null(obj[[2]])) {
      attr(obj[[2]], "model_name") <- nm
      assign(nm, obj)
    }
  }
} 


#from_yield1_all_vars_zones <- fit_model(df_week_blocked_scaled$from_yield,priors_horse1,as.formula("prod_m2~(co2_mean + co2_mean_night + g_water_diff + g_water_mean + g_water_mean_night + g_water_sd + max_dli_day_mean + max_dli_day_sd + temp_diff + temp_mean + temp_mean_night + temp_sd + vpd_mean + vpd_mean_night)^2 +zones"))
#from_yield1_all_vars_zonesrf <- fit_model(df_week_blocked_scaled$from_yield,priors_horse1_spat,as.formula("prod_m2~(co2_mean + co2_mean_night + g_water_diff + g_water_mean + g_water_mean_night + g_water_sd + max_dli_day_mean + max_dli_day_sd + temp_diff + temp_mean + temp_mean_night + temp_sd + vpd_mean + vpd_mean_night)^2 +(1|zones)"))
#from_yield1_all_vars_row <- fit_model(df_week_blocked_scaled$from_yield,priors_horse1,as.formula("prod_m2~(co2_mean + co2_mean_night + g_water_diff + g_water_mean + g_water_mean_night + g_water_sd + max_dli_day_mean + max_dli_day_sd + temp_diff + temp_mean + temp_mean_night + temp_sd + vpd_mean + vpd_mean_night)^2 +row"))
#from_yield1_all_vars_col <- fit_model(df_week_blocked_scaled$from_yield,priors_horse1,as.formula("prod_m2~(co2_mean + co2_mean_night + g_water_diff + g_water_mean + g_water_mean_night + g_water_sd + max_dli_day_mean + max_dli_day_sd + temp_diff + temp_mean + temp_mean_night + temp_sd + vpd_mean + vpd_mean_night)^2 +column"))

#loo_yield1_all_vars_zones<-loo(from_yield1_all_vars_zones)
#loo_yield1_all_vars_zonesrf<-loo(from_yield1_all_vars_zonesrf)
#loo_yield1_all_vars_row<-loo(from_yield1_all_vars_row)
#loo_yield1_all_vars_col<-loo(from_yield1_all_vars_col)

#folds <- pixel_fold_maker(df_week_blocked_scaled$from_yield)
#table(folds, df_week_blocked_scaled$from_yield$zones)

#kfold_yield1_all_vars_raw<-kfold(ref_model1[[2]], folds = folds, save_fits = T, chains=2, cores=10)



