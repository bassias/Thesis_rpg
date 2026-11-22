# 4_temp_rf_and_spline
# checking inclusion of time in model as random effects or a spline
# done only on 3 week yield resolution with window predictor aggregation 
#=== [data loading] ==========================================================
ref_model6<-readRDS("ref_model6.rds")
ref_model3<-readRDS("ref_model3.rds")
ref_model1<-readRDS("ref_model1.rds")

#=== [random effect specifcation] ============================================
ref3_window_rf_week<- update(
  ref_model3[[3]], 
  newdata= df_split_3_scaled$window,
  formula. = . ~ . + (1|split),
  prior = prior(exponential(1/0.3), class = "sd")
)

summary(ref3_window_rf_week)





