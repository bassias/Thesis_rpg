#Spline smoothing to get grid of X on (t) for ODE

#=== [ packages ] ============================================================
library(mgcv)
library(dplyr)

#=== [ functions ] ===========================================================
scaler<-function(df_list){
  lapply(df_list, function(df) {
    df %>% mutate(across(where(is.numeric) & !prod_m2 & !adj_weight, scale))
  })
}

# === [ data prep ] ==========================================================
df<- df_day %>% mutate(across(where(is.numeric) & !prod_m2 & !adj_weight, scale))
df$day_num<-as.integer(as.factor(df$day))
df$day_num

# grid specification
grid_days <- seq(min(df$day_num), max(df$day_num), by = 1) # daily grid
#grid_halfday <- seq(min(df$day_num), max(df$day_num), by = 0.5) # half day grid

# === [ spline run ] =========================================================
dli_spline <- gam(max_dli_day ~ s(day_num), data = df)

# === [ spline generated DLI values ] =========================================
dli_grid_vals <- predict(dli_spline2, newdata = data.frame(day_num = grid_days))

#View(df %>% filter(pixel_nr==1))
#View(df_day_blocked$from_yield %>% filter(pixel_nr==1))

#ggplot(df_day_blocked$from_yield, aes(x=day, y=max_dli_day_mean, color=pixel_nr)) + geom_point()
#ggplot(df_day, aes(x=day, y=max_dli_day, color=pixel_nr)) + geom_point()
#ggplot(pixel1, aes(x=day, y=max_dli_day, color=pixel_nr)) + geom_point()

#pixel1<- df_day %>% filter(pixel_nr==1)

#View(dli_grid_vals2)
#plot(c(1:183), dli_grid_vals2)

#length(pixel1$day)
#length(dli_grid_vals2)
