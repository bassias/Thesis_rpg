# projectiion predictive submodel selection
#=== [ packages ] ==========================================================
library(projpred)

#=== [ functions ] =========================================================
plot_projped<- function(projpred){
  p1<-plot(projpred)
  p2<-plot(cv_proportions(ranking(projpred), cumulate = TRUE))
  empty<-ggplot()
  
  print(empty)
  print(p1)
  print(p2)
}

formula_maker<-function(vars_list, int=T){
  vars_temp<-paste(vars_list,collapse ='+')
  if(int==T){vars_temp<-paste('(',vars_temp,')^2')}
  vars_temp<-paste('prod_m2~',vars_temp)
  as.formula(vars_temp)
}

#=== [ data loading] ==========================================================
projpred6<-readRDS("projpred6_update.rds")
projpred3<-readRDS("projpred3_update.rds")
projpred1<-readRDS("projpred1_update.rds")

#=== [ projpred results 6 week ] ==============================================
plot_projped(projpred6_update[[1]])
plot_projped(projpred6_update[[2]])
plot_projped(projpred6_update[[3]])

## pots are inconclusive
## one formula is specified based on previous variables 
rest6_projpred_formula1<-formula_maker(c('max_dli_day_sd'), int = F)
rest6_projpred_formula2<-formula_maker(c('max_dli_day_sd','g_water_mean'), int = F)
rest6_projpred_formula3<-formula_maker(c('max_dli_day_sd','g_water_mean','vpd_mean'), int = F)

#=== [ projpred results 3 week ] ==============================================
plot_projped(projpred3_update[[1]])
full3_projpred_formula1<-formula_maker(c('max_dli_day_sd'), int = F)
full3_projpred_formula2<-formula_maker(c('max_dli_day_sd','vpd_sd'), int = F)
full3_projpred_formula3<-formula_maker(c('max_dli_day_sd','vpd_sd','g_water_mean'), int = F)

plot_projped(projpred3_update[[2]])
#corplot_preset(df_split_3$from_yield,vars)
from_yield3_projpred_formula1<-formula_maker(c('max_dli_day_sd'), int = F)
from_yield3_projpred_formula2<-formula_maker(c('max_dli_day_sd','g_water_mean_night'), int = F)
from_yield3_projpred_formula3<-formula_maker(c('max_dli_day_sd','g_water_mean_night', 'g_water_mean_night:max_dli_day_sd'), int = F)

plot_projped(projpred3_update[[3]])
window3_projpred_formula1<-formula_maker(c('co2_sd','g_water_mean_night', 'g_water_sd'), int = F)
window3_projpred_formula2<-formula_maker(c('co2_sd','g_water_mean_night', 'g_water_sd','co2_sd:g_water_mean_night'), int = F)

#=== [ projpred results 1 week ] ==============================================
plot_projped(projpred1_update[[1]])
full1_projpred_formula1<-formula_maker(c('max_dli_day_mean'), int = F)
full1_projpred_formula2<-formula_maker(c('max_dli_day_sd','vpd_sd','g_water_sd'), int = F)

plot_projped(projpred1_update[[2]])
from_yield1_projpred_formula1<-formula_maker(c('g_water_diff'), int = F)
from_yield1_projpred_formula2<-formula_maker(c('g_water_diff','max_dli_day_sd'), int = F)
from_yield1_projpred_formula3<-formula_maker(c('g_water_diff','max_dli_day_sd','g_water_sd'), int = F)

plot_projped(projpred1_update[[3]])
window1_projpred_formula1<-formula_maker(c('max_dli_day_mean','g_water_mean_night','co2_sd'), int = F)
window1_projpred_formula2<-formula_maker(c('max_dli_day_mean','g_water_mean_night','co2_sd','g_water_mean_night:co2_sd'), int = F)
window1_projpred_formula3<-formula_maker(c('max_dli_day_mean','g_water_mean_night','co2_sd','g_water_mean_night:co2_sd','co2_sd:max_dli_day_mean'), int = F)


