# Correlation pruning script
# visualizes correlation per dataset
library(corrplot)
#--------------------------------------------
corplot_preset<-function(df,vars, plot = T, method = NULL, grouping = F){
  if(grouping==T) {vars= c(vars,'block_idx')}
  
  df%>% 
    filter(!is.na(prod_m2)) %>%
    {if(grouping==T) group_by(.,split) else .} %>%
    {if(grouping == T) summarise(., across(all_of(vars[vars != 'block_idx']), mean)) else .} %>%
    {if(grouping==T) mutate(., block_idx = as.numeric(split)) else .} %>% 
    select(all_of({{vars}})) %>%
    cor(method='spearman') %>%
    {if(plot==T) corrplot(cor=., method={{method}}) else print(.)}
}

formula_maker<-function(vars_list, int=T){
  vars_temp<-paste(vars_list,collapse ='+')
  if(int==T){vars_temp<-paste('(',vars_temp,')^2')}
  vars_temp<-paste('prod_m2~',vars_temp)
  as.formula(vars_temp)
}


#------------------------------------------
vars<- c('co2_mean', 'co2_mean_day','co2_mean_night','co2_diff','co2_sd',
         'g_water_diff','g_water_mean','g_water_mean_day','g_water_mean_night','g_water_sd',
         'max_dli_day_mean','max_dli_day_sd',
         'temp_diff','temp_mean','temp_mean_day','temp_mean_night','temp_sd',
         'vpd_diff','vpd_mean','vpd_mean_day','vpd_mean_night','vpd_sd')


# cor plot correlation pruning 
corplot_preset(df_split_6$full, vars, method= 'number', grouping = F)
vars_trunc<- setdiff(vars, c('co2_diff','vpd_diff','g_water_diff','max_dli_day_sd','temp_mean_day','vpd_mean_day'))
corplot_preset(df_split_6$full, vars_trunc, method= 'number', grouping = F)
full6formula<-formula_maker(vars_trunc)

corplot_preset(df_split_6$from_yield, vars, method= 'number', grouping = F)
vars_trunc<- setdiff(vars, c('co2_mean_day','co2_diff','g_water_mean_day','temp_mean_day','temp_mean_night','vpd_mean_day','vpd_diff'))
corplot_preset(df_split_6$from_yield, vars_trunc, method= 'number', grouping = F)
from_yield6formula<-formula_maker(vars_trunc)

corplot_preset(df_split_6$window_6, vars, method= 'number', grouping = F)
vars_trunc<- setdiff(vars, c('co2_mean_day','co2_mean_night','co2_diff','g_water_mean_day','max_dli_day_sd','temp_mean_day','vpd_mean_day','g_water_diff','temp_mean','vpd_diff','co2_sd'))
corplot_preset(df_split_6$window_6, vars_trunc, method= 'number', grouping = F)
window6formula<-formula_maker(vars_trunc)

#----------------------------------------
corplot_preset(df_split_3$full, vars, method= 'number', grouping = F)
vars_trunc<- setdiff(vars, c('g_water_mean_day','vpd_mean_day','g_water_mean_night','g_water_diff','co2_diff'))
corplot_preset(df_split_3$full, vars_trunc, method= 'number', grouping = F)
full3formula<-formula_maker(vars_trunc)

corplot_preset(df_split_3$from_yield, vars, method= 'number', grouping = F)
vars_trunc<- setdiff(vars, c('co2_mean_day','co2_diff','g_water_mean_day','temp_mean_day','vpd_mean_day','temp_mean_night','vpd_diff','vpd_sd','co2_sd'))
corplot_preset(df_split_3$from_yield, vars_trunc, method= 'number', grouping = F)
from_yield3formula<-formula_maker(vars_trunc)

corplot_preset(df_split_3$window_6, vars, method= 'number', grouping = F)
vars_trunc<- setdiff(vars, c('co2_mean_day','g_water_mean_day','temp_mean_day','vpd_mean_day','vpd_diff','vpd_sd','co2_diff','g_water_diff'))
corplot_preset(df_split_3$window_6, vars_trunc, method= 'number', grouping = F)
window3formula<-formula_maker(vars_trunc)

#-------------------------------------------
corplot_preset(df_week_blocked$full, vars, method= 'number', grouping = F)
vars_trunc<- setdiff(vars, c('co2_mean_day','g_water_mean_night','vpd_mean_day','co2_diff','g_water_diff'))
corplot_preset(df_week_blocked$full, vars_trunc, method= 'number', grouping = F)
full1formula<-formula_maker(vars_trunc)

corplot_preset(df_week_blocked$from_yield, vars, method= 'number', grouping = F)
vars_trunc<- setdiff(vars, c('co2_mean_day','co2_diff','g_water_mean_day','co2_sd','vpd_diff','vpd_sd','vpd_mean_day','temp_mean_day'))
corplot_preset(df_week_blocked$from_yield, vars_trunc, method= 'number', grouping = F)
from_yield1formula<-formula_maker(vars_trunc)

corplot_preset(df_week_blocked$window_6, vars, method= 'number', grouping = F)
vars_trunc<- setdiff(vars, c('co2_mean_day','g_water_mean_day','temp_mean_day','vpd_mean_day','vpd_diff', 'co2_diff','g_water_diff'))
corplot_preset(df_week_blocked$window_6, vars_trunc, method= 'number', grouping = F)
window1formula<-formula_maker(vars_trunc)

list_forms<-c(full6formula, full3formula, full1formula, 
              from_yield6formula, from_yield3formula, from_yield1formula,
              window6formula, window3formula, window1formula)

for (f in list_forms){
  print(length(attr(terms(f), "term.labels")))
}


