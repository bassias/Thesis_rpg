# Running projection predictive variable selection 
# using leave-one-zone-out cross validation 
#=== [ packages ] ==========================================================
library(projpred)

#=== [ functions ] ==========================================================
# function to easily run projective prediction 
# note, this takes long to run!
cv_varsel_zones <- function(df_list_same_split, zones) {
  intermediate <- lapply(df_list_same_split, function(ref) {
    run_cvfun(ref, folds = zones)
  })
  
  res <- Map(function(ref_model, cv_fit) {
    cv_varsel(ref_model, 
              cv_method = "kfold",
              cvfits = cv_fit,
              nterms_max = 20,
              method = 'forward',
              refit_prj=FALSE)
  }, df_list_same_split, intermediate)
  
  names(res) <- NULL 
  res$intermediate <- intermediate
  return(res)
}

# --- dataset scaler -------------------------
scaler<-function(df_list){
  lapply(df_list, function(df) {
    df %>% mutate(across(where(is.numeric) & !prod_m2, scale))
  })
}


#=== [data loading] ==========================================================
ref_model6<-readRDS("ref_model6.rds")
ref_model3<-readRDS("ref_model3.rds")
ref_model1<-readRDS("ref_model1.rds")

df_split_3_scaled<-scaler(df_split_3)
df_split_6_scaled<-scaler(df_split_6)
df_week_blocked_scaled<-scaler(df_week_blocked)

#=== [zone vector] ==========================================================
# get zone vector for kfold specification
zones6<-df_split_6_scaled$full %>% filter(!is.na(prod_m2) & !is.na(split)) %>% mutate(zones= as.numeric(zones)) %>% pull(zones)
zones3<-df_split_3_scaled$full %>% filter(!is.na(prod_m2) & !is.na(split)) %>% mutate(zones= as.numeric(zones))%>% pull(zones)
zones1<-df_week_blocked_scaled$full %>% filter(!is.na(prod_m2) & !is.na(split)) %>% mutate(zones= as.numeric(zones),)%>% pull(zones)

#=== [run] ==================================================================
options(future.globals.maxSize = 1000 * 1024^2)
projpred6_update<-cv_varsel_zones(ref_model6,zones6)
saveRDS(projpred6_update, "projpred6_update.rds")
plot(projpred6_update[[1]])
plot(projpred6_update[[2]])
plot(projpred6_update[[3]])


options(future.globals.maxSize = 1000 * 1024^2)
projpred3_update<-cv_varsel_zones(ref_model3,zones3)
saveRDS(projpred3_update, "projpred3_update.rds")
plot(projpred3_update[[1]])
plot(projpred3_update[[2]])
plot(projpred3_update[[3]])


options(future.globals.maxSize = 1000 * 1024^2)
projpred1_update<-cv_varsel_zones(ref_model1,zones1)
saveRDS(projpred1_update, "projpred1_update.rds")
plot(projpred1_update[[1]])
plot(projpred1_update[[2]])
plot(projpred1_update[[3]])



