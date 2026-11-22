# running submodels with weakly informed priors

#=== [ packages ] ==============================================
library(brms)
library(dplyr)
library(beepr)

#=== [ functions ] ==============================================
# wrapper to retry fitting after potential (memory) error
retry_brms <- function(model_fn, max_attempts = 5) {
  attempt <- 1
  success <- FALSE
  model_fit <- NULL
  
  while (!success && attempt <= max_attempts) {
    cat(sprintf("\n--- Starting Attempt %d ---\n", attempt))
    
    model_fit <- tryCatch({
      res <- model_fn()
      success <- TRUE
      res
    }, interrupt = function(i) {
      message("\nExecution stopped")
      stop()
    },
    error = function(e) {
      beep(2)
      print(e)
      return(NULL)
    })
    
    if (!success) {
      attempt <- attempt + 1
      Sys.sleep(2)
    } else {
      beep(5)
      cat(sprintf("--- Success on Attempt %d! ---\n\n", attempt))
    }
  }
  return(model_fit)
}

# wrapper for easy model fitting with default chains, cores, iterations
fit_model <- function(data_subset, prior, formula) {
  force(data_subset); force(prior)
  retry_brms(function() {
    brm(
      formula = formula,
      data = data_subset,
      prior = prior,
      chains = 4,
      cores = 4,
      iter = 2000,
      control = list(adapt_delta = 0.95),
      save_pars = save_pars(all = TRUE)
    )
  })
}

# wrapper to fit model and directly check predictive performance using 
# leave-one-zone-out cross validation 
fit_and_fold<-function(data_subset, prior, formula,zones_vec){
  model<-fit_model(data_subset,prior,formula)
  kfold_res<-kfold(model, folds = zones_vec, save_fits = T, chains=2, cores=10)
  list(model,kfold_res)
}

#=== [zone vector] ==========================================================
# get zone vector for kfold specification
zones6<-df_split_6_scaled$full %>% filter(!is.na(prod_m2) & !is.na(split)) %>% mutate(zones= as.numeric(zones)) %>% pull(zones)
zones3<-df_split_3_scaled$full %>% filter(!is.na(prod_m2) & !is.na(split)) %>% mutate(zones= as.numeric(zones))%>% pull(zones)
zones1<-df_week_blocked_scaled$full %>% filter(!is.na(prod_m2) & !is.na(split)) %>% mutate(zones= as.numeric(zones))%>% pull(zones)




#=== [prior specificaion ] ==================================================
sd(df_split_6_scaled$full$prod_m2)
sd(df_split_3_scaled$full$prod_m2)
sd(df_week_blocked_scaled$full$prod_m2)

priors_coeff6<-c(          
  prior(normal(1.07, 3*0.25), class = Intercept),
  prior(exponential(1/0.25), class = sigma),
  prior(normal(1.07, 3*0.25), class = b)
)

priors_coeff3<-c(          
  prior(normal(1.07, 3*0.3), class = Intercept),
  prior(exponential(1/0.3), class = sigma),
  prior(normal(1.07, 3*0.3), class = b)
)

priors_coeff1<-c(          
  prior(normal(1.07, 3*0.4), class = Intercept),
  prior(exponential(1/0.4), class = sigma),
  prior(normal(1.07, 3*0.4), class = b)
)

#=== [ submodel runnin ] =====================================================
set.seed(4506987)
full6_projpred_1       <- fit_and_fold(df_split_6_scaled$full,prior = priors_coeff6, formula = rest6_projpred_formula1, zones_vec = zones6)
full6_projpred_2       <- fit_and_fold(df_split_6_scaled$full,prior = priors_coeff6, formula = rest6_projpred_formula2, zones_vec = zones6)
full6_projpred_3       <- fit_and_fold(df_split_6_scaled$full,prior = priors_coeff6, formula = rest6_projpred_formula3, zones_vec = zones6)

full6_projpred_res<- list(full6_projpred_1,full6_projpred_2,full6_projpred_3)
saveRDS(full6_projpred_res, "full6_projpred_res_new.rds")

from_yield6_projpred_1 <- fit_and_fold(df_split_6_scaled$from_yield,prior = priors_coeff6, formula = rest6_projpred_formula1, zones_vec = zones6)
from_yield6_projpred_2 <- fit_and_fold(df_split_6_scaled$from_yield,prior = priors_coeff6, formula = rest6_projpred_formula2, zones_vec = zones6)
from_yield6_projpred_3 <- fit_and_fold(df_split_6_scaled$from_yield,prior = priors_coeff6, formula = rest6_projpred_formula3, zones_vec = zones6)
from_yield6_projpred_res<- list(from_yield6_projpred_1,from_yield6_projpred_2,from_yield6_projpred_3)
saveRDS(from_yield6_projpred_res, "from_yield6_projpred_res_new.rds")


window6_projpred_1     <- fit_and_fold(df_split_6_scaled$window,prior = priors_coeff6, formula = rest6_projpred_formula1, zones_vec = zones6)
window6_projpred_2     <- fit_and_fold(df_split_6_scaled$window,prior = priors_coeff6, formula = rest6_projpred_formula2, zones_vec = zones6)
window6_projpred_3     <- fit_and_fold(df_split_6_scaled$window,prior = priors_coeff6, formula = rest6_projpred_formula3, zones_vec = zones6)
window6_projpred_res<- list(window6_projpred_1,window6_projpred_2,window6_projpred_3)
saveRDS(window6_projpred_res, "window6_projpred_res_new.rds")
#---------

full3_projpred_1       <- fit_and_fold(df_split_3_scaled$full,prior = priors_coeff3, formula = full3_projpred_formula1, zones_vec = zones3)
full3_projpred_2       <- fit_and_fold(df_split_3_scaled$full,prior = priors_coeff3, formula = full3_projpred_formula2, zones_vec = zones3)
full3_projpred_3       <- fit_and_fold(df_split_3_scaled$full,prior = priors_coeff3, formula = full3_projpred_formula3, zones_vec = zones3)
full3_projpred_res<- list(full3_projpred_1,full3_projpred_2,full3_projpred_3)
saveRDS(full3_projpred_res, "full3_projpred_res_new.rds")

from_yield3_projpred_1 <- fit_and_fold(df_split_3_scaled$from_yield,prior = priors_coeff3, formula = from_yield3_projpred_formula1, zones_vec = zones3)
from_yield3_projpred_2 <- fit_and_fold(df_split_3_scaled$from_yield,prior = priors_coeff3, formula = from_yield3_projpred_formula2, zones_vec = zones3)
from_yield3_projpred_3 <- fit_and_fold(df_split_3_scaled$from_yield,prior = priors_coeff3, formula = from_yield3_projpred_formula3, zones_vec = zones3)
from_yield3_projpred_res<- list(from_yield3_projpred_1,from_yield3_projpred_2,from_yield3_projpred_3)
saveRDS(from_yield3_projpred_res, "from_yield3_projpred_res_new.rds")

from_yield_projpred3<-fit_model(df_split_3_scaled$from_yield,prior = priors_coeff3, formula = from_yield3_projpred_formula3)

window3_projpred_1     <- fit_and_fold(df_split_3_scaled$window,prior = priors_coeff3, formula = window3_projpred_formula1, zones_vec = zones3)
window3_projpred_2     <- fit_and_fold(df_split_3_scaled$window,prior = priors_coeff3, formula = window3_projpred_formula2, zones_vec = zones3)
window3_projpred_res<- list(window3_projpred_1,window3_projpred_2)
saveRDS(window3_projpred_res, "window3_projpred_res_new.rds")
#-----------

full1_projpred_1       <- fit_and_fold(df_week_blocked_scaled$full,prior = priors_coeff1, formula = full1_projpred_formula1, zones_vec = zones1)
full1_projpred_2       <- fit_and_fold(df_week_blocked_scaled$full,prior = priors_coeff1, formula = full1_projpred_formula2, zones_vec = zones1)
full1_projpred_res<- list(full1_projpred_1,full1_projpred_2)
saveRDS(full1_projpred_res, "full1_projpred_res_new.rds")

from_yield1_projpred_1 <- fit_and_fold(df_week_blocked_scaled$from_yield,prior = priors_coeff1, formula = from_yield1_projpred_formula1, zones_vec = zones1)
from_yield1_projpred_2 <- fit_and_fold(df_week_blocked_scaled$from_yield,prior = priors_coeff1, formula = from_yield1_projpred_formula2, zones_vec = zones1)
from_yield1_projpred_3 <- fit_and_fold(df_week_blocked_scaled$from_yield,prior = priors_coeff1, formula = from_yield1_projpred_formula3, zones_vec = zones1)
from_yield1_projpred_res<- list(from_yield1_projpred_1,from_yield1_projpred_2,from_yield1_projpred_3)
saveRDS(from_yield1_projpred_res, "from_yield1_projpred_res_new.rds")

window1_projpred_1     <- fit_and_fold(df_week_blocked_scaled$window,prior = priors_coeff1, formula = window1_projpred_formula1, zones_vec = zones1)
window1_projpred_2     <- fit_and_fold(df_week_blocked_scaled$window,prior = priors_coeff1, formula = window1_projpred_formula2, zones_vec = zones1)
window1_projpred_3     <- fit_and_fold(df_week_blocked_scaled$window,prior = priors_coeff1, formula = window1_projpred_formula3, zones_vec = zones1)
window1_projpred_res<- list(window1_projpred_1,window1_projpred_2,window1_projpred_3)
saveRDS(window1_projpred_res, "window1_projpred_res_new.rds")


#=== [ intercept model ] ======================================================
# for model comparison
resolution6_intercept<-fit_and_fold(df_split_6_scaled$full,
                                    prior = c(prior(normal(1.07, 3*0.3), class = Intercept),
                                              prior(exponential(1/0.25), class = sigma)),
                                    formula = as.formula(prod_m2~1),
                                    zones_vec = zones6)

resolution3_intercept<-fit_and_fold(df_split_3_scaled$window_6,
                                    prior = c(prior(normal(1.07, 3*0.3), class = Intercept),
                                              prior(exponential(1/0.3), class = sigma)),
                                    formula = as.formula(prod_m2~1),
                                    zones_vec = zones3)

resolution3_intercept_zonesrf<-fit_and_fold(df_split_3_scaled$window_6,
                                    prior = c(prior(normal(1.07, 3*0.3), class = Intercept),
                                              prior(exponential(1/0.3), class = sigma)),
                                    formula = as.formula(prod_m2~1 + (1|zones)),
                                    zones_vec = folds) #folds from fold maker

resolution3_intercept_zones<-fit_and_fold(df_split_3_scaled$window_6,
                                            prior = c(prior(normal(1.07, 3*0.3), class = Intercept),
                                                      prior(exponential(1/0.3), class = sigma)),
                                            formula = as.formula(prod_m2~1+zones),
                                            zones_vec = folds)



resolution1_intercept<-fit_and_fold(df_week_blocked_scaled$window_6,
                                    prior = c(prior(normal(1.07, 3*0.3), class = Intercept),
                                              prior(exponential(1/0.4), class = sigma)),
                                    formula = as.formula(prod_m2~1),
                                    zones_vec = zones1)

# adding model names to lists of submodels (for kfold objects)
# if this is not run, when running kfold comparison it makes the models compared
# unidentifiable
model_names <- c("full6_projpred_1", "full6_projpred_2","full6_projpred_3",
                 "from_yield6_projpred_1","from_yield6_projpred_2","from_yield6_projpred_3",
                 "window6_projpred_1","window6_projpred_2","window6_projpred_3",
                 "full3_projpred_1","full3_projpred_2","full3_projpred_3",
                 "from_yield3_projpred_1","from_yield3_projpred_2","from_yield3_projpred_3",
                 "window3_projpred_1","window3_projpred_2",
                 'full1_projpred_1','full1_projpred_2',
                 'from_yield1_projpred_1','from_yield1_projpred_2','from_yield1_projpred_3',
                 'window1_projpred_1','window1_projpred_2','window1_projpred_3',
                 'resolution1_intercept','resolution3_intercept','resolution6_intercept',
                 'resolution3_intercept_zones','resolution3_intercept_zonesrf')

for (nm in model_names) {
  if (exists(nm)) {
    obj <- get(nm)
    if (!is.null(obj[[2]])) {
      attr(obj[[2]], "model_name") <- nm
      assign(nm, obj)
    }
  }
  

}
