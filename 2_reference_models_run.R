# reference model construction 
#===[ packages ]================================================================
library(brms)
library(beepr)

#===[ functions ]===============================================================
#scale dataset
scaler<-function(df_list){
  # this function standardizes any numeric column in dataframe 
  # and ignores prod_m2 
  # thus scaling all predictors, but leaving the response untouched. 
  lapply(df_list, function(df) {
    df %>% mutate(across(where(is.numeric) & !prod_m2, scale))
  })
}


# wrapper for brms to catch errors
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

# model specification for reference
fit_model <- function(data_subset, prior, formula, prior_only=F) {
  force(data_subset); force(prior)
  retry_brms(function() {
    brm(
      formula = formula,
      data = data_subset,
      prior = prior,
      chains = 4,
      iter = 4000,
      sample_prior = if (prior_only) "only" else NULL,
      control = list(adapt_delta = 0.999),
      save_pars = save_pars(all = TRUE)
    )
  })
}

#===[ misc ]==================================================================
options(mc.cores =  4)
set.seed(4506987)

#------------------
df_split_3_scaled<-scaler(df_split_3)
df_split_6_scaled<-scaler(df_split_6)
df_week_blocked_scaled<-scaler(df_week_blocked)

#===[ 6 week yield res prior construction ]===================================
# first, multiple prior specifications were tried out-
# -on full predictor aggregation 

# ----------------------
mean(df_split_6$full$prod_m2)
sd(df_split_6$full$prod_m2)

# accodring to paper formula
# p0/(D-p0) 
# p0= expected important predictors = 5 or 6
# D = total number of predictors = 136
length(attr(terms(full6formula), "term.labels"))
(5.5/(136-5.5))
# ----------------------
# original prior as described by regularized horseshoe prior paper
priors_horse6_paper<-c(          
  prior(normal(1.07, 3*0.25), class = Intercept),
  prior(exponential(1/0.25), class = sigma),
  prior(horseshoe(par_ratio =  0.04214559), class = b)
)

# increase in local t-dgrees of freedom
priors_horse6_paper_tdf2<-c(          
  prior(normal(1.07, 3*0.25), class = Intercept),
  prior(exponential(1/0.25), class = sigma),
  prior(horseshoe(par_ratio =  0.04214559, df=2), class = b)
)

# increase in local slab shape.
priors_horse6_paper_dfslab8<-c(          
  prior(normal(1.07, 3*0.25), class = Intercept),
  prior(exponential(1/0.25), class = sigma),
  prior(horseshoe(par_ratio =  0.04214559, df_slab=8), class = b)
)
# model fit comparison --------------------------------------------------------
full6_all_vars       <- fit_model(df_split_6_scaled$full,priors_horse6_paper, full6formula)
summary(full6_all_vars)
# small ESS on non zero variables

full6_all_vars_dfslab8      <- fit_model(df_split_6_scaled$full,priors_horse6_paper_dfslab8, full6formula)
summary(full6_all_vars_dfslab8)
# adapt slab (non zero specific)

full6_all_vars_tdf2       <- fit_model(df_split_6_scaled$full,priors_horse6_paper_tdf2, full6formula)
summary(full6_all_vars_tdf2)
# per recommendation of the help page increased df by 1, decreases horseshoe shape but acceptable.

# prior for other predictor aggregations --------------------------------------
length(attr(terms(from_yield6formula), "term.labels"))
(5.5/(120-5.5))
priors_horse6_fromyield<-c(          
  prior(normal(1.07, 3*0.25), class = Intercept),
  prior(exponential(1/0.25), class = sigma),
  prior(horseshoe(par_ratio =  0.04803493, df=2), class = b)
)

length(attr(terms(window6formula), "term.labels"))
(5.5/(66-5.5))
priors_horse6_window<-c(          
  prior(normal(1.07, 3*0.25), class = Intercept),
  prior(exponential(1/0.25), class = sigma),
  prior(horseshoe(par_ratio =  0.09090909, df=2), class = b)
)

# model fitting----------------------------------------------------------------

full6_all_vars       <- full6_all_vars_tdf2
from_yield6_all_vars <- fit_model(df_split_6_scaled$from_yield,priors_horse6_fromyield, from_yield6formula)
window6_all_vars     <- fit_model(df_split_6_scaled$window_6,priors_horse6_window, window6formula)

#===[ 3 week yield res prior construction ]===================================
sd(df_split_3$full$prod_m2)
length(attr(terms(full3formula), "term.labels"))
(5.5/(153-5.5))

priors_horse3<-c(          
  prior(normal(1.07, 3*0.3), class = Intercept),
  prior(exponential(1/0.3), class = sigma),
  prior(horseshoe(par_ratio = 0.03728814), class = b)
)

priors_horse3_tfd2<-c(          
  prior(normal(1.07, 3*0.3), class = Intercept),
  prior(exponential(1/0.3), class = sigma),
  prior(horseshoe(par_ratio = 0.03728814,df=2), class = b)
)
# ----------------------------------------------------

length(attr(terms(from_yield3formula), "term.labels"))
(5.5/(91-5.5))
priors_horse3_fromyield<-c(          
  prior(normal(1.07, 3*0.3), class = Intercept),
  prior(exponential(1/0.3), class = sigma),
  prior(horseshoe(par_ratio = 0.06432749,df=2), class = b)
)

length(attr(terms(window3formula), "term.labels"))
(5.5/(105-5.5))

priors_horse3_window<-c(          
  prior(normal(1.07, 3*0.3), class = Intercept),
  prior(exponential(1/0.3), class = sigma),
  prior(horseshoe(par_ratio = 0.05527638,df=2), class = b)
)
#---------------------------------------------------------
full3_all_vars       <- fit_model(df_split_3_scaled$full,priors_horse3,full3formula)
summary(full3_all_vars)

full3_all_vars_tfd2       <- fit_model(df_split_3_scaled$full,priors_horse3_tfd2,full3formula)
summary(full3_all_vars_tfd2)

# model fitting ---------------------------------------------------------------
full3_all_vars       <- full3_all_vars_tfd2
from_yield3_all_vars <- fit_model(df_split_3_scaled$from_yield,priors_horse3_fromyield, from_yield3formula)
window3_all_vars     <- fit_model(df_split_3_scaled$window_6,priors_horse3_window, window3formula)


#===[ 1 week yield res prior construction ]===================================

sd(df_week_blocked$full$prod_m2)
length(attr(terms(full1formula), "term.labels"))
(5.5/(153-5.5))
priors_horse1<-c(          
  prior(normal(1.07, 3*0.4), class = Intercept),
  prior(exponential(1/0.4), class = sigma),
  prior(horseshoe(par_ratio = 0.03728814,df=2), class = b)
)

length(attr(terms(from_yield1formula), "term.labels"))
(5.5/(105-5.5))
priors_horse1_fromyield<-c(          
  prior(normal(1.07, 3*0.4), class = Intercept),
  prior(exponential(1/0.4), class = sigma),
  prior(horseshoe(par_ratio = 0.05527638,df=2), class = b)
)

length(attr(terms(window1formula), "term.labels"))
(5.5/(120-5.5))
priors_horse1_window<-c(          
  prior(normal(1.07, 3*0.4), class = Intercept),
  prior(exponential(1/0.4), class = sigma),
  prior(horseshoe(par_ratio = 0.04803493,df=2), class = b)
)

# model fitting ---------------------------------------------------------------
full1_all_vars       <- fit_model(df_week_blocked_scaled$full,priors_horse1,full1formula)
from_yield1_all_vars <- fit_model(df_week_blocked_scaled$from_yield,priors_horse1_fromyield,from_yield1formula)
window1_all_vars     <- fit_model(df_week_blocked_scaled$window_6,priors_horse1_window,window1formula)

#=== [model saving] ==========================================================
ref_model6<-list(full6_all_vars, from_yield6_all_vars, window6_all_vars)
saveRDS(ref_model6, "ref_model6.rds")

ref_model3<-list(full3_all_vars, from_yield3_all_vars, window3_all_vars)
saveRDS(ref_model3, "ref_model3.rds")

ref_model1<-list(full1_all_vars, from_yield1_all_vars, window1_all_vars)
saveRDS(ref_model1, "ref_model1.rds")
