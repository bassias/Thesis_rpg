# prior and likelihood checks using priorsense
#=== [packages ] ==========================================================
library(brms)
library(priorsense)

#=== [functions ] ==========================================================
conflict<-function(df){
  df[grepl("^b_", df$variable) & df$diagnosis == "potential prior-data conflict", ]
  
}

#=== [data loading] ==========================================================
ref_model6<-readRDS("ref_model6.rds")
ref_model3<-readRDS("ref_model3.rds")
ref_model1<-readRDS("ref_model1.rds")

#=== [prior checks] ===========================================================
# 6 week aggregates------------------------------------------------------------

# full - - - - - - -  - - -- - - - - - - - - - - - - - - - - - -  - - - - - - - 
full6<-powerscale_sensitivity(ref_model6[[1]])
full6[full6$diagnosis=='potential prior-data conflict',]
#  hs_sbal is a given
# interaction is negligible
conflict(full6)
# from yield - - - - - - -  - - -- - - - - - - - - - - - - - - - - - -  - - - -  
from_yield6<-powerscale_sensitivity(ref_model6[[2]])
from_yield6[from_yield6$diagnosis=='potential prior-data conflict',]
conflict(from_yield6)

powerscale_plot_dens(ref_model6[[2]], variable = "sdb_co2_mean:co2_mean_night")
# window - - - - - - - - -  - - -- - - - - - - - - - - - - - - - - - - - - - - - 
window6<-powerscale_sensitivity(ref_model6[[3]])
window6[window6$diagnosis=='potential prior-data conflict',]
conflict(window6)


# 3 week aggregates------------------------------------------------------------
# full - - - - - - -  - - -- - - - - - - - - - - - - - - - - - -  - - - - - - - 
full3<-powerscale_sensitivity(ref_model3[[1]])
full3[full3$diagnosis=='potential prior-data conflict',]
conflict(full3)

#  hs_sbal is a givenn 
# interaction is negiigible
# from yifull3# from yield - - - - - - -  - - -- - - - - - - - - - - - - - - - - - -  - - - -  
from_yield3<-powerscale_sensitivity(ref_model3[[2]])
from_yield3[from_yield3$diagnosis=='potential prior-data conflict',]
conflict(from_yield3)
# window - - - - - - - - -  - - -- - - - - - - - - - - - - - - - - - - - - - - - 
window3<-powerscale_sensitivity(ref_model3[[3]])
window3[window3$diagnosis=='potential prior-data conflict',]
conflict(window3)
# 1 week aggregates------------------------------------------------------------

# full - - - - - - -  - - -- - - - - - - - - - - - - - - - - - -  - - - - - - - 
full1<-powerscale_sensitivity(ref_model1[[1]])
full1[full1$diagnosis=='potential prior-data conflict',]
conflict(full1)
#  hs_sbal is a givenn 
# interaction is negiigible

# from yield - - - - - - -  - - -- - - - - - - - - - - - - - - - - - -  - - - -  
from_yield1<-powerscale_sensitivity(ref_model1[[2]])
from_yield1[from_yield1$diagnosis=='potential prior-data conflict',]
conflict(from_yield1)

# window - - - - - - - - -  - - -- - - - - - - - - - - - - - - - - - - - - - - - 
window1<-powerscale_sensitivity(ref_model1[[3]])
window1[window1$diagnosis=='potential prior-data conflict',]
conflict(window1)



#=== [ overview] ==========================================================
conflict(full6)
conflict(from_yield6)
conflict(window6)

conflict(full3)
conflict(from_yield3)
conflict(window3)

conflict(full1)
conflict(from_yield1)
conflict(window1)



