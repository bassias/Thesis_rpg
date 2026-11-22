# submodel comparison 

#=== [ packages ] ==============================================
library(brms)
library(tidyverse)

#=== [ 6 week resolution comparison ] ========================================= 
# done per predictor aggregation
loo_compare(full6_projpred_1[[2]],full6_projpred_2[[2]],full6_projpred_3[[2]])
full6_projpred_1[[1]]

loo_compare(from_yield6_projpred_1[[2]],from_yield6_projpred_2[[2]],from_yield6_projpred_3[[2]])
from_yield6_projpred_1[[1]]

loo_compare(window6_projpred_1[[2]],window6_projpred_2[[2]],window6_projpred_3[[2]]) # more variables better only for window
window6_projpred_3[[1]]

#=== [ 3 week resolution comparison ] ========================================= 
loo_compare(full3_projpred_1[[2]],full3_projpred_2[[2]],full3_projpred_3[[2]])
full3_projpred_1[[1]] #w
full3_projpred_2[[1]] #w
full3_projpred_3[[1]] 
# using strict 2se full3_projpred_1 is fine
# using 1se full3_projpred_3 is best, keep both

loo_compare(from_yield3_projpred_1[[2]],from_yield3_projpred_2[[2]],from_yield3_projpred_3[[2]])
from_yield3_projpred_1[[1]] #w
from_yield3_projpred_2[[1]]
from_yield3_projpred_3[[1]] 



loo_compare(window3_projpred_1[[2]],window3_projpred_2[[2]])
window3_projpred_1[[1]] #w
window3_projpred_2[[1]]

#=== [ 1 week resolution comparison ] ========================================= 
loo_compare(full1_projpred_1[[2]],full1_projpred_2[[2]])
full1_projpred_1[[1]]
full1_projpred_2[[1]]#W

loo_compare(from_yield1_projpred_1[[2]],from_yield1_projpred_2[[2]],from_yield1_projpred_3[[2]])
from_yield1_projpred_1[[1]]#w
from_yield1_projpred_2[[1]]
from_yield1_projpred_3[[1]]

loo_compare(window1_projpred_1[[2]],window1_projpred_2[[2]],window1_projpred_3[[2]])
window1_projpred_1[[1]] #w
window1_projpred_2[[1]] #w
window1_projpred_3[[1]]

#=== [ per week predictor aggregation comparison ] ============================
loo_compare(full6_projpred_1[[2]],from_yield6_projpred_1[[2]],window6_projpred_3[[2]])
# with this, window aggregation performs worse for lozo prediction, 
# from yield or full but with only max_dli_sd

loo_compare(full3_projpred_1[[2]],full3_projpred_2[[2]],from_yield3_projpred_1[[2]],window3_projpred_1[[2]])
# window 3 projpred 1 definitely best by a wide margin

loo_compare(full1_projpred_2[[2]],from_yield1_projpred_1[[2]],window1_projpred_1[[2]])
# window 1 projpred_1


