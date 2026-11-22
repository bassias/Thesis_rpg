# posterior predictive checks
#=== [data loading] ==========================================================
ref_model6<-readRDS('ref_model6.rds')
ref_model3<-readRDS('ref_model3.rds')
ref_model1<-readRDS('ref_model1.rds')

#=== [functions] =============================================================
# function for easy plotting
plotter <- function(ref_list, type='scatter_avg') {
  lapply(ref_list, pp_check, type = type)
}

#=== [ppc checks] ============================================================
# scatter avg for model fit
plotter(ref_model6)
plotter(ref_model3)
plotter(ref_model1)
#----------------------------
#  residual scatter plot for checking residual structure 
plotter(ref_model6,'error_scatter_avg')
plotter(ref_model3,'error_scatter_avg')
plotter(ref_model1,'error_scatter_avg')
