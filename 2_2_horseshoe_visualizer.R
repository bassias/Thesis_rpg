# visualizes horseshoe prior and effect of local degrees of freedom
#=== [ packages ] ==========================================================
library(ggplot2)
library(paletteer)

#=== [ simulation prep ] ===================================================
n <- 1e7
kappa <- function(df) 1 / (1 + rt(n, df)^2) 

d <- data.frame(
  kappa = c(kappa(1),kappa(2), kappa(3)),
  df    = rep(c("df = 1", 'df = 2',"df = 3"), each = n)
)

#=== [ plot ] ==============================================================
ggplot(d, aes(kappa, colour = df)) +
  geom_line(stat = "bin", aes(y = after_stat(density)),
            binwidth = 0.001, boundary = 0, pad = FALSE, linewidth = 1) +
  theme_light() +
  coord_cartesian(ylim = c(0, 5)) +
  labs(title = "Shrinkage distribution with different local degrees of freedom",
     subtitle = "Prior on κ = 1/(1+λ²) with τ = 1; 1e7 draws with λ ~ half-t(local df)",
     x = "Kappa", y = "Density")
#  scale_color_paletteer_d("MetBrewer::Archambault",direction = -1)

