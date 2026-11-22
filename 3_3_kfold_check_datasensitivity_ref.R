pixelfolds<-readRDS('spaticalcheck3.rds')
kfp <- kfold_predict(pixelfolds[[1]])
kfp <- kfold_predict(kfold_yield3_all_vars_raw)

pit_vals <- sapply(seq_along(kfp$y), function(i) {
  mean(kfp$yrep[, i] <= kfp$y[i])
})
pit_vals


hist(pit_vals)



df2<-df_split_3_scaled$from_yield
df2$pit<-pit_vals
df2$folds<-folds

ggplot(df2, aes(pit)) +
  geom_histogram(bins = 15) +
  facet_wrap(~folds) +
  geom_hline(yintercept = nrow(df2)/n_distinct(df2$folds)/20, linetype = "dashed", color='red') +
  theme_gray() +
  labs(title='PIT value distribution per fold')


pit_summary <- df2 %>%
  group_by(pixel_nr) %>%
  summarize(mean_pit = mean(pit), n = n())

ggplot(pit_summary, aes(x = pixel_nr, y = mean_pit)) +
  geom_point() +
  geom_hline(yintercept = 0.5, linetype = "dashed") +
  ylim(0, 1)

# ==========================================
kfp <- kfold_predict(kfold_yield1_all_vars_raw)

pit_vals <- sapply(seq_along(kfp$y), function(i) {
  mean(kfp$yrep[, i] <= kfp$y[i])
})


df3<-df_week_blocked_scaled$from_yield
df3$pit<-pit_vals
df3$folds<-folds

ggplot(df3, aes(pit)) +
  geom_histogram(bins = 15) +
  facet_wrap(~folds) +
#  geom_hline(yintercept = nrow(df3)/n_distinct(df3$folds)/20, linetype = "dashed", color='red') +
  theme_gray() +
  labs(title='PIT value distribution per fold')
