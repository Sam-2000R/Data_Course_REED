library(tidyverse)
library(easystats)

# Question: Is higher PM2.5 associated with more asthma ER visits?

#read in all the data
df <- read_csv("./asthma_er_county_clean.csv")
glimpse(df)
#checking if it's all there
df %>% count(county)   # 132 months per county, so it's there
View(df) 

# making month and county factors because they are categorical and independent
df <- df %>%
  mutate(county = factor(county),
         month = factor(month))

# compare standard deviation and mean
df %>%
  group_by(county) %>%
  summarize(mean_pm25 = mean(avgpm25),
            sd_pm25 = sd(avgpm25),
            mean_visits = mean(asthma_ed_visits),
            sd_visits = sd(asthma_ed_visits))
#when sd is devided by mean it shows deviation of a bout 60% for pm2.5 from avg, and 20% for sd

#plotting and fitting line and error
scatter_plot <- ggplot(df, aes(
  x = avgpm25,
  y = asthma_ed_visits,
  color = county)) +
  geom_point() +
  geom_smooth(method = "lm", color = "black") +
  facet_wrap(~county, scales = "free_y") +
  labs(x = "Average PM2.5", y = "ER Visits", title = "PM2.5 Vs. ER Visits by Month")
print(scatter_plot)
#the trend has a huge error range and could be negative or positive for any county, so suggests no significance
#between 2.5 and ervisits

#checking correlation by county
df %>%
  group_by(county) %>%
  summarise(r = cor(avgpm25, asthma_ed_visits),
            p = cor.test(avgpm25, asthma_ed_visits)$p.value)
#finding the r and p value, shows that so assocaition and high p for 3, and small association and significant p value 
#for SLC for PM2.5 and er visits by month per county. So far no significance

#test some models. er are visits are counts that can't go below 0, so have to use possion.
#possion is on a log scale, in percentages.
m1 <- glm(asthma_ed_visits ~ avgpm25, data = df, family = poisson)
m2 <- glm(asthma_ed_visits ~ avgpm25 + county, data = df, family = poisson)
m3 <- glm(asthma_ed_visits ~ avgpm25 + county + month, data = df, family = poisson)
m4 <- glm(asthma_ed_visits ~ avgpm25 + county + month + year, data = df, family = poisson)

compare_performance(m1, m2, m3, m4)
#Judging from AIC, BIC, RMSE. So, m1 > m2 shows huge aic change ins AIC and BIC, which shows how well the model 
# fits the data. improvement but smaller difference in m2 > m3, and goes up m3 > m4.  RMSE is the typical miss in visits.
#so, the result shows that RMSE is high for m2, much lower for m2, and even lower for m3 and m4. Based on this, m3 is best.

# poisson assumes variance = mean, check that
#can check with the despersion ratio, which will test the real spread/poissons spread
check_overdispersion(m3)
#overdispersion detected so not reliable. It's twice 1, and low p value.

# I have to try a different model family. the negative binomial models the spread different, which models
# counts by poisson spread plus some extra. This extra accounts for other factors like sickness, heat or cold, or start of school
final <- MASS::glm.nb(asthma_ed_visits ~ avgpm25 + county + month, data = df)
summary(final)
#avgpm25          0.006211   0.001891   3.284 0.001023 ** 
# that's estimate, std error, z value, p value in order
#estimate is log of expected visits for each 1ug/m3 pm2.5
#z estimate shows how many standard erors away the estimate is from 0, 3.3 so at 99.5 percentile
# pvalue can reject the null. Null would happen by chance about once in 1000
#H0: pm 2.5 has no effect on er visits

#this functions basically just algerbra to put it in normal terms
exp(coef(final)["avgpm25"]) #the effect per 1% increase in pm 2.5 is little, so multiply by 10
exp(coef(final)["avgpm25"] * 10)
0.064*100
#for every 10units 2.5 increate 6.2% increase in er visits.

exp(confint.default(final)["avgpm25", ] * 10)   # 95% CI

# ---------------------------------------------------------------
# SCATTER PLOT #3: adjusted for county and season
# The first scatter plot looked flat because it compared dirty winter months to clean summer months.
# Here every month is compared to the typical value for the SAME county and SAME calendar month
# (a bad January vs. a normal January), so county size and season drop out.
df_adj <- df %>%
  group_by(county, month) %>%
  mutate(pm_diff = avgpm25 - mean(avgpm25),   # ug/m3 above or below typical for that county + month
         visits_pct = (asthma_ed_visits / mean(asthma_ed_visits) - 1) * 100) %>%   # % above or below typical
  ungroup()

adj_plot <- ggplot(df_adj, aes(x = pm_diff, y = visits_pct, color = county)) +
  geom_hline(yintercept = 0, color = "grey70") +
  geom_vline(xintercept = 0, color = "grey70") +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm", color = "black") +
  labs(x = "PM2.5 compared to a typical month (ug/m3)",
       y = "ER visits compared to a typical month (%)",
       title = "Adjusted for county and season: PM2.5 vs. ER visits",
       color = "County")
print(adj_plot)

# slope of that line per 10 ug/m3, should land near the model's 6%
coef(lm(visits_pct ~ pm_diff, data = df_adj))["pm_diff"] * 10

ggsave("./adjusted_scatter.png", plot = adj_plot, width = 10, height = 6, dpi = 300)


ggsave("./pm_vs_visits.png", plot = scatter_plot, width = 10, height = 6, dpi = 300)
