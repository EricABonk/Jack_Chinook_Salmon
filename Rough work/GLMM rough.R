df_jacks <- read.csv("Data/dfo_chinook_final_final.csv", header = T)



range(df_jacks$prop_jacks, na.rm = T) # we need to 'fix some of the 0 and 1s
# constrain between 0-1
df_jacks <-
  df_jacks %>%
  mutate(prop_jacks = case_when(
    prop_jacks <= 0 ~ 0.001,
    prop_jacks >=1 ~ 0.999,
    prop_jacks > 0 & prop_jacks  < 1 ~ prop_jacks,
  ))

df_jacks <- df_jacks %>% filter(! year > 2016)
range(df_jacks$prop_jacks, na.rm = T) # pretty much 0, 1, but just offset a bit
hist(qlogis(df_jacks$prop_jacks)) # looks OK
df_jacks$location <- as.factor(df_jacks$stock_code)
df_jacks$year <- as.numeric(df_jacks$year)
df_jacks <- df_jacks %>% filter(! location %in% c("SMK", "NSA", "TST", "SSA"))
df_jacks <- df_jacks %>% filter(! location %in% c("KLM", "ATN","MSH","QUE","SUM","ELW"))
dat_pr <- df_jacks %>% group_by(location) %>%
  mutate(count = n()) %>%
  filter(! count < 10)

dat_pr$qlog_prop_jacks <- qlogis(dat_pr$prop_jacks)
##### Plot Percent Jacks Over Time #####
#all together

range(dat_pr$prop_jacks)

dat_pr<-dat_pr%>% filter(!prop_jacks %in% c(NA)) #make sure all NA's are removed incase we missed a site or something earlier 
length(unique(dat_pr$stock_code)) # confirm 35 sites 
d<-dat_pr%>%
  group_by(stock_code) %>%
  summarise(av_year = (length(unique(year))))

d<-dat_pr%>%
  group_by(year) %>%
  summarise(av_stock= (length(unique(stock_code))))


mean(d$av_year) # Confirm 34.17143
range(dat_pr$year)# Confrim 1971 2016
range(dat_pr$prop_jacks) #confrim no NA should be 0.001 to 0.750
dat_pr$location <- droplevels(dat_pr$location)

dat_pr$year_c <- dat_pr$year - mean(dat_pr$year)
dat_pr$year_c<-scale(dat_pr$year, center=TRUE, scale = FALSE)
dat_pr$mean_sst_c <- dat_pr$mean_sst - mean(dat_pr$mean_sst)
range(dat_pr$jacks)
dat_pr$jacks_adj <- ifelse(
  dat_pr$jacks == 0,
  0.000001,
  dat_pr$jacks
)
hist(dat_pr$adults)
model <- glmmTMB(
  prop_jacks ~ year_c + (1 | location),
  data = dat_pr,
  family = Gamma(link = "log")
)








dat$Group

summary(model)


sim_beta <- simulateResiduals(
  fittedModel = model,
  n = 1000
)

# Diagnostic plots
plot(sim_beta)

# Formal diagnostic tests
testUniformity(sim_beta)
testDispersion(sim_beta)
testOutliers(sim_beta)
testQuantiles(sim_beta)

model_beta <- glmmTMB(
  prop_jacks ~ year_c + (year_c | location),
  data = dat_pr,
  family = beta_family(link = "logit")
)

summary(model_beta)

library(MuMIn)

r.squaredGLMM(model_beta)
model_beta2 <- glmmTMB(
  prop_jacks ~ year_c + (1| location),
  data = dat_pr,
  family = beta_family(link = "logit")
)

r.squaredGLMM(model_beta2)

# Good Prop Jack---
model_beta <- glmmTMB(
  prop_jacks ~ year_c + (1 | location),
  data = dat_pr,
  family = beta_family(link = "logit")
)

dat_pr <- dat_pr %>%
  mutate(sst_bin = floor(mean_sst / 0.10) * 0.10)



hist(log(dat_pr$mean_sst))
model_mean_sst <- glmmTMB(
  mean_sst ~ year_c + (year_c|Group),
  data = dat,
  family = gaussian
)
summary(model_mean_sst)



library(lmerTest) #LMER GOOD FOR TEMP 
model_mean_sst_RS<-lmer(mean_sst ~ year + (year|Group),
            data = dat, control=lmerControl(optimizer="bobyqa"))
model_mean_sst_RI<-lmer(mean_sst ~ year + (1|Group),
                        data = dat, control=lmerControl(optimizer="bobyqa"))
summary(model_mean_sst)
model_mean_sst
anova(model_mean_sst_RS, model_mean_sst_RI)



summary(model_mean_sst_RS)
coef_data_RI<-coefficients(model_mean_sst_RI)
coef_data_RI<-as.data.frame(coef_data_RI)

dat$pred<-predict(model_mean_sst_RI)
coef_data_RI <- data.frame(
  Group = c(1, 2, 4, 6, 7, 8, 9, 10, 11, 13, 14, 15),
  intercept = c(
    -9.682508, -9.234985, -9.218152, -9.325400,
    -9.407565, -9.378585, -9.609562, -9.566163,
    -9.828052, -11.371921, -11.580501, -12.232826
  ),
  slope = rep(0.01133161, 12)
)



ggplot(dat, aes(x=year, y=mean_sst, color=Group)) +
  geom_point(size=0, alpha=0)+
  geom_abline(
    data = coef_data_RI,
    aes(intercept = intercept, slope = slope, color=Group),
    linetype = "solid",
    linewidth = 0.8,
    alpha = 0.7
  )

  labs(x = "Theil-Sen Slope Mean SST (1970-2022)", y = "Sea Entry Point") +
  theme_classic()+
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  guides(linetype = guide_legend(title = ""))+
  theme(axis.text.x = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+
  theme(axis.text.y = element_blank())+
  theme(axis.ticks.y = element_blank())




coef(model_mean_sst)
plot_model(model_mean_sst, type= "re")

tidy(model_mean_sst)
library(broom.mixed)
library(emmeans)
tidy(model_mean_sst, effects= "ran_vals")

emtrends(model_mean_sst, ~Group, var = "year_c")
?emtrends()

x<-read_xlsx("Data/Map with groups.xlsx")
sites <- x %>% filter(!Location  %in% c( "Entry"))
sites <- sites %>%
  rename(location = Location)
subset_sites <- sites %>% 
  dplyr::select(location, Group)
dat<-left_join(dat_pr, subset_sites)
dat$Group<-as.factor(dat$Group)
unique(dat$location)


summary(model_beta)
coef(model_beta)
a<-lmer(prop_jacks~year_c *mean_sst  + (1 | location),  data = dat_pr)
cor.test(dat_pr$year, dat_pr$mean_sst)
plot(dat_pr$year, dat_pr$mean_sst)
summary(a)





model_beta_1 <- lmer(
  qlog_prop_jacks ~ year_c+ (year_c | location),
  data = dat_pr,

)
model_beta_2 <- lmer(
  qlog_prop_jacks ~ year_c+ (1 | location),
  data = dat_pr,
  
)
anova(model_beta_1,model_beta_2)
summary(model_beta_1)

fixed_slope <- fixef(model_beta_1)$cond["year_c"]

# Location-specific random slopes
random_effects <- ranef(model_beta_1)$cond$location

# Calculate total slope for each location
location_slopes <- data.frame(
  location = rownames(random_effects),
  random_slope = random_effects[, "year_c"],
  slope_logit = as.numeric(fixed_slope) +
    random_effects[, "year_c"]
)
fixef(model_beta_1)$cond["year_c"]
VarCorr(model_beta_1)

library(glmmTMB)
library(ggplot2)

library(glmmTMB)
library(ggplot2)

# Fixed effects
fixed <- fixef(model_beta_1)$cond

# Random effects with conditional variances
re <- ranef(model_beta_1, condVar = TRUE)$cond$location

# Conditional variance array
postVar <- attr(re, "condVar")

# Check dimensions (should be 2 x 2 x 35)
dim(postVar)

# Location-specific slopes and approximate 95% CIs
location_slopes <- data.frame(
  location = rownames(re),
  slope = as.numeric(fixed["year_c"]) + re[, "year_c"],
  se = sqrt(postVar[2, 2, ])
)

location_slopes$lower <- location_slopes$slope -
  1.96 * location_slopes$se

location_slopes$upper <- location_slopes$slope +
  1.96 * location_slopes$se

# Plot slopes with confidence intervals
ggplot(location_slopes,
       aes(x = reorder(location, slope), y = slope)) +
  geom_hline(
    yintercept = as.numeric(fixed["year_c"]),
    linetype = "dashed",
    color = "grey50"
  ) +
  geom_errorbar(
    aes(ymin = lower, ymax = upper),
    width = 0.2
  ) +
  geom_point(size = 2.5) +
  coord_flip() +
  labs(
    x = "Location",
    y = "Year slope (logit scale)",
    title = "Location-specific year slopes with 95% confidence intervals",
    subtitle = "Dashed line = fixed-effect year slope"
  ) +
  theme_classic()

location_slopes$lower <- location_slopes$slope -
  1.96 * location_slopes$se
location_slopes$upper <- location_slopes$slope +
  1.96 * location_slopes$se

# Plot
ggplot(location_slopes,
       aes(x = reorder(location, slope), y = slope)) +
  geom_hline(
    yintercept = as.numeric(fixed["year_c"]),
    linetype = "dashed",
    color = "grey50"
  ) +
  geom_errorbar(
    aes(ymin = lower, ymax = upper),
    width = 0.2
  ) +
  geom_point(size = 2.5) +
  coord_flip() +
  labs(
    x = "Location",
    y = "Year slope (logit scale)",
    title = "Location-specific year slopes with 95% confidence intervals",
    subtitle = "Dashed line = population-level year slope"
  ) +
  theme_classic()





location_slopes
P<-plot_model(model_beta_1, type= "re")
P + ggplot2::facet_wrap(~term, scales="free_x")


# Fixed effects
fixef(model_beta_1)$cond

# Random effects for each location
re <- ranef(model_beta_1)$cond$location

# Calculate location-specific intercepts and slopes
location_slopes <- data.frame(
  location = rownames(re),
  random_intercept = re[, "(Intercept)"],
  random_slope = re[, "year_c"]
)

location_slopes$slope <- fixef(model_beta_1)$cond["year_c"] +
  location_slopes$random_slope

location_slopes




summary(model_beta_1)
model_beta_2 <- glmmTMB(
  prop_jacks ~ year_c+ (1| location),
  data = dat_pr,
  family = beta_family(link = "logit")
)
summary(model_beta_2)
anova(model_beta_1,model_beta_2)



summary(model_beta)
(exp(0.008817) - 1) * 100
exp(0.008817)
.008856*100 #0.8856 change in log-odds
years <- seq(
  min(dat_pr$year_c, na.rm = TRUE),
  max(dat_pr$year_c, na.rm = TRUE),
  by = 1
)

predictions <- predict(
  model_beta,
  newdata = data.frame(
    year_c = years,
    location = dat_pr$location[1]
  ),
  type = "response",
  re.form = NA
)




# Annual absolute change in proportion, expressed in percentage points
annual_change_pp <- diff(predictions) * 100

# Mean annual change in percentage points per year
mean(annual_change_pp, na.rm = TRUE) # 0.0755856%

# Overall change across the study period, in percentage points
(predictions[length(predictions)] - predictions[1]) * 100

plot(dat_pr$mean_sst,dat_pr$prop_jacks)

sim_beta <- simulateResiduals(
  fittedModel = model_beta,
  n = 1000
) # 0.8012588 % change 
dat_pr$year_c
# Diagnostic plots
plot(sim_beta)

# Formal diagnostic tests
testUniformity(sim_beta)
testDispersion(sim_beta)
testOutliers(sim_beta)
testQuantiles(sim_beta)


library(ggplot2)
library(dplyr)

# Prediction data
pred_years <- data.frame(
  year = seq(
    min(dat_pr$year, na.rm = TRUE),
    max(dat_pr$year, na.rm = TRUE),
    by = 1
  )
)

pred_years$year_c <- pred_years$year - mean(dat_pr$year, na.rm = TRUE)

pred_years$predicted <- predict(
  model_beta,
  newdata = data.frame(
    year_c = pred_years$year_c,
    location = dat_pr$location[1]
  ),
  type = "response",
  re.form = NA
)

# Plot
ggplot() +
  geom_point(
    data = dat_pr,
    aes(x = year, y = prop_jacks * 100),
    alpha = 0.2
  ) +
  geom_line(
    data = pred_years,
    aes(x = year, y = predicted * 100),
    linewidth = 1.2
  ) +
  labs(
    x = "Year",
    y = "Jack proportion (%)"
  ) +
  theme_classic()




#Jacks, tweety no good, log can't be done as it removes zeros. negative binomial distribution log link is used-----

dat_pr$jacks_rounded <- round(dat_pr$jacks)
model_nb <- glmmTMB(
  jacks_rounded  ~ year_c + (1 | location),
  data = dat_pr,
  family = nbinom2(link = "log")
)
summary(model_nb)
(exp(0.023434) - 1) * 100 #2.371073
years <- seq(
  min(dat_pr$year_c, na.rm = TRUE),
  max(dat_pr$year_c, na.rm = TRUE),
  by = 1
)

predictions_nb <- predict(
  model_nb,
  newdata = data.frame(
    year_c = years,
    location = dat_pr$location[1]
  ),
  type = "response",
  re.form = NA
)

# Annual absolute change in predicted jack abundance
annual_change_jacks <- diff(predictions_nb)

# Mean annual change in predicted jacks per year # THIS IS THE IMPORTANT ONE!
mean(annual_change_jacks, na.rm = TRUE)

# Total predicted change across the study period
predictions_nb[length(predictions_nb)] - predictions_nb[1]

# Relative annual percentage change (for comparison)
mean((diff(predictions_nb) / predictions_nb[-length(predictions_nb)]) * 100,
     na.rm = TRUE)


summary(model_nb)

sim_beta <- simulateResiduals(
  fittedModel = model_nb,
  n = 1000
)

# Diagnostic plots
plot(sim_beta)

# Formal diagnostic tests
testUniformity(sim_beta)
testDispersion(sim_beta)
testOutliers(sim_beta)


#Adults-----

dat_pr$adults_rounded <- round(dat_pr$adults)
model_nb <- glmmTMB(
  adults_rounded ~ year_c + (1 | location),
  data = dat_pr,
  family = nbinom2(link = "log")
)
summary(model_nb)
(exp( 0.01522 ) - 1) * 100 #1.533641
years <- seq(
  min(dat_pr$year_c, na.rm = TRUE),
  max(dat_pr$year_c, na.rm = TRUE),
  by = 1
)

predictions_nb <- predict(
  model_nb,
  newdata = data.frame(
    year_c = years,
    location = dat_pr$location[1]
  ),
  type = "response",
  re.form = NA
)

# Annual absolute change in predicted jack abundance
annual_change_adults <- diff(predictions_nb)

# Mean annual change in predicted jacks per year # THIS IS THE IMPORTANT ONE!
mean(annual_change_adults, na.rm = TRUE)

# Total predicted change across the study period
predictions_nb[length(predictions_nb)] - predictions_nb[1]

# Relative annual percentage change (for comparison)
mean((diff(predictions_nb) / predictions_nb[-length(predictions_nb)]) * 100,
     na.rm = TRUE)



summary(model_nb)

sim_beta <- simulateResiduals(
  fittedModel = model_nb,
  n = 1000
)

# Diagnostic plots
plot(sim_beta)

# Formal diagnostic tests
testUniformity(sim_beta)
testDispersion(sim_beta)
testOutliers(sim_beta)



testQuantiles(sim_beta)


#Total----


dat_pr$total_rounded <- round(dat_pr$total)
model_nb <- glmmTMB(
  total_rounded ~ year_c + (1 | location),
  data = dat_pr,
  family = nbinom2(link = "log")
)
summary(model_nb)
(exp(  0.016369  ) - 1) * 100 #2.371073
years <- seq(
  min(dat_pr$year_c, na.rm = TRUE),
  max(dat_pr$year_c, na.rm = TRUE),
  by = 1
)

predictions_nb <- predict(
  model_nb,
  newdata = data.frame(
    year_c = years,
    location = dat_pr$location[1]
  ),
  type = "response",
  re.form = NA
)

# Annual absolute change in predicted jack abundance
annual_change_total <- diff(predictions_nb)

# Mean annual change in predicted jacks per year # THIS IS THE IMPORTANT ONE!
mean(annual_change_total, na.rm = TRUE)

# Total predicted change across the study period
predictions_nb[length(predictions_nb)] - predictions_nb[1]

# Relative annual percentage change (for comparison)
mean((diff(predictions_nb) / predictions_nb[-length(predictions_nb)]) * 100,
     na.rm = TRUE)



summary(model_nb)

sim_beta <- simulateResiduals(
  fittedModel = model_nb,
  n = 1000
)

# Diagnostic plots
plot(sim_beta)

# Formal diagnostic tests
testUniformity(sim_beta)
testDispersion(sim_beta)
testOutliers(sim_beta)



testQuantiles(sim_beta)











#Rough----


model_nb <- glmmTMB(
  jacks ~ year_c + mean_sst + (1 | location),
  data = dat_pr, family = nbinom2(link = "log")

)


# Check the rounded values
summary(dat_pr$jacks_rounded)
sum(dat_pr$jacks_rounded != floor(dat_pr$jacks_rounded), na.rm = TRUE)

dat_pr$jacks_adj <- ifelse(
  dat_pr$jacks == 0,
  0.9,
  dat_pr$jacks
)
dat_pr$jacks_rounded <- round(dat_pr$jacks_adj)
model<- glmmTMB(
  jacks_rounded ~ year_c + (1 | location),
  data = dat_pr,
  family = Gamma(link = "log")
)

summary(model)





sim_res <- simulateResiduals(
  fittedModel = model,
  n = 1000
)

# Diagnostic plots
plot(sim_res)

# Formal tests
testUniformity(sim_res)
testDispersion(sim_res)
testOutliers(sim_res)
testQuantiles(sim_res)


plotResiduals(sim_res, form = dat_pr$year_c)
plotResiduals(sim_res)





summary(dat_pr$jacks)
model_tweedie <- glmmTMB(
  jacks ~ year_c  + (1 | location),
  data = dat_pr,
  family = tweedie(link = "log")
)

summary(model_tweedie)


sim_tweedie <- simulateResiduals(
  fittedModel = model_nb,
  n = 1000
)

plot(sim_tweedie)

testUniformity(sim_tweedie)
testDispersion(sim_tweedie)
testOutliers(sim_tweedie)
testQuantiles(sim_tweedie)







sim_res <- simulateResiduals(
  fittedModel = model,
  n = 1000
)

# Diagnostic plots
plot(sim_res)

# Formal tests
testUniformity(sim_res)
testDispersion(sim_res)
testOutliers(sim_res)
testQuantiles(sim_res)

testCategorical(sim_res, catPred = dat_pr$location)




dat_pr<-dat_pr%>% filter(year>=1978)

d<-dat_pr%>%
  group_by(year) %>%
  summarise(jacks = mean(jacks))
s<-lm(d$jacks~d$year)

summary(s)
