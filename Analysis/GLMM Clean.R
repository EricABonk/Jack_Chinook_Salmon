library(tidyverse)
library(raster)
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
dat_pr$sm

x<-read_xlsx("Data/Map with groups.xlsx")
sites <- x %>% filter(!Location  %in% c( "Entry"))
sites <- sites %>%
  rename(location = Location)
subset_sites <- sites %>% 
  dplyr::select(location, Group)
dat<-left_join(dat_pr, subset_sites)
dat$Group<-as.factor(dat$Group)
unique(dat$location)




#GLMMs Model 1 - Random intercept ----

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
dat_pr$sm

x<-read_xlsx("Data/Map with groups.xlsx")
sites <- x %>% filter(!Location  %in% c( "Entry"))
sites <- sites %>%
  rename(location = Location)
subset_sites <- sites %>% 
  dplyr::select(location, Group)
dat<-left_join(dat_pr, subset_sites)
dat$Group<-as.factor(dat$Group)
unique(dat$location)




range(dat_pr$prop_jacks)

dat_pr<-dat_pr%>% filter(!prop_jacks %in% c(NA)) #make sure all NA's are removed incase we missed a site or something earlier 
length(unique(dat_pr$stock_code)) # confirm 35 sites 
d<-dat_pr%>%
  group_by(stock_code) %>%
  summarise(av_year = (length(unique(year))))
mean(d$av_year)  # Confirm 34.17143
range(dat_pr$year)# Confrim 1971 2016



range(dat_pr$year)# Confrim 1971 2016
range(dat_pr$prop_jacks) #confrim no NA should be 0.001 to 0.750
d<-dat_pr%>%
  group_by(year) %>%
  summarise(av_stock= (length(unique(stock_code))))


dat_pr$location <- droplevels(dat_pr$location)



range(dat_pr$jacks)




#Prop Jacks ------
year_c <- as.numeric(
  scale(dat_pr$year, center = TRUE, scale = FALSE)
)
dat_pr$year_c <- dat_pr$year - mean(dat_pr$year)
library(glmmTMB)
library(MuMIn)
library(DHARMa)
model_beta_1 <- glmmTMB(
  prop_jacks ~ year_c+ (1| location),
  data = dat_pr,
  family = beta_family(link = "logit")
)
r.squaredGLMM(model_beta_1)
summary(model_beta_1)

pred_years <- data.frame(
  year_c = range(dat_pr$year_c)
)

# Predict population-level proportions (fixed effects only)
pred_years$pred <- predict(
  model_beta_1,
  newdata = pred_years,
  type = "response",
  re.form = NA
)

# Convert to percentages
pred_years$percentage <- pred_years$pred * 100

# Calculate average annual change in percentage points
annual_change <- diff(pred_years$percentage) /
  diff(pred_years$year_c)

annual_change
unique(dat_pr$location)

coefficients(model_beta)

sim_beta <- simulateResiduals(
  fittedModel = model_beta_1,
  n = 1000
)

plot(sim_beta)
random_effects <- ranef(model_beta_1)$cond$location[, 1]
qqnorm(
  random_effects,
  main = "Normal Q-Q Plot of Location Random Effects"
)
qqline(random_effects, col = "red", lwd = 2)
pred <- expand.grid(
  year_c = seq(
    min(dat_pr$year_c, na.rm = TRUE),
    max(dat_pr$year_c, na.rm = TRUE),
    length.out = 100
  ),
  location = unique(dat_pr$location)
)

# Model 1: population-level predictions
pred$pred_model1 <- predict(
  model_beta_1,
  newdata = pred,
  type = "response",
  re.form = NA
)


mean_year <- mean(dat_pr$year, na.rm = TRUE)
P1<-ggplot(dat_pr, aes(y = prop_jacks, x = year_c + mean_year)) +
  geom_point(stat="summary")+
  stat_summary(fun.data = mean_se,  
               geom = "errorbar", color="black")+
  
  
  geom_line(
    data = pred,
    aes(
x = year_c + mean_year,
      y = pred_model1,
    ),    linewidth = 1.5,
    color = "black",show.legend = FALSE
  ) +
  labs(x= "Year", y = "Mean Proportion of Jacks") +
  theme_classic()+
  
  scale_fill_grey()+
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  guides(linetype = guide_legend(title = ""))+
  
  theme(axis.text.x = element_text(size=7,face="bold"))+
  theme(axis.text.y = element_text(size=7,face="bold"))+
  theme(axis.title = element_text(size = 7,face="bold"))
#Type of prop jack and year----
dat_pr <- dat_pr %>%
  mutate(
    SmoltAge = ifelse(
      grepl("type", SmoltAge, ignore.case = TRUE),
      str_to_title(gsub("(?i)type", " Type", SmoltAge, perl = TRUE)),
      SmoltAge
    )
  )

Ocean_type<- dat_pr %>%
  filter(SmoltAge== "Ocean Type")


model_beta_ocean <- glmmTMB(
  prop_jacks ~ year_c+ (1| location),
  data = Ocean_type,
  family = beta_family(link = "logit")
)
summary(model_beta_ocean)


sim_beta <- simulateResiduals(
  fittedModel = model_beta_ocean,
  n = 1000
)

plot(sim_beta)
random_effects <- ranef(model_beta_ocean)$cond$location[, 1]
qqnorm(
  random_effects,
  main = "Normal Q-Q Plot of Location Random Effects"
)
qqline(random_effects, col = "red", lwd = 2)

pred_years$pred <- predict(
  model_beta_ocean,
  newdata = pred_years,
  type = "response",
  re.form = NA
)

# Convert to percentages
pred_years$percentage <- pred_years$pred * 100

# Calculate average annual change in percentage points
annual_change <- diff(pred_years$percentage) /
  diff(pred_years$year_c)

annual_change #z0.06232647


pred_ocean <- expand.grid(
  year_c = seq(
    min(Ocean_type$year_c, na.rm = TRUE),
    max(Ocean_type$year_c, na.rm = TRUE),
    length.out = 100
  ),
  location = unique(Ocean_type$location)
)

# Model 1: population-level predictions
pred_ocean$model <- predict(
  model_beta_ocean,
  newdata = pred_ocean,
  type = "response",
  re.form = NA
)



Stream_type<- dat_pr %>%
  filter(SmoltAge== "Stream Type")


model_beta_stream <- glmmTMB(
  prop_jacks ~ year_c+ (1| location),
  data = Stream_type,
  family = beta_family(link = "logit")
)
summary(model_beta_stream)


sim_beta <- simulateResiduals(
  fittedModel = model_beta_stream,
  n = 1000
)

plot(sim_beta)
random_effects <- ranef(model_beta_stream)$cond$location[, 1]
qqnorm(
  random_effects,
  main = "Normal Q-Q Plot of Location Random Effects"
)
qqline(random_effects, col = "red", lwd = 2)

pred_years$pred <- predict(
  model_beta_stream,
  newdata = pred_years,
  type = "response",
  re.form = NA
)

# Convert to percentages
pred_years$percentage <- pred_years$pred * 100

# Calculate average annual change in percentage points
annual_change <- diff(pred_years$percentage) /
  diff(pred_years$year_c)

annual_change #0.1432138


pred_stream <- expand.grid(
  year_c = seq(
    min(Stream_type$year_c, na.rm = TRUE),
    max(Stream_type$year_c, na.rm = TRUE),
    length.out = 100
  ),
  location = unique(Stream_type$location)
)

# Model 1: population-level predictions
pred_stream$model <- predict(
  model_beta_stream,
  newdata = pred_stream,
  type = "response",
  re.form = NA
)

pred_ocean$SmoltAge <- "Ocean Type"
pred_stream$SmoltAge <- "Stream Type"




P2<-ggplot(dat_pr, aes(y = prop_jacks, x = year)) +
  geom_point(stat="summary")+
  stat_summary(fun.data = mean_se,  
               geom = "errorbar", color="black")+
  
  
 
  geom_line(
    data = pred_ocean,
    aes(
      x = year_c + mean_year,
      y = model,
      linetype = "Model 1: Random Intercept"
    ),    linewidth = 1.5,
    color = "black",show.legend = FALSE
  ) +
  geom_line(
    data = pred_stream,
    aes(
      x = year_c + mean_year,
      y = model,
      linetype = "Model 1: Random Intercept"
    ),    linewidth = 1.5,
    color = "black",show.legend = FALSE
  ) +
  labs(x= "Year", y = "Proportion of Jacks") +

  
  
  labs(x= "Year", y = "Mean Proportion of Jacks") +
  theme_classic()+
  
  scale_fill_grey()+
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  guides(linetype = guide_legend(title = ""))+
  
  theme(axis.text.x = element_text(size=7,face="bold"))+
  theme(axis.text.y = element_text(size=7,face="bold"))+
  theme(axis.title = element_text(size = 7,face="bold"))+facet_wrap(~ SmoltAge) 







hist(Stream_type$prop_jacks)



#Number of Jacks----
dat_pr$jacks_rounded <- round(dat_pr$jacks)
model_nb_jacks <- glmmTMB(
  jacks_rounded  ~ year_c + (1 | location),
  data = dat_pr,
  family = nbinom2(link = "log")
)
r.squaredGLMM(model_nb_jacks)
summary(model_nb_jacks)

sim_beta <- simulateResiduals(
  fittedModel = model_nb_jacks,
  n = 1000
)

# Diagnostic plots
plot(sim_beta)
random_effects <- ranef(model_nb_jacks)$cond$location[, 1]
qqnorm(
  random_effects,
  main = "Normal Q-Q Plot of Location Random Effects"
)
qqline(random_effects, col = "red", lwd = 2)
pred_years <- data.frame(
  year_c = range(dat_pr$year_c, na.rm = TRUE)
)

pred_years$pred <- predict(
  model_nb_jacks,
  newdata = pred_years,
  type = "response",
  re.form = NA
)

# Predicted number of jacks
pred_years

# Average annual change in number of jacks per year
annual_change <- diff(pred_years$pred) / diff(pred_years$year_c)

annual_change # 1.634748



pred_jacks <- expand.grid(
  year_c = seq(
    min(dat_pr$year_c, na.rm = TRUE),
    max(dat_pr$year_c, na.rm = TRUE),
    length.out = 100
  ),
  location = unique(dat_pr$location)
)

# Model 1: population-level predictions
pred_jacks$model <- predict(
  model_nb_jacks,
  newdata = pred_jacks,
  type = "response",
  re.form = NA
)

#Adult -----
dat_pr$adults_rounded <- round(dat_pr$adults)
model_nb_adults <- glmmTMB(
  adults_rounded ~ year_c + (1 | location),
  data = dat_pr,
  family = nbinom2(link = "log")
)
r.squaredGLMM(model_nb_adults)
summary(model_nb_adults)


sim_beta <- simulateResiduals(
  fittedModel = model_nb_adults,
  n = 1000
)

# Diagnostic plots
plot(sim_beta)
random_effects <- ranef( model_nb_adults)$cond$location[, 1]
qqnorm(
  random_effects,
  main = "Normal Q-Q Plot of Location Random Effects"
)
qqline(random_effects, col = "red", lwd = 2)
pred_years <- data.frame(
  year_c = range(dat_pr$year_c, na.rm = TRUE)
)

pred_years$pred <- predict(
  model_nb_adults,
  newdata = pred_years,
  type = "response",
  re.form = NA
)

# Predicted number of jacks
pred_years

# Average annual change in number of jacks per year
annual_change <- diff(pred_years$pred) / diff(pred_years$year_c)

annual_change #10.59536




pred_adults <- expand.grid(
  year_c = seq(
    min(dat_pr$year_c, na.rm = TRUE),
    max(dat_pr$year_c, na.rm = TRUE),
    length.out = 100
  ),
  location = unique(dat_pr$location)
)

# Model 1: population-level predictions
pred_adults $model <- predict(
  model_nb_adults,
  newdata = pred_adults ,
  type = "response",
  re.form = NA
)






#Total-----

dat_pr$total_rounded <- round(dat_pr$total)
model_nb_total <- glmmTMB(
  total_rounded ~ year_c + (1 | location),
  data = dat_pr,
  family = nbinom2(link = "log")
)
r.squaredGLMM(model_nb_total)

summary(model_nb_total)


sim_beta <- simulateResiduals(
  fittedModel = model_nb_total,
  n = 1000
)

# Diagnostic plots
plot(sim_beta)
random_effects <- ranef( model_nb_total)$cond$location[, 1]
qqnorm(
  random_effects,
  main = "Normal Q-Q Plot of Location Random Effects"
)
qqline(random_effects, col = "red", lwd = 2)

pred_years <- data.frame(
  year_c = range(dat_pr$year_c, na.rm = TRUE)
)

pred_years$pred <- predict(
  model_nb_total,
  newdata = pred_years,
  type = "response",
  re.form = NA
)

# Predicted number of jacks
pred_years

# Average annual change in number of jacks per year
annual_change <- diff(pred_years$pred) / diff(pred_years$year_c)

annual_change #13.20864




pred_total <- expand.grid(
  year_c = seq(
    min(dat_pr$year_c, na.rm = TRUE),
    max(dat_pr$year_c, na.rm = TRUE),
    length.out = 100
  ),
  location = unique(dat_pr$location)
)

# Model 1: population-level predictions
pred_total$model <- predict(
  model_nb_total,
  newdata = pred_total,
  type = "response",
  re.form = NA
)

dat_pr_long2 <- dat_pr %>%
  dplyr::select(adults, jacks, total,year_c,year) %>%
  tidyr::pivot_longer(
    cols = c(adults, jacks, total),
    names_to = "Type",
    values_to = "Values"
  )
dat_pr_long2 <- dat_pr_long2 %>%
  mutate(Type = str_to_sentence(Type))
pred_jacks$Type<-"Jacks"
pred_adults$Type<-"Adults"
pred_total$Type<-"Total"
P3<-ggplot(dat_pr_long2, aes(y = Values, x = year_c + mean_year, fill=Type))+
  geom_point(stat="summary", shape=21, aes(fill=Type, color=Type))+
  stat_summary(fun.data = mean_se,  
               geom = "errorbar")+
  

  # Stream Type: linear
  geom_line(
    data = pred_jacks,
    aes(
      x = year_c + mean_year,
      y = model,color=Type

    ),    linewidth = 1.5,
   ,show.legend = FALSE
  )+
  geom_line(
    data = pred_adults,
    aes(
      x = year_c + mean_year,
      y = model,color=Type

    ),    linewidth = 1.5,
    ,show.legend = FALSE
  )+
  geom_line(
    data = pred_total,
    aes(
      x = year_c + mean_year,
      y = model,color=Type

    ),    linewidth = 1.5,
    ,show.legend = FALSE
  )+
  
   
  labs(x= "Year", y = "Mean Number") +
  theme_classic()+
  scale_color_grey()+
  
  scale_fill_grey()+
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  guides(linetype = guide_legend(title = ""))+
  
  theme(axis.text.x = element_text(size=7,face="bold"))+
  theme(axis.text.y = element_text(size=7,face="bold"))+
  theme(axis.title = element_text(size = 7,face="bold"))





ggarrange(P1,P3,labels = c("A","B"), ncol=1,common.legend = FALSE, legend = "right",font.label = list(size=10))




# prop Jacks and adults-----

model_beta_adults_jacks <- glmmTMB(
  prop_jacks ~ adults + (1 | location),
  data = dat_pr,
  family = beta_family(link = "logit")
)
r.squaredGLMM(model_beta_adults_jacks)
summary(model_beta_adults_jacks )

model_beta_adults_jacks$fit$convergence
model_beta_adults_jacks$sdr$pdHess


model_beta_total_jacks <- glmmTMB(
  prop_jacks ~ total + (1 | location),
  data = dat_pr,
  family = beta_family(link = "logit")
)
summary(model_beta_total_jacks)

model_beta_total_jacks$fit$convergence
model_beta_total_jacks$sdr$pdHess



# Sum prop jacks ----
c_sum<-dat_pr%>%
  group_by(year) %>%
  summarise(Jacks = sum(jacks),
            Adults = sum(adults), 
            Total= sum(total), 
            Prop_jacks=Jacks/Total)
c_sum<-
  c_sum %>%
  mutate(Prop_jacks = case_when(
    Prop_jacks <= 0 ~ 0.001,
    Prop_jacks >=1 ~ 0.999,
    Prop_jacks > 0 & Prop_jacks  < 1 ~ Prop_jacks,
  ))

c_sum$year_c <- c_sum$year - mean(c_sum$year)
c_sum <- as.data.frame(c_sum)
model_beta_1 <- glmmTMB(
  Prop_jacks ~ year_c,
  data = c_sum,
  family = beta_family(link = "logit")
)
summary(model_beta_1)

pred_years <- data.frame(
  year_c = range(dat_pr$year_c)
)

# Predict population-level proportions (fixed effects only)
pred_years$pred <- predict(
  model_beta_1,
  newdata = pred_years,
  type = "response",
  re.form = NA
)

# Convert to percentages
pred_years$percentage <- pred_years$pred * 100

# Calculate average annual change in percentage points
annual_change <- diff(pred_years$percentage) /
  diff(pred_years$year_c)

annual_change
unique(dat_pr$location)

coefficients(model_beta_1)

sim_beta <- simulateResiduals(
  fittedModel = model_beta_1,
  n = 1000
)

plot(sim_beta)
# Jacks summed ----

c_sum<-dat_pr%>%
  group_by(year) %>%
  summarise(Jacks = sum(jacks),
            Adults = sum(adults), 
            Total= sum(total), 
            Prop_jacks=Jacks/Total)
c_sum$jacks_rounded <- round(c_sum$Jacks)
c_sum$year_c <- c_sum$year - mean(c_sum$year)
c_sum <- as.data.frame(c_sum)

model_nb_jacks <- glmmTMB(
  jacks_rounded  ~ year_c,
  data = c_sum,
  family = nbinom2(link = "log")
)
summary(model_nb_jacks)

sim_beta <- simulateResiduals(
  fittedModel = model_nb_jacks,
  n = 1000
)

# Diagnostic plots
plot(sim_beta)

pred_years <- data.frame(
  year_c = range(dat_pr$year_c, na.rm = TRUE)
)

pred_years$pred <- predict(
  model_nb_jacks,
  newdata = pred_years,
  type = "response",
  re.form = NA
)

# Predicted number of jacks
pred_years

# Average annual change in number of jacks per year
annual_change <- diff(pred_years$pred) / diff(pred_years$year_c)

annual_change 









#Model 2 Random slope and intercept-----



model_beta_2 <- glmmTMB(
  prop_jacks ~ year_c+ (year_c| location),
  data = dat_pr,
  family = beta_family(link = "logit")
)
r.squaredGLMM(model_beta_2)
summary(model_beta_2)
# Create predictions at the first and last observed years
pred_years <- data.frame(
  year_c = range(dat_pr$year_c)
)

# Predict population-level proportions (fixed effects only)
pred_years$pred <- predict(
  model_beta_2,
  newdata = pred_years,
  type = "response",
  re.form = NA
)

# Convert to percentages
pred_years$percentage <- pred_years$pred * 100

# Calculate average annual change in percentage points
annual_change <- diff(pred_years$percentage) /
  diff(pred_years$year_c)

annual_change

mean_location_change


range(location_changes$annual_change)






coefficients(model_beta_2)$location




annual_change #0.06558401


a<-coefficients(model_beta_2)

prop_jacks_glm<-data.frame(location=row.names(a$cond$location), a=c(a$cond$location$year_c))

prop_jacks_glm_a<- prop_jacks_glm %>% filter(a > 0)
length(prop_jacks_glm_a$a) #24
24/35
df_ts_slopes_pos<-df_ts_slopes %>% filter(slopes > 0)
dplyr::symdiff(df_ts_slopes_pos$stock_code, prop_jacks_glm_a$location)


a <- coefficients(model_beta_2)

prop_glm <- data.frame(
  location = rownames(a$cond$location)
)

newdat <- data.frame(
  location = rep(prop_glm$location, each = 2),
  year_c = rep(c(0, 1), times = nrow(prop_glm))
)

newdat$predicted <- predict(
  model_beta_2,
  newdata = newdat,
  type = "response",
  re.form = NULL
)

prop_glm$annual_change <-
  newdat$predicted[seq(2, nrow(newdat), by = 2)] -
  newdat$predicted[seq(1, nrow(newdat), by = 2)]

prop_glm$percent_change <- prop_glm$annual_change * 100

mean(prop_glm$percent_change)

g<-left_join(prop_glm, dat_pr)
g<-subset(g, select=c(location, percent_change, SmoltAge))
g<-unique(g)
length(g$location)
g1 <- g %>% filter(SmoltAge %in% c("oceantype"))
g1<- g1%>% filter(percent_change> 0)
mean(g1$percent_change)



g<-left_join(prop_glm, dat_pr)
g<-subset(g, select=c(location, percent_change, SmoltAge))
g<-unique(g)
length(g$location)
g1 <- g %>% filter(SmoltAge %in% c("streamtype"))
g1<- g1%>% filter(percent_change> 0)
mean(g1$percent_change)
7+18
library(emmeans)


sim_beta <- simulateResiduals(
  fittedModel = model_beta_2,
  n = 1000
)

plot(sim_beta)

re <- ranef(model_beta_2)$cond$location

qqnorm(
  re$`(Intercept)`,
  main = "Normal Q-Q Plot: Random Intercepts"
)

qqline(re$`(Intercept)`, col = "red", lwd = 2)
#Plot 
# Create prediction data
pred <- expand.grid(
  year_c = seq(
    min(dat_pr$year_c, na.rm = TRUE),
    max(dat_pr$year_c, na.rm = TRUE),
    length.out = 100
  ),
  location = unique(dat_pr$location)
)


# Model 2: location-specific predictions
pred$pred_model2 <- predict(
  model_beta_2,
  newdata = pred,
  type = "response",
  re.form = NULL
)

# Plot
library(dplyr)
library(ggplot2)

# Add Group to prediction data (assuming each location has one Group)
location_groups <- dat %>%
  dplyr::distinct(location, Group)

pred <- pred %>%
  dplyr::select(-dplyr::any_of("Group")) %>%
  dplyr::left_join(location_groups, by = "location")



pred$pred_model2_fixed <- predict(
  model_beta_2,
  newdata = pred,
  type = "response",
  re.form = NA
)

pred <- pred %>%
  arrange(Group, location) %>%
  mutate(stock_code_ordered = factor(location, levels = rev(unique(location))))
y_levels <- levels(pred $stock_code_ordered)

library(ggnewscale)

pred <- pred %>%
  arrange(Group, location) %>%
  mutate(
    stock_code_ordered = factor(location, levels = rev(unique(location)))
  )

mean_year <- mean(dat_pr$year, na.rm = TRUE)


P1<-ggplot() +
  # Group-colored lines (thick background lines)

  geom_line(
    data = pred,
    aes(
      x = year_c + mean_year,
      y = pred_model2,
      group = location,
      color = factor(Group)
    ),
    linewidth =2,
    alpha = 1,
    show.legend = FALSE
  ) +
  geom_line(
    data = pred,
    aes(
      x = year_c + mean_year,
      y = pred_model2,
      group = location,
      
    ),color="black",
    linewidth =1,
    alpha = 1,
    show.legend = FALSE
  ) +
  
  # Start a separate color scale for locations
  ggnewscale::new_scale_color() +
  
  # Location-colored lines (thin foreground lines)
  geom_line(
    data = pred,
    aes(
      x = year_c + mean_year,
      y = pred_model2,
      group = location,
      color = location
    ),
    linewidth = .75,
    alpha = 1
  ) +
  
  # Model 2: overall fixed-effects trend
  geom_line(
    data = pred,
    aes(
      x = year_c + mean_year,
      y = pred_model2_fixed,
    ),
    linewidth = 2,
    color = "black"
  ) +

  
  labs(
    x = "Year",
    y = "Proportion of Jacks",
    color = "Location"
  ) +

  theme_classic()+
  
  theme_classic()+
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  guides(linetype = guide_legend(title = ""))+
  
  theme(axis.text.x = element_text(size=7,face="bold"))+
  theme(axis.text.y = element_text(size=7,face="bold"))+
  theme(axis.title = element_text(size = 7,face="bold"))





#Jacks
dat_pr$jacks_rounded <- round(dat_pr$jacks)





model_nb_jacks <- glmmTMB(
  jacks_rounded  ~ year_c + (year_c | location),
  data = dat_pr,
  family = nbinom2(link = "log")
)
r.squaredGLMM(model_nb_jacks)
# Create predictions at the first and last observed years
summary(model_nb_jacks)
pred_years <- data.frame(
  year_c = range(dat_pr$year_c, na.rm = TRUE)
)

pred_years$pred <- predict(
  model_nb_jacks,
  newdata = pred_years,
  type = "response",
  re.form = NA
)

# Predicted number of jacks
pred_years

# Average annual change in number of jacks per year
annual_change <- diff(pred_years$pred) / diff(pred_years$year_c)

annual_change #1.611528

a<-coefficients(model_nb_jacks)

jacks_glm<-data.frame(location=row.names(a$cond$location), a=c(a$cond$location$year_c))

jacks_glm_a<- jacks_glm %>% filter(a > 0)
length(jacks_glm_a$a) #29
29/35

length(dplyr::intersect(prop_jacks_glm_a$location, jacks_glm_a$location)) #24
24/length(prop_jacks_glm_a$location)
length(dplyr::union(prop_jacks_glm_a$location, jacks_glm_a$location)) #29


24/29
24/35

f<-c(prop_jacks_glm_a$location, jacks_glm_a$location)
length(unique(f))
library(emmeans)


sim_beta <- simulateResiduals(
  fittedModel = model_nb_jacks,
  n = 1000
)

plot(sim_beta)
re <- ranef( model_nb_jacks)$cond$location

qqnorm(
  re$`(Intercept)`,
  main = "Normal Q-Q Plot: Random Intercepts"
)

qqline(re$`(Intercept)`, col = "red", lwd = 2)
#Plot 
# Create prediction data
pred <- expand.grid(
  year_c = seq(
    min(dat_pr$year_c, na.rm = TRUE),
    max(dat_pr$year_c, na.rm = TRUE),
    length.out = 100
  ),
  location = unique(dat_pr$location)
)


# Model 2: location-specific predictions
pred$pred_model2 <- predict(
  model_nb_jacks,
  newdata = pred,
  type = "response",
  re.form = NULL
)

# Plot
library(dplyr)
library(ggplot2)

# Add Group to prediction data (assuming each location has one Group)
location_groups <- dat %>%
  dplyr::distinct(location, Group)

pred <- pred %>%
  dplyr::select(-dplyr::any_of("Group")) %>%
  dplyr::left_join(location_groups, by = "location")



pred$pred_model2_fixed <- predict(
  model_nb_jacks,
  newdata = pred,
  type = "response",
  re.form = NA
)

pred <- pred %>%
  arrange(Group, location) %>%
  mutate(stock_code_ordered = factor(location, levels = rev(unique(location))))
y_levels <- levels(pred $stock_code_ordered)

library(ggnewscale)

pred <- pred %>%
  arrange(Group, location) %>%
  mutate(
    stock_code_ordered = factor(location, levels = rev(unique(location)))
  )
mean_year <- mean(dat_pr$year, na.rm = TRUE)

P2<-ggplot() +
  # Group-colored lines (thick background lines)
  
  geom_line(
    data = pred,
    aes(
      x = year_c + mean_year,
      y = pred_model2,
      group = location,
      color = factor(Group)
    ),
    linewidth =2,
    alpha = 1,
    show.legend = FALSE
  ) +
  geom_line(
    data = pred,
    aes(
      x = year_c + mean_year,
      y = pred_model2,
      group = location,
      
    ),color="black",
    linewidth =1,
    alpha = 1,
    show.legend = FALSE
  ) +
  
  # Start a separate color scale for locations
  ggnewscale::new_scale_color() +
  
  # Location-colored lines (thin foreground lines)
  geom_line(
    data = pred,
    aes(
      x = year_c + mean_year,
      y = pred_model2,
      group = location,
      color = location
    ),
    linewidth = .75,
    alpha = 1
  ) +
  
 

  
  # Model 2: overall fixed-effects trend
  geom_line(
    data = pred,
    aes(
      x = year_c + mean_year,
      y = pred_model2_fixed,
    ),
    linewidth = 2,
    color = "black"
  ) +
  
  labs(
    x = "Year",
    y = "Number of Jacks",
    color = "Location"
  ) +
  
  theme_classic()+
  

  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  guides(linetype = guide_legend(title = ""))+
  
  theme(axis.text.x = element_text(size=7,face="bold"))+
  theme(axis.text.y = element_text(size=7,face="bold"))+
  theme(axis.title = element_text(size = 7,face="bold"))


#Adult
dat_pr$adults_rounded <- round(dat_pr$adults)
plot(sim_beta)
model_nb_adults <- glmmTMB(
  adults_rounded ~ year_c + (year_c | location),
  data = dat_pr,
  family = nbinom2(link = "log")
)
r.squaredGLMM(model_nb_adults)
coefficients(model_nb )
summary(model_nb_adults)

pred_years <- data.frame(
  year_c = range(dat_pr$year_c, na.rm = TRUE)
)

pred_years$pred <- predict(
  model_nb_adults,
  newdata = pred_years,
  type = "response",
  re.form = NA
)

# Predicted number of jacks
pred_years

# Average annual change in number of jacks per year
annual_change <- diff(pred_years$pred) / diff(pred_years$year_c)

annual_change # 11.33291

a<-coefficients(model_nb_adults)

adults_glm<-data.frame(location=row.names(a$cond$location), a=c(a$cond$location$year_c))

adults_glm_a<- adults_glm%>% filter(a > 0)
length(adults_glm_a$a) #28

28/35
sim_beta <- simulateResiduals(
  fittedModel = model_nb_adults,
  n = 1000
)

# Diagnostic plots
plot(sim_beta)
re <- ranef( model_nb_adults)$cond$location

qqnorm(
  re$`(Intercept)`,
  main = "Normal Q-Q Plot: Random Intercepts"
)

qqline(re$`(Intercept)`, col = "red", lwd = 2)

#Plot 
# Create prediction data
pred <- expand.grid(
  year_c = seq(
    min(dat_pr$year_c, na.rm = TRUE),
    max(dat_pr$year_c, na.rm = TRUE),
    length.out = 100
  ),
  location = unique(dat_pr$location)
)


# Model 2: location-specific predictions
pred$pred_model2 <- predict(
  model_nb_adults ,
  newdata = pred,
  type = "response",
  re.form = NULL
)

# Plot
library(dplyr)
library(ggplot2)

# Add Group to prediction data (assuming each location has one Group)
location_groups <- dat %>%
  dplyr::distinct(location, Group)

pred <- pred %>%
  dplyr::select(-dplyr::any_of("Group")) %>%
  dplyr::left_join(location_groups, by = "location")



pred$pred_model2_fixed <- predict(
  model_nb_adults ,
  newdata = pred,
  type = "response",
  re.form = NA
)

pred <- pred %>%
  arrange(Group, location) %>%
  mutate(stock_code_ordered = factor(location, levels = rev(unique(location))))
y_levels <- levels(pred $stock_code_ordered)

library(ggnewscale)

pred <- pred %>%
  arrange(Group, location) %>%
  mutate(
    stock_code_ordered = factor(location, levels = rev(unique(location)))
  )
mean_year <- mean(dat_pr$year, na.rm = TRUE)

P3<-ggplot() +
  # Group-colored lines (thick background lines)
  
  geom_line(
    data = pred,
    aes(
      x = year_c + mean_year,
      y = pred_model2,
      group = location,
      color = factor(Group)
    ),
    linewidth =2,
    alpha = 1,
    show.legend = FALSE
  ) +
  geom_line(
    data = pred,
    aes(
      x = year_c + mean_year,
      y = pred_model2,
      group = location,
      
    ),color="black",
    linewidth =1,
    alpha = 1,
    show.legend = FALSE
  ) +
  
  # Start a separate color scale for locations
  ggnewscale::new_scale_color() +
  
  # Location-colored lines (thin foreground lines)
  geom_line(
    data = pred,
    aes(
      x = year_c + mean_year,
      y = pred_model2,
      group = location,
      color = location
    ),
    linewidth = .75,
    alpha = 1
  ) +
  

  
  
  # Model 2: overall fixed-effects trend
  geom_line(
    data = pred,
    aes(
      x = year_c + mean_year,
      y = pred_model2_fixed,
    ),
    linewidth = 2,
    color = "black"
  ) +
  
  
  labs(
    x = "Year",
    y = "Number of Adults",
    color = "Location"
  ) +
  
  theme_classic()+
  
  theme_classic()+
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  guides(linetype = guide_legend(title = ""))+
  
  theme(axis.text.x = element_text(size=7,face="bold"))+
  theme(axis.text.y = element_text(size=7,face="bold"))+
  theme(axis.title = element_text(size = 7,face="bold"))


#Total



dat_pr$total_rounded <- round(dat_pr$total)
model_nb_total <- glmmTMB(
  total_rounded ~ year_c + (year_c | location),
  data = dat_pr,
  family = nbinom2(link = "log")
)
r.squaredGLMM(model_nb_total)
summary(model_nb_total)
pred_years <- data.frame(
  year_c = range(dat_pr$year_c, na.rm = TRUE)
)

pred_years$pred <- predict(
  model_nb_total,
  newdata = pred_years,
  type = "response",
  re.form = NA
)

# Predicted number of jacks
pred_years

# Average annual change in number of jacks per year
annual_change <- diff(pred_years$pred) / diff(pred_years$year_c)

annual_change # 14.08499
a<-coefficients(model_nb_total)

total_glm<-data.frame(location=row.names(a$cond$location), a=c(a$cond$location$year_c))

total_glm_a<- total_glm%>% filter(a > 0)
length(adults_glm_a$a) #28







sim_beta <- simulateResiduals(
  fittedModel = model_nb_total,
  n = 1000
)

# Diagnostic plots
plot(sim_beta)

re <- ranef( model_nb_total)$cond$location

qqnorm(
  re$`(Intercept)`,
  main = "Normal Q-Q Plot: Random Intercepts"
)

qqline(re$`(Intercept)`, col = "red", lwd = 2)


#Plot 
# Create prediction data
pred <- expand.grid(
  year_c = seq(
    min(dat_pr$year_c, na.rm = TRUE),
    max(dat_pr$year_c, na.rm = TRUE),
    length.out = 100
  ),
  location = unique(dat_pr$location)
)


# Model 2: location-specific predictions
pred$pred_model2 <- predict(
  model_nb_total ,
  newdata = pred,
  type = "response",
  re.form = NULL
)

# Plot
library(dplyr)
library(ggplot2)

# Add Group to prediction data (assuming each location has one Group)
location_groups <- dat %>%
  dplyr::distinct(location, Group)

pred <- pred %>%
  dplyr::select(-dplyr::any_of("Group")) %>%
  dplyr::left_join(location_groups, by = "location")



pred$pred_model2_fixed <- predict(
  model_nb_total ,
  newdata = pred,
  type = "response",
  re.form = NA
)

pred <- pred %>%
  arrange(Group, location) %>%
  mutate(stock_code_ordered = factor(location, levels = rev(unique(location))))
y_levels <- levels(pred $stock_code_ordered)

library(ggnewscale)

pred <- pred %>%
  arrange(Group, location) %>%
  mutate(
    stock_code_ordered = factor(location, levels = rev(unique(location)))
  )
mean_year <- mean(dat_pr$year, na.rm = TRUE)

P4<-ggplot() +
  # Group-colored lines (thick background lines)
  
  geom_line(
    data = pred,
    aes(
      x = year_c + mean_year,
      y = pred_model2,
      group = location,
      color = factor(Group)
    ),
    linewidth =2,
    alpha = 1,
    show.legend = FALSE
  ) +
  geom_line(
    data = pred,
    aes(
      x = year_c + mean_year,
      y = pred_model2,
      group = location,
      
    ),color="black",
    linewidth =1,
    alpha = 1,
    show.legend = FALSE
  ) +
  
  # Start a separate color scale for locations
  ggnewscale::new_scale_color() +
  
  # Location-colored lines (thin foreground lines)
  geom_line(
    data = pred,
    aes(
      x = year_c + mean_year,
      y = pred_model2,
      group = location,
      color = location
    ),
    linewidth = .75,
    alpha = 1
  ) +
  
  
  
  
  # Model 2: overall fixed-effects trend
  geom_line(
    data = pred,
    aes(
      x = year_c + mean_year,
      y = pred_model2_fixed,
    ),
    linewidth = 2,
    color = "black"
  ) +
  
  
  labs(
    x = "Year",
    y = "Total Number of Chinook Salmon",
    color = "Location"
  ) +
  
  
  theme_classic()+
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  guides(linetype = guide_legend(title = ""))+
  
  theme(axis.text.x = element_text(size=7,face="bold"))+
  theme(axis.text.y = element_text(size=7,face="bold"))+
  theme(axis.title = element_text(size = 7,face="bold"))



ggarrange(P1,P2,P3, P4, 
          labels = c("A","B", "C", "D"), common.legend = TRUE, legend = "right",font.label = list(size=10))
