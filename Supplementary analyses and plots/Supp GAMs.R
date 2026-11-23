# Gam Supp

#Author(s): Eric Bonk, Reilly O'Connor, Matt Guzzo
#Version: 2023-06-26

year_df = data.frame(
  year = seq(min(df_jacks$year), max(df_jacks$year), 1),
  num_year = seq(1, 46, 1)
)

df_jacks = merge(df_jacks, year_df, by = "year")


#Pkgs
library(tidyverse)
library(RColorBrewer)
library(lme4)
library(lmerTest)
library(janitor)
library(knitr)  # for knitting RMarkdown
library(kableExtra)  # for making nice tables
library(janitor)  # for cleaning column names
library(broom.mixed) # for tidying up linear models
library(ggeffects)   # for plotting marginal effects
library(emmeans)     # for the joint_tests() function 
library(lme4)        # for linear mixed effects models
library(performance) # for assessing model performance
library(see)     
library(GLMMadaptive)
library(sjPlot)
library(bbmle)
library(MuMIn)
library(mgcv)
library(mgcViz)
library(easystats)
library(ggplot2)

#load data
df_jacks <- read.csv("Data/dfo_chinook_final_final.csv", header = T)
##### Code #####
# Mixed effect % of jacks
#Check distribution of data
hist(df_jacks$prop_jacks) #Negative binomial distribution
hist(log10(df_jacks$prop_jacks))
hist(sqrt(df_jacks$prop_jacks))
hist(qlogis(df_jacks$prop_jacks)) # logit transformation seems to do the trick but it needs values between 0-1, not equal to these 
hist(df_jacks$adults) # right skew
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
ggplot(df_jacks, aes(x = year, y = prop_jacks, group = location, color = location)) +
  geom_point() +
  geom_smooth(se = F)

#facet graph
ggplot(data = dat_pr, aes(x = year, y = qlog_prop_jacks, group = location, color = location)) +
  geom_point() +
  geom_smooth(se = F) +
  facet_wrap(~ location, scales = "free")

range(dat_pr$prop_jacks)
### GAM Models- Eric
# With qlog percent jacks --> DONE----
range(dat_pr$prop_jacks)
mean(dat_pr$prop_jacks)
dat_pr<-dat_pr%>% filter(!prop_jacks %in% c(NA)) #ELW 1988 no data was collected need to remove that


d2<- dat_pr%>%
  group_by(stock_code) %>%
  summarise(year= length(unique(year)))
mean(d2$year)
length(unique(d2$stock_code))
dat_pr<- dat_pr %>% filter(SmoltAge %in% c("streamtype"))
j_modI_OG <- gam(qlog_prop_jacks ~ year + te(mean_sst, by = location, bs = c('tp'), m = 3), data = dat_pr, method = 'REML', family = 'gaussian',knots=list(year=c(1971, 2016))) # Main model 
#save(j_modI, file = "J_modI.rda")


j_modI_OG$aic
gam.check(j_modI_OG) 
library(dplyr)

# Create prediction data for every location across all years,
# retaining each location's observed SST for each year
newdat <- dat_pr %>%
  ungroup() %>%
  group_by(location, year) %>%
  summarise(
    mean_sst = mean(mean_sst, na.rm = TRUE),
    .groups = "drop"
  )

# Predict on the logit scale and back-transform to proportions
newdat$pred_logit <- predict(
  j_modI_OG,
  newdata = newdat,
  type = "response"
)

newdat$pred_prop <- plogis(newdat$pred_logit)

# Calculate the annual change for each location
location_slopes <- newdat %>%
  group_by(location) %>%
  arrange(year, .by_group = TRUE) %>%
  summarise(
    slope = coef(lm(pred_prop ~ year))[2] * 100,
    .groups = "drop"
  )

# Mean annual change across locations (percentage points/year)
mean(location_slopes$slope, na.rm = TRUE)
range(location_slopes$slope)
# Standard deviation among location-specific slopes
sd(location_slopes$slope, na.rm = TRUE)
View(location_slopes)
location_slopesp<- location_slopes%>% filter(slope>0.0)
length(location_slopesp$location)
# Inspect individual location slopes
location_slopes

summary(j_modI_OG) 
library(performance)
r2(j_modI_OG)
r.squaredGLMM(j_modI_OG)
dat_pr$pred_prop_jacks<-c(j_modI_OG$linear.predictors)
s<-summary(j_modI_OG) #5/7
s<-s$p.table
s<-as.data.frame(s)
dat_pr$pred_prop_jacks2<- s$Estimate[1]+ s$Estimate[2]* dat_pr$year
s<-summary(j_modI_OG) 
sum<-s$s.table
sum<-as.data.frame(sum)
mean(sum$edf)
std.error(sum$edf)

sum_f<- sum %>% filter(`p-value`<0.05)
length(sum_f$`p-value`)

mean(sum$edf)
std.error(sum$edf)
library(plotrix)
library(readxl)
# % Jacks Plot
x<-read_xlsx("Data/Map with groups.xlsx")
x$stock_code<-x$Location
x<-subset(x, select=-c(Lat))
y<-left_join(dat_pr,x)
unique(y$Group)
P1<-ggplot(dat_pr, aes(x = year, y = qlog_prop_jacks, group = location, fill = location, color = location)) +
  geom_point(alpha=0.75, shape=21, color="black") +
  ylim(-12,4)+
  labs(y="qlog Proportion of Jacks", x="Brood Year")+
  geom_smooth(aes(y=pred_prop_jacks),color="black", alpha=0, size=1.25)+
  geom_smooth(aes(y=pred_prop_jacks), alpha=0, size=0.75)+
  
  theme_classic()+
  theme(legend.text =element_text(size = 6,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(face = "bold"))+
  guides(colour = guide_legend(title = "Location",ncol = 2))+
  guides(fill= "none")+
  theme(legend.title = element_text(size=7))+
  theme(axis.text.x = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+
  theme(axis.text.y = element_text(face="bold"))+
  geom_smooth(aes(y=pred_prop_jacks2,group=NA),color="black",size=1.5)

P1
# one year lag----

#read in files
dat<-read_xlsx("data/OUT File Export 20230311_AllStocks.xlsx")
dat_ind<-read.csv("data/CWT_Indicator_With_Modified_Lat_and_Lon_2.csv")

#remove any stock that has not had its run year yet
dat <- dat %>% filter(! run_year > 2019)

# merge to indicator data frame calculate proportion of jacks per stock and year and save df as 'dat1'
dat1 <-
  dat_ind %>%
  rename(stock_code = StockAcronym) %>%
  right_join(dat, by = "stock_code") %>%
  mutate(jack = case_when(
    SmoltAge =="oceantype" & age <= 2 ~ 1,
    SmoltAge == "oceantype" & age > 2 ~ 0,
    SmoltAge == "streamtype" & age <= 3 ~ 1,
    SmoltAge == "streamtype" & age > 3 ~ 0
  )) %>%
  group_by(stock_code, brood_year) %>% 
  summarise(
    adults = sum(`Mature Term Run`[jack == 0], na.rm = T),
    jacks = sum(`Mature Term Run`[jack == 1], na.rm = T),
    total = adults + jacks,
    prop_jacks = jacks/total
  )

# join fish data to the stock data
dat2 <-
  dat_ind %>%
  rename(stock_code = StockAcronym) %>%
  right_join(dat1, by = "stock_code") %>%
  rename(year = brood_year)

# check data quick
tibble(dat2)

# load packages
install.packages("devtools")
library(devtools)
install_github(repo = "michaelmalick/r-ersst")
library(ersst)
library(raster)


# source the code that calculated proportion of jacks
#source("Scripts/1_matt_code_prop_jacks.R")

# add sst data to fish data #
# this loads the above data into R - here I just subset out march - aug data
sst <- sst_load(1970:2022, 3:8, "./data/sst/", version = 5) 

# turns the data into a data frame
sst_df <- sst_dataframe(sst) %>%
  relocate(lat, .before = lon)

# calculate mean sst for each lat lon combo for march through aug
sst_summed <-
  sst_df %>%
  mutate(lat_lon = factor(paste(lat, lon))) %>%
  group_by(year, lat_lon) %>%
  summarise(mean_sst = mean(sst, na.rm = T),
            sd_sst = sd(sst, na.rm = T)) %>%
  separate(lat_lon, c("lat", "lon"), sep = " ") %>%
  mutate(lon = as.numeric(lon),
         lat = as.numeric(lat),
         year = as.numeric(year)) %>%
  mutate(lon = ((lon + 180) %% 360) - 180) # this rotates the longitudes from 0-360 to -180-180

# we make a new  blank data frame of all possible lon and lats by 1 deg interval using expand.grid
res_df <- expand.grid(
  lon = seq(min(sst_summed$lon), max(sst_summed$lon), 1),
  lat = seq(min(sst_summed$lat), max(sst_summed$lat), 1)
)

# split the summed sst data into a list for the loop for interpolation to 1x1 deg grid
ld <- split(sst_summed, sst_summed$year)
# create an empty data frame for results of loop
new_sst_df <- NULL

# loop  - i # out the plots but if you want to see them pop up as you run it you can remove them
for(i in 1:length(ld)) {
  df <- ld[[i]]
  year <- df$year[1]
  df <- df[,c(3, 2, 4)]
  r <- rasterFromXYZ(df)
  #plot(r, main = year)
  new <- merge(res_df, df, all.x = T)
  res_r <- rasterFromXYZ(new) # convert merged data frame to raster object
  #plot(res_r, main = year) # quick plot - terrible coverage
  rb <- resample(r, res_r, "bilinear") # interpolate original raster using the 1x1 deg raster resolution
  #plot(rb, main = year) # check plot
  res(rb) # check the resolution of new raster - 1x1 - good
  # convert new 1x1 raster to data frame for merging to our fish data
  temp_df <- as.data.frame(rb, xy=TRUE) %>%
    mutate(year = year) %>%
    rename(lon = x, lat = y) %>%
    relocate(year, .before = lon)
  new_sst_df <- rbind(new_sst_df, temp_df)
}



# need to join the jack dataset to the 1x1 sst data
dat2$year<-dat2$year+1
dat3<-
  dat2 %>%
  mutate(Lat = as.numeric(Lat),
         Long = as.numeric(Long)) %>%
  mutate(lat = floor(Lat),
         lon = ceiling(Long)) %>%
  left_join(new_sst_df)

dat3$mean_sst
dat33<- dat3 %>% filter(stock_code %in% c("KLY", "NIC", "NSF"))




#load data
df_jacks <- dat3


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

### GAM Models- Eric
# With qlog percent jacks --> DONE----
range(dat_pr$prop_jacks)
mean(dat_pr$prop_jacks)
dat_pr<-dat_pr%>% filter(!prop_jacks %in% c(NA)) #ELW 1988 no data was collected need to remove that

d2<- dat_pr%>%
  group_by(stock_code) %>%
  summarise(year= length(unique(year)))
mean(d2$year)
unique(dat_pr$stock_code)
unique(dat_pr$location)
dat_pr<- dat_pr %>% filter(SmoltAge %in% c("streamtype"))

j_modI_1year <- gam(qlog_prop_jacks ~ year + te(mean_sst, by = location, bs = c('tp'), m = 3), data = dat_pr, method = 'REML', family = 'gaussian',knots=list(year=c(1971, 2016))) # Main model 
#save(j_modI, file = "J_modI.rda")
summary(j_modI_1year ) # 2/7

j_modI_1year $aic
gam.check(j_modI_1year ) 
library(dplyr)

# Create prediction data for every location across all years,
# retaining each location's observed SST for each year
newdat <- dat_pr %>%
  ungroup() %>%
  group_by(location, year) %>%
  summarise(
    mean_sst = mean(mean_sst, na.rm = TRUE),
    .groups = "drop"
  )

# Predict on the logit scale and back-transform to proportions
newdat$pred_logit <- predict(
  j_modI_1year,
  newdata = newdat,
  type = "response"
)

newdat$pred_prop <- plogis(newdat$pred_logit)

# Calculate the annual change for each location
location_slopes <- newdat %>%
  group_by(location) %>%
  arrange(year, .by_group = TRUE) %>%
  summarise(
    slope = coef(lm(pred_prop ~ year))[2] * 100,
    .groups = "drop"
  )

# Mean annual change across locations (percentage points/year)
mean(location_slopes$slope, na.rm = TRUE)
range(location_slopes$slope)
# Standard deviation among location-specific slopes
sd(location_slopes$slope, na.rm = TRUE)
View(location_slopes)
location_slopesp<- location_slopes%>% filter(slope>0.0)
length(location_slopesp$location)
# Inspect individual location slopes
location_slopes

summary(j_modI_1year ) 
library(performance)
r2(j_modI_1year)
r.squaredGLMM(j_modI_1year)
dat_pr$pred_prop_jacks<-c(j_modI_1year$linear.predictors)
s<-summary(j_modI_1year) #5/7
s<-s$p.table
s<-as.data.frame(s)
dat_pr$pred_prop_jacks2<- s$Estimate[1]+ s$Estimate[2]* dat_pr$year
s<-summary(j_modI_1year) 
sum<-s$s.table
sum<-as.data.frame(sum)
mean(sum$edf)
std.error(sum$edf)

sum_f<- sum %>% filter(`p-value`<0.05)
length(sum_f$`p-value`)

mean(sum$edf)
std.error(sum$edf)
library(plotrix)
library(readxl)
# % Jacks Plot
x<-read_xlsx("Data/Map with groups.xlsx")
x$stock_code<-x$Location
x<-subset(x, select=-c(Lat))
y<-left_join(dat_pr,x)
unique(y$Group)
P2<-ggplot(dat_pr, aes(x = year, y = qlog_prop_jacks, group = location, fill = location, color = location)) +
  geom_point(alpha=0.75, shape=21, color="black") +
  ylim(-12,4)+
  labs(y="qlog Proportion of Jacks", x="Brood Year + 1")+
  geom_smooth(aes(y=pred_prop_jacks),color="black", alpha=0, size=1.25)+
  geom_smooth(aes(y=pred_prop_jacks), alpha=0, size=0.75)+
  
  theme_classic()+
  theme(legend.text =element_text(size = 6,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(face = "bold"))+
  guides(colour = guide_legend(title = "Location",ncol = 2))+
  guides(fill= "none")+
  theme(legend.title = element_text(size=7))+
  theme(axis.text.x = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+
  theme(axis.text.y = element_text(face="bold"))+
  geom_smooth(aes(y=pred_prop_jacks2,group=NA),color="black",size=1.5)

P1





#2 year lag----

#read in files
dat<-read_xlsx("data/OUT File Export 20230311_AllStocks.xlsx")
dat_ind<-read.csv("data/CWT_Indicator_With_Modified_Lat_and_Lon_2.csv")

#remove any stock that has not had its run year yet
dat <- dat %>% filter(! run_year > 2019)

# merge to indicator data frame calculate proportion of jacks per stock and year and save df as 'dat1'
dat1 <-
  dat_ind %>%
  rename(stock_code = StockAcronym) %>%
  right_join(dat, by = "stock_code") %>%
  mutate(jack = case_when(
    SmoltAge =="oceantype" & age <= 2 ~ 1,
    SmoltAge == "oceantype" & age > 2 ~ 0,
    SmoltAge == "streamtype" & age <= 3 ~ 1,
    SmoltAge == "streamtype" & age > 3 ~ 0
  )) %>%
  group_by(stock_code, brood_year) %>% 
  summarise(
    adults = sum(`Mature Term Run`[jack == 0], na.rm = T),
    jacks = sum(`Mature Term Run`[jack == 1], na.rm = T),
    total = adults + jacks,
    prop_jacks = jacks/total
  )

# join fish data to the stock data
dat2 <-
  dat_ind %>%
  rename(stock_code = StockAcronym) %>%
  right_join(dat1, by = "stock_code") %>%
  rename(year = brood_year)

# check data quick
tibble(dat2)

# load packages
install.packages("devtools")
library(devtools)
install_github(repo = "michaelmalick/r-ersst")
library(ersst)
library(raster)


# source the code that calculated proportion of jacks
#source("Scripts/1_matt_code_prop_jacks.R")

# add sst data to fish data #
# this loads the above data into R - here I just subset out march - aug data
sst <- sst_load(1970:2022, 3:8, "./data/sst/", version = 5) 

# turns the data into a data frame
sst_df <- sst_dataframe(sst) %>%
  relocate(lat, .before = lon)

# calculate mean sst for each lat lon combo for march through aug
sst_summed <-
  sst_df %>%
  mutate(lat_lon = factor(paste(lat, lon))) %>%
  group_by(year, lat_lon) %>%
  summarise(mean_sst = mean(sst, na.rm = T),
            sd_sst = sd(sst, na.rm = T)) %>%
  separate(lat_lon, c("lat", "lon"), sep = " ") %>%
  mutate(lon = as.numeric(lon),
         lat = as.numeric(lat),
         year = as.numeric(year)) %>%
  mutate(lon = ((lon + 180) %% 360) - 180) # this rotates the longitudes from 0-360 to -180-180

# we make a new  blank data frame of all possible lon and lats by 1 deg interval using expand.grid
res_df <- expand.grid(
  lon = seq(min(sst_summed$lon), max(sst_summed$lon), 1),
  lat = seq(min(sst_summed$lat), max(sst_summed$lat), 1)
)

# split the summed sst data into a list for the loop for interpolation to 1x1 deg grid
ld <- split(sst_summed, sst_summed$year)
# create an empty data frame for results of loop
new_sst_df <- NULL

# loop  - i # out the plots but if you want to see them pop up as you run it you can remove them
for(i in 1:length(ld)) {
  df <- ld[[i]]
  year <- df$year[1]
  df <- df[,c(3, 2, 4)]
  r <- rasterFromXYZ(df)
  #plot(r, main = year)
  new <- merge(res_df, df, all.x = T)
  res_r <- rasterFromXYZ(new) # convert merged data frame to raster object
  #plot(res_r, main = year) # quick plot - terrible coverage
  rb <- resample(r, res_r, "bilinear") # interpolate original raster using the 1x1 deg raster resolution
  #plot(rb, main = year) # check plot
  res(rb) # check the resolution of new raster - 1x1 - good
  # convert new 1x1 raster to data frame for merging to our fish data
  temp_df <- as.data.frame(rb, xy=TRUE) %>%
    mutate(year = year) %>%
    rename(lon = x, lat = y) %>%
    relocate(year, .before = lon)
  new_sst_df <- rbind(new_sst_df, temp_df)
}



# need to join the jack dataset to the 1x1 sst data
dat2$year<-dat2$year+2
dat3<-
  dat2 %>%
  mutate(Lat = as.numeric(Lat),
         Long = as.numeric(Long)) %>%
  mutate(lat = floor(Lat),
         lon = ceiling(Long)) %>%
  left_join(new_sst_df)

dat3$mean_sst
dat33<- dat3 %>% filter(stock_code %in% c("KLY", "NIC", "NSF"))




#load data
df_jacks <- dat3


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

### GAM Models- Eric
# With qlog percent jacks --> DONE----
range(dat_pr$prop_jacks)
mean(dat_pr$prop_jacks)
dat_pr<-dat_pr%>% filter(!prop_jacks %in% c(NA)) #ELW 1988 no data was collected need to remove that

d2<- dat_pr%>%
  group_by(stock_code) %>%
  summarise(year= length(unique(year)))
mean(d2$year)
unique(dat_pr$stock_code)
unique(dat_pr$location)
dat_pr<- dat_pr %>% filter(SmoltAge %in% c("streamtype"))

j_modI_2year <- gam(qlog_prop_jacks ~ year + te(mean_sst, by = location, bs = c('tp'), m = 3), data = dat_pr, method = 'REML', family = 'gaussian',knots=list(year=c(1971, 2016))) # Main model 
#save(j_modI, file = "J_modI.rda")
summary(j_modI_2year ) # 1/7

j_modI_2year  $aic
gam.check(j_modI_2year ) 
library(dplyr)

# Create prediction data for every location across all years,
# retaining each location's observed SST for each year
newdat <- dat_pr %>%
  ungroup() %>%
  group_by(location, year) %>%
  summarise(
    mean_sst = mean(mean_sst, na.rm = TRUE),
    .groups = "drop"
  )

# Predict on the logit scale and back-transform to proportions
newdat$pred_logit <- predict(
  j_modI_2year ,
  newdata = newdat,
  type = "response"
)

newdat$pred_prop <- plogis(newdat$pred_logit)

# Calculate the annual change for each location
location_slopes <- newdat %>%
  group_by(location) %>%
  arrange(year, .by_group = TRUE) %>%
  summarise(
    slope = coef(lm(pred_prop ~ year))[2] * 100,
    .groups = "drop"
  )

# Mean annual change across locations (percentage points/year)
mean(location_slopes$slope, na.rm = TRUE)
range(location_slopes$slope)
# Standard deviation among location-specific slopes
sd(location_slopes$slope, na.rm = TRUE)
View(location_slopes)
location_slopesp<- location_slopes%>% filter(slope>0.0)
length(location_slopesp$location)
# Inspect individual location slopes
location_slopes

summary(j_modI_2year ) 
library(performance)
r2(j_modI_2year )
r.squaredGLMM(j_modI_2year )
dat_pr$pred_prop_jacks<-c(j_modI_2year $linear.predictors)
s<-summary(j_modI_2year ) #5/7
s<-s$p.table
s<-as.data.frame(s)
dat_pr$pred_prop_jacks2<- s$Estimate[1]+ s$Estimate[2]* dat_pr$year
s<-summary(j_modI_2year ) 
sum<-s$s.table
sum<-as.data.frame(sum)
mean(sum$edf)
std.error(sum$edf)

sum_f<- sum %>% filter(`p-value`<0.05)
length(sum_f$`p-value`)

mean(sum$edf)
std.error(sum$edf)
library(plotrix)
library(readxl)
# % Jacks Plot
x<-read_xlsx("Data/Map with groups.xlsx")
x$stock_code<-x$Location
x<-subset(x, select=-c(Lat))
y<-left_join(dat_pr,x)
unique(y$Group)
P3<-ggplot(dat_pr, aes(x = year, y = qlog_prop_jacks, group = location, fill = location, color = location)) +
  geom_point(alpha=0.75, shape=21, color="black") +
  ylim(-12,4)+
  labs(y="qlog Proportion of Jacks", x="Brood Year + 2")+
  geom_smooth(aes(y=pred_prop_jacks),color="black", alpha=0, size=1.25)+
  geom_smooth(aes(y=pred_prop_jacks), alpha=0, size=0.75)+
  
  theme_classic()+
  theme(legend.text =element_text(size = 6,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(face = "bold"))+
  guides(colour = guide_legend(title = "Location",ncol = 2))+
  guides(fill= "none")+
  theme(legend.title = element_text(size=7))+
  theme(axis.text.x = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+
  theme(axis.text.y = element_text(face="bold"))+
  geom_smooth(aes(y=pred_prop_jacks2,group=NA),color="black",size=1.5)
library(ggpubr)
ggarrange(P1,P2,P3, nrow=1)
summary(j_modI_OG) #5/7 slope: 0.03129
summary(j_modI_1year)# 4/7 slope: 0.038681 
summary(j_modI_2year) #4/7 slope:0.033912 
k.check(j_modI_1year)
k.check(j_modI_2year)
