# # Chinook Jack Salmon - GAMs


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

j_modI <- gam(qlog_prop_jacks ~ year + te(mean_sst, by = location, bs = c('tp'), m = 3), data = dat_pr, method = 'REML', family = 'gaussian',knots=list(year=c(1971, 2016))) # Main model 
#save(j_modI, file = "J_modI.rda")


j_modI$aic
gam.check(j_modI) 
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
  j_modI,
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

summary(j_modI) 
library(performance)
r2(j_modI)
r.squaredGLMM(j_modI)
dat_pr$pred_prop_jacks<-c(j_modI$linear.predictors)
s<-summary(j_modI) 
s<-s$p.table
s<-as.data.frame(s)
dat_pr$pred_prop_jacks2<- s$Estimate[1]+ s$Estimate[2]* dat_pr$year
s<-summary(j_modI) 
sum<-s$s.table
sum<-as.data.frame(sum)
mean(sum$edf)
std.error(sum$edf)
kc<-k.check(j_modI)
kc<-as.data.frame(kc)
sum_f<- sum %>% filter(`p-value`<0.05)
length(sum_f$`p-value`)

mean(sum$edf)
std.error(sum$edf)
library(plotrix)
# % Jacks Plot
x<-read_xlsx("Data/Map with groups.xlsx")
x$stock_code<-x$Location
x<-subset(x, select=-c(Lat))
y<-left_join(dat_pr,x)
unique(y$Group)
P1<-ggplot(dat_pr, aes(x = year, y = qlog_prop_jacks, group = location, fill = location, color = location)) +
  geom_point(alpha=0.75, shape=21, color="black") +
  ylim(-12,4)+
  labs(y="qlog Proportion of Jacks", x="Year")+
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
install.packages("ggnewscale")
library(ggnewscale)
ggplot(y, aes(x = year, y = qlog_prop_jacks,  fill = location, color=location)) +
  geom_point(alpha=0.75, shape=21, color="black")+

  labs(y="qlog Proportion of Jacks", x="Year")+
  geom_smooth(aes(y=pred_prop_jacks),color="black", alpha=1, size=2, se=F, show.legend = FALSE)+
  geom_smooth(aes(y=pred_prop_jacks,color=as.factor(y$Group)), alpha=1, size=1.5, se=F, show.legend = FALSE)+

  geom_smooth(aes(y=pred_prop_jacks), alpha=0, size=0.5,  show.legend = FALSE)+
  
  theme_classic()+
  theme(legend.text =element_text(size = 6,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(face = "bold"))+
  guides(fill= guide_legend(title = "Location",ncol = 2))+
  guides(colour= "none")+
  theme(legend.title = element_text(size=7))+
  theme(axis.text.x = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+
  theme(axis.text.y = element_text(face="bold"))+
  geom_smooth(aes(y=pred_prop_jacks2,group=NA),color="black",size=1.5,  show.legend = FALSE)
?geom_smooth()
view(y)
#Adult Model----
dat_pr$log10_total_adults<-log10(dat_pr$adults)
hist((dat_pr$log10_total_adults))

A_modI <- gam(log10_total_adults~ year + te(mean_sst, bs = c('tp'), m = 1,by=location), data = dat_pr, method = 'REML',  family = 'gaussian',knots=list(year=c(1971, 2016))) #Main Model 
gam.check(A_modI) # good 
save(A_modI, file = "A_modI.rda")
gam.check(A_modI) # good 
AIC(A_modI )
summary(A_modI)

dat_pr$pred_Adult<-(A_modI$linear.predictors)
s<-summary(A_modI) 
s<-s$p.table
s<-as.data.frame(s)
dat_pr$pred_Adult2<- s$Estimate[1]+ s$Estimate[2]* dat_pr$year
range(dat_pr$pred_Adult2)

s<-summary(A_modI) 
sum<-s$s.table
sum<-as.data.frame(sum)
mean(sum$edf)
std.error(sum$edf)
kc<-k.check(A_modI)
kc<-as.data.frame(kc)
sum_f<- sum %>% filter(`p-value`<0.05)
length(sum_f$`p-value`)







# Adult Plot
P2<-ggplot(dat_pr, aes(x = year, y = log10_total_adults, group = location,fill = location, color = location)) +
  geom_point(alpha=0.75, shape=21, color="black") +
  ylim(-1,6)+
  geom_smooth(aes(y=pred_Adult,
  ), alpha=0, size=1.25, color="black")+
  geom_smooth(aes(y=pred_Adult,
  ), alpha=0, size=0.75)+
  geom_smooth(aes(y=pred_Adult2,group=NA),color='black',size=1.5)+
  theme_classic()+
  labs(y="log10(Number of Adults)", x="Year")+
  theme(legend.text =element_text(size = 6,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  guides(colour = guide_legend(title = "Location",ncol = 2))+
  guides(fill = "none")+
  theme(legend.title = element_text(size=7))+
  theme(legend.title = element_text(face = "bold"))+
  theme(axis.text.x = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+
  theme(axis.text.y = element_text(face="bold"))
P2
#Number of Jacks Model----
hist(dat_pr$jacks) #skewed
range(dat_pr$jacks)
dat_pr$log10_total_jacks<-log10(dat_pr$jacks+1)
hist((dat_pr$log10_total_jacks))

NJ_modI <- gam(log10_total_jacks~ year + te(mean_sst, by = location, bs = c('tp'), m = 3), data = dat_pr, method = 'REML', family = 'gaussian',knots=list(year=c(1971, 2016)))
save(NJ_modI, file = "NJ_modI.rda")
gam.check(NJ_modI)
summary(NJ_modI) 
AIC(NJ_modI)
dat_pr$pred_jacks<-(NJ_modI$linear.predictors)
s<-summary(NJ_modI) 
s<-s$p.table
s<-as.data.frame(s)
dat_pr$pred_jacks2<- s$Estimate[1]+ s$Estimate[2]* dat_pr$year



s<-summary(NJ_modI) 
sum<-s$s.table
sum<-as.data.frame(sum)
mean(sum$edf)
std.error(sum$edf)
kc<-k.check(NJ_modI)
kc<-as.data.frame(kc)
sum_f1<- sum %>% filter(`p-value`<0.05)
length(sum_f$`p-value`)
symdiff(rownames(sum_f), rownames(sum_f1))
library(dplyr)
dplyr::intersect(rownames(sum_f), rownames(sum_f1))
length(rownames(sum_f))
sym
# Number of Jacks Plot
P3<-ggplot(dat_pr, aes(x = year, y = log10_total_jacks, group = location, fill= location, color = location)) +
  geom_point(alpha=0.75, shape=21, color="black") +
  ylim(-1,6)+
  geom_smooth(aes(y=pred_jacks,
  ),alpha=0, size=1.25, color="black")+
  geom_smooth(aes(y=pred_jacks,
  ),alpha=0, size=0.75)+
  geom_smooth(aes(y=pred_jacks2,group=NA),color='black',size=1.5)+
  theme_classic()+
  labs(y="log10(Number of Jacks + 1)", x="Year")+
  theme(legend.text =element_text(size = 6,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(face = "bold"))+
  guides(colour = guide_legend(title = "Location",ncol = 2))+
  guides(fill = "none")+
  theme(legend.title = element_text(size=7))+
  theme(axis.text.x = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+
  theme(axis.text.y = element_text(face="bold"))
P3

# Total Model ----
hist(dat_pr$total) # Skewed
dat_pr$log10_total<-log10(dat_pr$total)
hist(dat_pr$log10_total) # good

T_modI <- gam(log10_total~ year + te(mean_sst, bs = c('ts'), m = 1, by=location), data = dat_pr, method = 'REML',  family = 'gaussian',knots=list(year=c(1971, 2016)))
gam.check(T_modI) #good
save(T_modI, file = "T_modI.rda")

AIC(T_modI)
s<-summary(T_modI) #model is significant
s<-s$p.table
s<-as.data.frame(s)
dat_pr$pred_total<-(T_modI$linear.predictors)
dat_pr$linear_prediction <- s$Estimate[1]+ s$Estimate[2]* dat_pr$year

s<-summary(T_modI) 
sum<-s$s.table
sum<-as.data.frame(sum)
mean(sum$edf)
std.error(sum$edf)
kc<-k.check(T_modI)
kc<-as.data.frame(kc)
sum_f<- sum %>% filter(`p-value`<0.05)
length(sum_f$`p-value`)





# total Plot
P4<-ggplot(dat_pr, aes(x = year, y = log10_total, group = location,fill = location, color = location)) +
  geom_point(alpha=0.75, shape=21, color="black") +
  ylim(-1,6)+
  geom_smooth(aes(y=pred_total,
  ),alpha=0, size=1.25, color="black")+
  geom_smooth(aes(y=pred_total,
  ),alpha=0, size=0.75)+
  geom_smooth(aes(y=pred_total,group=NA),color='black',size=1.5)+
  theme_classic()+
  labs(y="log10(Total Number of Chinook Salmon)", x="Year")+
  theme(legend.text =element_text(size = 6,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  guides(colour = guide_legend(title = "Location",ncol = 2))+
  guides(fill = "none")+
  theme(legend.title = element_text(size=7))+
  theme(legend.title = element_text(face = "bold"))+
  theme(axis.text.x = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+
  theme(axis.text.y = element_text(face="bold"))

P4
install.packages("ggpubr")
library(ggpubr)
ggarrange(P1,P3,P2,P4,labels = c("A", "B","C","D"), common.legend = TRUE, legend = "right",font.label = list(size=10))

