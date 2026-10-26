#Note: Need dat_pr from gamm script to run this 
library(lme4)
year_df = data.frame(
  year = seq(min(dat_pr$year), max(dat_pr$year), 1),
  num_year = seq(1, 46, 1)
)

dat_pr = merge(dat_pr, year_df, by = "year")
# by location
dat_pr$num_year
dat_pr$z<-((dat_pr$qlog_prop_jacks+1)^(1/3))

model <- lmer(qlog_prop_jacks~scale(year)+ (scale(year)| location), data = dat_pr)
summary(model)
library(car)
a<-Anova(model)
summary(a)



model_fit <- mblm(qlog_prop_jacks ~ year,
                  repeated = F, data =
                    dat_pr)
range(dat_pr$prop_jacks)
f<-dat_pr %>%
  group_by(location) %>%
  summarise(range= range(prop_jacks))
hist(dat_pr2$qlog_prop_jacks)
library(tidyverse)
library()
dat_pr2<- dat_pr%>% filter(!location %in% c("KLM"))
dat_pr$prop_jacks
model <- lmer(qlog_prop_jacks~ scale(year) + (scale(year)|location), data = dat_pr2)
m<-summary(model)
(m)

confint(model)

c<-coef(model)

c<-as.data.frame(c$location)
c$slope<-c$year

c$location<-sort(unique(dat_pr$location))
c$upper<-c(c$slope+3.067e-03)
c$lower<-c(c$slope- 3.067e-03)
# Forest plot 

mean_value<-mean(c$slope)

totalplot<-ggplot(c, aes(y = location, x = slope)) +
  geom_point(size = 1) +
  geom_errorbarh(aes(xmin = lower, xmax = upper), height = 0.2) +
  geom_vline(xintercept = mean_value, linetype = "dashed", color = "red")+
  labs(x = "Slope", y = "Location") +
  theme_classic()+
  theme(legend.text =element_text(size = 6,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 6,face = "bold"))+
  guides(colour = guide_legend(title = "Method",ncol = 1))+
  theme(axis.text.x = element_text(size=6,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+
  theme(axis.text.y = element_text(size=6,face="bold"))

totalplot














confint(c)
?confint()
# By group
library(readxl)
x<-read_xlsx("Data/Map with groups.xlsx")
x$location<-x$Location
x<-subset(x, select=c(Group, location))

z<-merge(dat_pr,x)

model <- lmer(mean_sst~ year + (1 | location), data = z)
m<-summary(model)
m
dat_pr$location



fixef(model)
# Plot the predicted values against one of the predictor variables
# For example, let's plot 'year' against 'jack_abundance'
P1<-ggplot(dat_pr, aes(x = year, y = qlog_prop_jacks, group = location, color = location)) +
  geom_point(alpha=0.5) +
  labs(y="qlog Proportion of Jacks", x="Year")+
  geom_smooth(aes(y=predicted_values), alpha=0, size=0.75)+
  theme_classic()+
  theme(legend.text =element_text(size = 6,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(face = "bold"))+
  guides(colour = guide_legend(title = "Location",ncol = 2))+
  theme(legend.title = element_text(size=7))+
  theme(axis.text.x = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+
  theme(axis.text.y = element_text(face="bold"))
P1
#Forest plot
confidence_intervals <- confint(model)

coef(model)


data

# With mean SST----
model <- lmer(qlog_prop_jacks ~year + mean_sst + (1 | location), data = dat_pr)
m<-summary(model)
m$corrSet
dat_pr$predicted_values <- predict(model)

# Plot the predicted values against one of the predictor variables
# For example, let's plot 'year' against 'jack_abundance'
P2<-ggplot(dat_pr, aes(x = year, y = qlog_prop_jacks, group = location, color = location)) +
  geom_point(alpha=0.5) +
  labs(y="qlog Proportion of Jacks", x="Year")+
  geom_smooth(aes(y=predicted_values), alpha=0, size=0.75)+
  theme_classic()+
  theme(legend.text =element_text(size = 6,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(face = "bold"))+
  guides(colour = guide_legend(title = "Location",ncol = 2))+
  theme(legend.title = element_text(size=7))+
  theme(axis.text.x = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+
  theme(axis.text.y = element_text(face="bold"))
P2

library(ggpubr)

ggarrange(P1,P2,labels = c("A", "B"), common.legend = TRUE, legend = "right",font.label = list(size=10))
