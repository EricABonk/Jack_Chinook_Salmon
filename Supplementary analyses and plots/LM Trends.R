# 

df_jacks <- read.csv("Data/dfo_chinook_final_final.csv", header = T)
##### Code #####
# Mixed effect % of jacks
#Check distribution of data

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

dat_pr<-dat_pr%>% filter(!prop_jacks %in% c(NA)) 
range(dat_pr$year)
dat_pr$prop_jacks
library(dplyr)

library(dplyr)
library(tidyverse)

dat_pr <- dat_pr %>%
  mutate(year_group = case_when(
    year <= 1986 ~ "1971 - 1986",
    year <= 2001 ~ "1987 - 2001",
    TRUE ~ "2002 - 2016"
  ))
?geom_bar()
dat_pr_long <- dat_pr %>%
  dplyr::select(year, adults, jacks, total, prop_jacks) %>%
  tidyr::pivot_longer(
    cols = c(adults, jacks, total, prop_jacks),
    names_to = "Type",
    values_to = "Values"
  )


dat_pr_long <- dat_pr_long %>%
  mutate(year_group = case_when(
    year <= 1986 ~ "1971 - 1986",
    year <= 2001 ~ "1987 - 2001",
    TRUE ~ "2002 - 2016"
  ))


A<-ggplot(dat_pr, aes(y = prop_jacks, x = year_group)) +
  geom_bar(stat="summary", color="black")+
  stat_summary(fun.data = mean_se,  
               geom = "errorbar", color="black")+
 
  labs(x= "Year", y = "Proportion of Jacks") +
  theme_classic()+
  
  scale_fill_grey()+
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  guides(linetype = guide_legend(title = ""))+

  theme(axis.text.x = element_text(size=7,face="bold"))+
  theme(axis.text.y = element_text(size=7,face="bold"))+
  theme(axis.title = element_text(size = 7,face="bold"))
# Prop Jack and Year----

dat_pr2<-dat_pr%>%
  group_by(year) %>%
  summarise(prop_jacks = mean(prop_jacks))
d<-dat_pr%>%
  group_by(year) %>%
  summarise(prop_jacks = mean(prop_jacks))
s<-lm(d$prop_jacks~d$year)
summary(s)
acf(residuals(s))
shapiro.test(residuals(s))

plot(s, which = 1)
plot(s, which = 2)
plot(s, which = 1)
par(mfrow = c(2, 2))
plot(s)
acf(residuals(s))
C<-ggplot(dat_pr, aes(y = prop_jacks, x = year)) +
  geom_point(stat="summary", color="black")+
  stat_summary(fun.data = mean_se,  
               geom = "errorbar", color="black")+
  geom_smooth(data=d,method="lm", se = F, color="black")+
  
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





#Prop jack time and type----
dat_pr2 <- dat_pr %>%
  mutate(
    SmoltAge = ifelse(
      grepl("type", SmoltAge, ignore.case = TRUE),
      str_to_title(gsub("(?i)type", " Type", SmoltAge, perl = TRUE)),
      SmoltAge
    )
  )
dat_pr3<-dat_pr2%>%
  group_by(year, SmoltAge) %>%
  summarise(prop_jacks = mean(prop_jacks))
C2<-ggplot(dat_pr2, aes(y = prop_jacks, x = year)) +
  geom_point(stat="summary")+
  stat_summary(fun.data = mean_se,  
               geom = "errorbar", color="black")+

  
  # Ocean Type: polynomial degree 3
  geom_smooth(
    data = subset(dat_pr3, SmoltAge == "Ocean Type"),
    method = "lm",
    formula = y ~ poly(x, 3),
    se = FALSE,
    size = 1,
    color = "black"
  ) +
  
  # Stream Type: linear
  geom_smooth(
    data = subset(dat_pr3, SmoltAge == "Stream Type"),
    method = "lm",
    formula = y ~ x,
    se = FALSE,
    size = 1,
    color = "black"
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
  theme(axis.title = element_text(size = 7,face="bold"))+facet_wrap(~ SmoltAge) 
c3<- dat_pr2 %>%
  filter(SmoltAge== "Ocean Type")
c3<-c3%>%
  group_by(year) %>%
  summarise(prop_jacks = mean(prop_jacks))
s<-lm(prop_jacks ~ poly(year, 3), data = c3)
summary(s)
acf(residuals(s))
plot(s, which = 2)
shapiro.test(residuals(s))
plot(s, which = 1)
plot(s, which = 4)
plot(s, which = 5)
par(mfrow = c(2, 2))
plot(s)

c3<- dat_pr2 %>%
  filter(SmoltAge== "Stream Type")
c3<-c3%>%
  group_by(year) %>%
  summarise(prop_jacks = mean(prop_jacks))
s<-lm(prop_jacks ~year, data = c3)
summary(s)

acf(residuals(s))

plot(s, which = 1)
plot(s, which = 2)
plot(s, which = 1)
par(mfrow = c(2, 2))
plot(s)



# Prop Jack Sum locations and time ----
c_sum<-dat_pr %>%
  group_by(year) %>%
  summarise(Jacks = sum(jacks),
            Adults = sum(adults), 
          Total= sum(total), 
          Prop_jacks=Jacks/Total)

P_sum1<-ggplot(c_sum, aes(y = Prop_jacks, x = year)) +
  geom_point(stat="summary", color="black")+
  stat_summary(fun.data = mean_se,  
               geom = "errorbar", color="black")+
  geom_smooth(method="lm", se = F, color="black")+
  
  labs(x= "Year", y = "Proportion of Jacks (Pooled)") +
  theme_classic()+
  coord_cartesian(ylim = c(-0.2, 0.4)) +
  scale_fill_grey()+
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  guides(linetype = guide_legend(title = ""))+
  
  theme(axis.text.x = element_text(size=7,face="bold"))+
  theme(axis.text.y = element_text(size=7,face="bold"))+
  theme(axis.title = element_text(size = 7,face="bold"))
s<-lm(Prop_jacks ~year, data = c_sum)
summary(s)
acf(residuals(s))
P_sum3<-ggplot(c_sum, aes(y = Jacks, x = year)) +
  geom_point(stat="summary", color="black")+
  stat_summary(fun.data = mean_se,  
               geom = "errorbar", color="black")+
  geom_smooth(method="lm", se = F, color="black")+
  
  labs(x= "Year", y = "Number of Jacks (Pooled)") +
  theme_classic()+

  scale_fill_grey()+
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  guides(linetype = guide_legend(title = ""))+
  
  theme(axis.text.x = element_text(size=7,face="bold"))+
  theme(axis.text.y = element_text(size=7,face="bold"))+
  theme(axis.title = element_text(size = 7,face="bold"))

s<-lm(Jacks ~year, data = c_sum)
summary(s)
acf(residuals(s))
shapiro.test(residuals(s))

plot(s, which = 1)
plot(s, which = 2)
plot(s, which = 1)
par(mfrow = c(2, 2))
plot(s)





#Prop jack and sst----
d <- dat_pr %>%
  mutate(sst_bin = floor(mean_sst / 0.25) * 0.25)
d2<-d%>%
  group_by(sst_bin) %>%
  summarise(prop_jacks = mean(prop_jacks))
G<-ggplot(d, aes(y = prop_jacks, x = sst_bin)) +
  geom_point(stat="summary", color="black")+
  stat_summary(fun.data = mean_se,  
               geom = "errorbar", color="black")+
  geom_smooth(data=d2,method="lm", se = F, color="black")+
  coord_cartesian(ylim = c(-0.4, 0.4)) +

  labs(x= "Mean SST (0.25°C Increments)", y = "Mean Proportion of Jacks") +
  theme_classic()+
  
  scale_fill_grey()+
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  guides(linetype = guide_legend(title = ""))+
  
  theme(axis.text.x = element_text(size=7,face="bold"))+
  theme(axis.text.y = element_text(size=7,face="bold"))+
  theme(axis.title = element_text(size = 7,face="bold"))

d2<-d%>%
  group_by(sst_bin) %>%
  summarise(prop_jacks = mean(prop_jacks))

s <- lm(prop_jacks ~ sst_bin, data = d2)
summary(s)
acf(residuals(s))
shapiro.test(residuals(s))

plot(s, which = 1)
plot(s, which = 2)
plot(s, which = 1)
par(mfrow = c(2, 2))
plot(s)

#Prop jack sst and type -----

dat_pr2 <- dat_pr %>%
  mutate(
    SmoltAge = ifelse(
      grepl("type", SmoltAge, ignore.case = TRUE),
      str_to_title(gsub("(?i)type", " Type", SmoltAge, perl = TRUE)),
      SmoltAge
    )
  )
d <- dat_pr2 %>%
  mutate(sst_bin = floor(mean_sst / 0.25) * 0.25)
c3<-d%>%
  group_by(sst_bin, SmoltAge) %>%
  summarise(prop_jacks = mean(prop_jacks))
G2<-ggplot(d, aes(y = prop_jacks, x = sst_bin)) +
  geom_point(stat="summary")+
  stat_summary(fun.data = mean_se,  
               geom = "errorbar", color="black")+
  geom_smooth(
    data = subset(c3, SmoltAge == "Ocean Type"),
    method = "lm",
    formula = y ~ poly(x, 2),
    se = FALSE,
    size = 1,
    color = "black"
  ) +
  coord_cartesian(ylim = c(-0.2, 0.5)) +
  # Stream Type: linear
  geom_smooth(
    data = subset(c3, SmoltAge == "Stream Type"),
    method = "lm",
    formula = y ~ x,
    se = FALSE,
    size = 1,
    color = "black"
  ) +
  
    labs(x= "Mean SST (0.25°C Increments)", y = "Mean Proportion of Jacks") +
  theme_classic()+
  
  scale_fill_grey()+
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  guides(linetype = guide_legend(title = ""))+
  
  theme(axis.text.x = element_text(size=7,face="bold"))+
  theme(axis.text.y = element_text(size=7,face="bold"))+
  theme(axis.title = element_text(size = 7,face="bold"))+facet_wrap(~ SmoltAge,scales = "free_x") 

c3<- d%>%
  filter(SmoltAge== "Ocean Type")
c3<-c3%>%
  group_by(sst_bin) %>%
  summarise(prop_jacks = mean(prop_jacks))
s<-lm(prop_jacks ~ poly(sst_bin, 2), data = c3)
summary(s)
acf(residuals(s))
plot(s, which = 2)
shapiro.test(residuals(s))
plot(s, which = 1)
plot(s, which = 4)
plot(s, which = 5)
par(mfrow = c(2, 2))
plot(s)

c3<- d %>%
  filter(SmoltAge== "Stream Type")
c3<-c3%>%
  group_by(sst_bin) %>%
  summarise(prop_jacks = mean(prop_jacks))
s<-lm(prop_jacks ~ sst_bin, data = c3)
summary(s)
acf(residuals(s))


plot(s, which = 1)
plot(s, which = 2)
plot(s, which = 1)
par(mfrow = c(2, 2))
plot(s)

#Sum Prop jack SST----
c_sum_SST <- dat_pr2 %>%
  mutate(sst_bin = floor(mean_sst / 0.25) * 0.25)
c_sum_SST<-c_sum_SST%>%
  group_by(sst_bin) %>%
  summarise(Jacks = sum(jacks),
            Adults = sum(adults), 
            Total= sum(total), 
            Prop_jacks=Jacks/Total)

P_sum2<-ggplot(c_sum_SST, aes(y = Prop_jacks, x = sst_bin)) +
  geom_point(stat="summary", color="black")+
  stat_summary(fun.data = mean_se,  
               geom = "errorbar", color="black")+
  geom_smooth(method="lm", se = F, color="black")+
  
  labs(x= "Mean SST (0.25°C Increments)", y = "Proportion of Jacks (Pooled)") +
  theme_classic()+
  coord_cartesian(ylim = c(-0.2, 0.4)) +
  scale_fill_grey()+
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  guides(linetype = guide_legend(title = ""))+
  
  theme(axis.text.x = element_text(size=7,face="bold"))+
  theme(axis.text.y = element_text(size=7,face="bold"))+
  theme(axis.title = element_text(size = 7,face="bold"))
s<-lm(Prop_jacks ~sst_bin, data = c_sum_SST)
summary(s)
acf(residuals(s))
P_sum4<-ggplot(c_sum_SST, aes(y = Jacks, x = sst_bin)) +
  geom_point(stat="summary", color="black")+
  stat_summary(fun.data = mean_se,  
               geom = "errorbar", color="black")+
  geom_smooth(method="lm", se = F, color="black")+
  
  labs(x= "Mean SST (0.25°C Increments)", y = "Number of Jacks (Pooled)") +
  theme_classic()+
  coord_cartesian(ylim = c(-100000, 100000)) +
  scale_fill_grey()+
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  guides(linetype = guide_legend(title = ""))+
  
  theme(axis.text.x = element_text(size=7,face="bold"))+
  theme(axis.text.y = element_text(size=7,face="bold"))+
  theme(axis.title = element_text(size = 7,face="bold"))

s<-lm(Jacks ~sst_bin, data = c_sum_SST)
summary(s)
acf(residuals(s))
shapiro.test(residuals(s))
plot(s, which = 1)
plot(s, which = 4)
plot(s, which = 5)
par(mfrow = c(2, 2))
plot(s)


# Number and year----
dat_pr_long<- dat_pr_long %>%
 filter(!Type== "prop_jacks")
dat_pr_long <- dat_pr_long %>%
  mutate(Type = str_to_sentence(Type))
B<-ggplot(dat_pr_long, aes(y = Values, x = year_group, fill=Type)) +
    geom_bar(color="black",stat="summary",position = position_dodge2(width = 0.5), size=0.75)+
    stat_summary(fun.data = mean_se,  
                 geom = "errorbar",position = position_dodge2(width = 0.9), size=0.5, color="black") +
    
    labs(x= "Year", y = "Number of Individuals") +
  theme_classic()+

  scale_fill_grey()+
    theme(legend.text =element_text(size = 8,face = "bold"))+
    theme(legend.key.size = unit(.2, 'cm')) + 
    theme(legend.title = element_text(size = 8,face = "bold"))+
    guides(linetype = guide_legend(title = ""))+

    theme(axis.text.x = element_text(size=7,face="bold"))+
    theme(axis.text.y = element_text(size=7,face="bold"))+
    theme(axis.title = element_text(size = 7,face="bold"))
  
  
a<-kruskal.test(dat_pr$prop_jacks~ dat_pr$year_group)
pairwise.wilcox.test(dat_pr$prop_jacks, dat_pr$year_group)
?pairwise.wilcox.test()
kruskal.test(a)
shapiro.test(dat_pr$prop_jacks)

sum <- dat_pr_long%>%
  group_by(year, Type) %>%
  summarise(Values=mean(Values))
D<-ggplot(dat_pr_long, aes(y = Values, x = year, fill=Type))+
  geom_point(stat="summary", shape=21, aes(fill=Type))+
  stat_summary(fun.data = mean_se,  
               geom = "errorbar")+
  geom_smooth(data=sum,se = F, size=1, color="black",method="lm",formula = y ~ poly(x, 2))+
  geom_smooth(data=sum,se = F, size=.75, aes(color=Type),method="lm", formula = y ~ poly(x,2))+
  
  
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


sum <- dat_pr %>%
  group_by(year_group) %>%
  summarise(mean=mean(prop_jacks), 
            std=std.error(prop_jacks))
library(plotrix)


jack<- dat_pr_long %>%
  filter(Type== "Jacks")
d<-jack%>%
  group_by(year) %>%
  summarise(jacks = mean(Values))

cor.test(d$jacks, d$year, method = "spearman")
cor.test(d$jacks, d$year)

shapiro.test(d$jacks)
s<-lm(d$jacks~d$year)
summary(s)
acf(residuals(s))
# Assumptions
plot(d$year, d$jacks)
abline(s, col = "red") 
acf(residuals(s))

plot(s$fitted.values, residuals(s))
abline(h = 0, col = "red")
plot(s, which = 2)  # Q-Q plot
shapiro.test(residuals(s))
plot(s, which = 4)  # Cook's distance
plot(s, which = 5)  # Residuals vs leverage




adults<- dat_pr_long %>%
  filter(Type== "Adults")

d<-adults%>%
  group_by(year) %>%
  summarise(adults = mean(Values))

cor.test(d$adults, d$year, method = "spearman")
cor.test(d$adults, d$year)
shapiro.test(d$adults)
s<-lm(d$adults~d$year)
s<-lm(adults ~ poly(year, 2), data = d)
summary(s)
acf(residuals(s))
anova(s)

#assumptions
plot(s, which = 1)
acf(residuals(s))
plot(fitted(s), residuals(s))
abline(h = 0, col = "red")
qqnorm(residuals(s))
qqline(residuals(s))
shapiro.test(residuals(s))
plot(s, which = 4)  # Cook’s distance

max(dat_pr$year)
total<- dat_pr_long %>%
  filter(Type== "Total")
d<-total%>%
  group_by(year) %>%
  summarise(total = mean(Values))
s<-lm(d$total~d$year)

s<-lm(total ~ poly(year, 2), data = d)
summary(s)
anova(s)
# Assumptions for linear

plot(d$year, d$total)
abline(s, col = "red") 
acf(residuals(s))

plot(s$fitted.values, residuals(s))
abline(h = 0, col = "red")
plot(s, which = 2)  # Q-Q plot

plot(s, which = 4)  # Cook's distance
plot(s, which = 5)  # Residuals vs leverage




# Assumptions for poly

plot(s, which = 1)
acf(residuals(s))
plot(fitted(s), residuals(s))
abline(h = 0, col = "red")
qqnorm(residuals(s))
qqline(residuals(s))
shapiro.test(residuals(s))
plot(s, which = 4)  # Cook’s distance



# Number and sst----

dat_pr_long2 <- dat_pr %>%
  dplyr::select(adults, jacks, total, mean_sst) %>%
  tidyr::pivot_longer(
    cols = c(adults, jacks, total),
    names_to = "Type",
    values_to = "Values"
  )
dat_pr_long2 <- dat_pr_long2 %>%
  mutate(Type = str_to_sentence(Type))

d <- dat_pr_long2 %>%
  mutate(sst_bin = floor(mean_sst / .25) * .25)
d <- d %>%
  filter(!(location == "WSH" & sst_bin == 14.50)) # try to remove the 2 outliers
d2<-d%>%
  group_by(sst_bin, Type) %>%
  summarise(Values = mean(Values))


D2<- ggplot(d, aes(y = Values, x = sst_bin, fill=Type))+
  geom_point(stat="summary", shape=21, aes(fill=Type, color=Type))+
  stat_summary(fun.data = mean_se,  
               geom = "errorbar")+

  geom_smooth(data = subset(d2, Type== "Adults"),method = "lm",formula = y ~ poly(x, 3), se = FALSE, size = 1, color="black") +
  # Stream Type: linear
  geom_smooth(
              data = subset(d2,Type== "Total"),
              method = "lm",
              formula = y ~ poly(x, 3),
              se = FALSE,
              size = 1, color="black"
              
  ) +
  geom_smooth(
              data = subset(d2,Type== "Jacks"),
              method = "lm",
              formula = y ~ poly(x, 1),
              se = FALSE,
              size = 1, color="black")+
  
  
  geom_smooth(aes(fill=Type, color=Type),
    data = subset(d2, Type== "Adults"),
    method = "lm",
    formula = y ~ poly(x, 3),
    se = FALSE,
    size = .75,

  ) +

  geom_smooth(aes(fill=Type, color=Type),
    data = subset(d2,Type== "Total"),
    method = "lm",
    formula = y ~ poly(x, 3),
    se = FALSE,
    size = .75,

  ) +
  geom_smooth(aes(fill=Type, color=Type),
    data = subset(d2,Type== "Jacks"),
    method = "lm",
    formula = y ~ poly(x, 1),
    se = FALSE,
    size = .75,
    
  ) +
  labs(x= "Mean SST (0.25°C Increments)", y = "Mean Number") +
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


d2<-d%>%
  group_by(sst_bin, Type) %>%
  summarise(mean = mean(Values))

total<- d2 %>%
  filter(Type== "Total")


s <- lm(mean ~ poly(sst_bin,3), data = total)

s <- lm(mean ~ sst_bin, data = total)
summary(s)
acf(residuals(s))
plot(s, which = 2)
shapiro.test(residuals(s))
plot(s, which = 1)
plot(s, which = 4)
plot(s, which = 5)


adults<- d2%>%
  filter(Type== "Adults")

s <- lm(mean ~ poly(sst_bin,3), data = adults)
s <- lm(mean ~ sst_bin, data = adults)
summary(s)
acf(residuals(s))
plot(s, which = 2)
shapiro.test(residuals(s))
plot(s, which = 1)
plot(s, which = 4)
plot(s, which = 5)

jacks<- d2%>%
  filter(Type== "Jacks")

s <- lm(mean ~ sst_bin, data = jacks)
summary(s)
acf(residuals(s))
plot(s, which = 1)
plot(s, which = 2)
plot(s, which = 1)
par(mfrow = c(2, 2))
shapiro.test(residuals(s))
plot(s)




d<-total%>%
  group_by(year) %>%
  summarise(total = mean(Values))
s<-lm(d$total~d$year)

s<-lm(total ~ poly(year, 2), data = d)



d2<-d%>%
  group_by(sst_bin, Type) %>%
  summarise(mean= mean(Values
                       ))



geom_smooth(se = F, size=1, aes(color="Type"),formula = y ~ poly(x, 2))

(((3/3+1/3+1/3)/3)+((3/3+1/3+1/3)/3)+((3/3+2/3+2/3)/3)+((3/3+1/3+1/3)/3)+((3/3+1/3+1/3)/3)+((3/3+2/3+2/3)/3))/6 

#Final Plot----
ggarrange(A,B,C,D,E, Fplot, labels = c("A", "B", "C", "D", "E", "F"),nrow=3, ncol = 2, common.legend = FALSE, legend = "right",font.label = list(size=10))

ggarrange(A,B,labels = c("A", "B"), nrow=1,common.legend = FALSE, legend = "right",font.label = list(size=10))
P1<-ggarrange(C,C2, labels = c("A", "B"),ncol=1,common.legend = FALSE, legend = "right",font.label = list(size=10))

ggarrange(C,C2, D, G,labels = c("A","B","C", "D"), ncol=1,common.legend = FALSE, legend = "right",font.label = list(size=10))

ggarrange(P_sum1,P_sum2,P_sum3, P_sum4, 
          labels = c("A","B", "C", "D"), common.legend = FALSE, legend = "right",font.label = list(size=10))




P1<-ggarrange(C,C2,labels = c("A","B"), ncol=1,common.legend = FALSE, legend = "right",font.label = list(size=10))
P2<-ggarrange(D,labels = c("C"), ncol=1,common.legend = FALSE, legend = "right",font.label = list(size=10))
P3<-ggarrange(P1,P2, ncol=1,common.legend = FALSE, legend = "right",font.label = list(size=10))
P4<-ggarrange(G,G2,labels = c("D", "E"), ncol=1,common.legend = FALSE, legend = "right",font.label = list(size=10))
P5<-ggarrange(D2,labels = c("F"), ncol=1,common.legend = FALSE, legend = "right",font.label = list(size=10))
P6<-ggarrange(P4,P5, ncol=1,common.legend = FALSE, legend = "right",font.label = list(size=10))
Pfinal<-ggarrange(P3,P6, nrow=1,common.legend = FALSE, legend = "right",font.label = list(size=10))
Sup<-ggarrange(E, Fplot,labels = c("A", "B"), nrow=1,common.legend = FALSE, legend = "right",font.label = list(size=10))


#test----
P7<-ggarrange(P_sum1,labels = c("A"), nrow=1,common.legend = FALSE, legend = "right",font.label = list(size=10))
P1<-ggarrange(P_sum1,C,labels = c("A","B"), ncol=1,common.legend = FALSE, legend = "right",font.label = list(size=10))
P2<-ggarrange(C, D,labels = c("C", "D"), ncol=1,common.legend = FALSE, legend = "right",font.label = list(size=10))
P3<-ggarrange(P1,P2, ncol=1,common.legend = FALSE, legend = "right",font.label = list(size=10))
P4<-ggarrange(G,G2,labels = c("D", "E"), ncol=1,common.legend = FALSE, legend = "right",font.label = list(size=10))
P5<-ggarrange(D2,labels = c("F"), ncol=1,common.legend = FALSE, legend = "right",font.label = list(size=10))
P6<-ggarrange(P4,P5, ncol=1,common.legend = FALSE, legend = "right",font.label = list(size=10))
Pfinal<-ggarrange(P3,P6, nrow=1,common.legend = FALSE, legend = "right",font.label = list(size=10))
Sup<-ggarrange(E, Fplot,labels = c("A", "B"), nrow=1,common.legend = FALSE, legend = "right",font.label = list(size=10))

Pfinal<-ggarrange(P3,P6, nrow=1,common.legend = FALSE, legend = "right",font.label = list(size=10))





P2<-ggarrange(E,Fplot, labels = c("D", "E"), nrow=1,common.legend = FALSE, legend = "right",font.label = list(size=10))

P3<-ggarrange(P1,D, P2,labels = c("","C", ""), ncol=1,common.legend = FALSE, legend = "right",font.label = list(size=10))
?ggarrange()


d<-dat_pr%>%
  group_by(year) %>%
  summarise(prop_jacks = mean(prop_jacks), 
            adult=mean(adults))

E<-ggplot(d, aes(y = prop_jacks, x = adult)) +
  geom_point()+
  labs(x= "Mean Number of Adults", y = "Mean Proportion of Jacks") +
  theme_classic()+
  scale_fill_grey()+
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  guides(linetype = guide_legend(title = ""))+

  theme(axis.text.x = element_text(size=7,face="bold"))+
  theme(axis.text.y = element_text(size=7,face="bold"))+
  theme(axis.title = element_text(size = 7,face="bold"))

cor.test(d$prop_jacks, d$adult)

shapiro.test(d$adult)
shapiro.test(d$prop_jacks)
s<-lm(d$prop_jacks~d$adult)

summary(s)
anova(s)
#assumptions
plot(s, which = 1)
acf(residuals(s))
plot(fitted(s), residuals(s))
abline(h = 0, col = "red")
qqnorm(residuals(s))
qqline(residuals(s))
hist(residuals(s))
plot(s, which = 4) 


d<-dat_pr%>%
  group_by(year) %>%
  summarise(prop_jacks = mean(prop_jacks), 
            total=mean(total))

Fplot<-ggplot(d, aes(y = prop_jacks, x = total)) +
  geom_point()+
  labs(x= "Mean Number of Total Chinook Salmon", y = "Mean Proportion of Jacks") +
  theme_classic()+
  scale_fill_grey()+
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  guides(linetype = guide_legend(title = ""))+

  theme(axis.text.x = element_text(size=7,face="bold"))+
  theme(axis.text.y = element_text(size=7,face="bold"))+
  theme(axis.title = element_text(size = 7,face="bold"))

s<-lm(d$prop_jacks~d$total)

summary(s)

plot(s, which = 1)
acf(residuals(s))
plot(fitted(s), residuals(s))
abline(h = 0, col = "red")
qqnorm(residuals(s))
qqline(residuals(s))
hist(residuals(s))
plot(s, which = 4) 

ggarrange(C,D,E, Fplot, labels = c("A", "B", "C", "D", "E", "F"),nrow=3, ncol = 2, common.legend = FALSE, legend = "right",font.label = list(size=10))




cor.test(d$total, d$year, method = "spearman")
cor.test(d$total, d$year)
shapiro.test(d$total)


df<-read.csv("pone.0130184.s001.csv")


df_long <- df %>%
  pivot_longer(
    cols = -Year,
    names_to = c("location", "age"),
    names_pattern = "(.+)\\.1\\.(\\d+)",
    values_to = "length"
  )
df_long<-df_long %>% filter(!length%in% c(NA, "NA"))


df<-df_long%>%
  group_by(age) %>%
  summarise(mean= mean(length))



mean(dat_pr$adults)
mean(dat_pr$jacks)
mean(dat_pr$total)
dat_pr
((1103.713*759) + (173.5825 * 581))/(173.5825+1103.713)

1277.295*.25
1277.295*.75


((957.9713*759) + (319.3238* 581))/(319.3238+957.9713)

786.2241/ 759.125
(1.82+ 0.865)/2


957.9713*(759-(0.865*100)) #644235.7
(319.3238* (581-(0.081*100))) #182940.6
/(319.3238+957.9713) # 1277.295

(644235.7+182940.6)/1277.295

(734.8101-647.6)/734.8101

(((1103.713*(759-0.865*100)) + (173.5825 * (581-(0.081*100)))/ (173.5825+1103.713)
  
  
  

  1103.713 * 1.408778 * (581 - (1.3425 * 100))   #694645.6
  (173.5825 * (581 - (0.081 * 100))) #99445.41
  (94645.6+694645.6)/(957.9713+319.323)
  
  1277.295
  
(((1103.713 * 1.408778 * (581 - 1.3425 * 100)) +
      (173.5825 * (581 - (0.081 * 100)))) /
      (957.9713+319.323))
  
  
  
786.2241/621.6972



newdat <- data.frame(
  year = seq(2016, 2216, length.out = 200)
)

intercept <- 0.14650224*100
slope <- 0.1 

# time since 2016
t <- newdat$year - 2016

newdat$pred <- intercept + slope * t

library(ggplot2)

ggplot(newdat, aes(x = year, y = pred)) +
  geom_line(color = "blue", linewidth = 1) +
  theme_classic() +
  labs(x = "Year", y = "Value")


d<-dat_pr%>%
  group_by(year) %>%
  summarise(prop_jacks = mean(prop_jacks))





(734.8101 -714.5 )/734.8101 
# Relative change  general----


dat_pr <- dat_pr %>%
  arrange(location, year) %>%   # IMPORTANT: order first
  group_by(location) %>%        # keep comparisons within location
  mutate(
    rate_jacks = (jacks-lag(jacks))
  ) %>%
  ungroup()

dat_pr$rate_jacks
ggplot(dat_pr, aes(y = rate_jacks, x = year))+
  geom_point(stat="summary", shape=21)+
  stat_summary(fun.data = mean_se,  
               geom = "errorbar", color="black")+

  geom_smooth(method="lm", se = F, color="black", size=1)+
  
  theme_classic()+
  labs(y = "Rate of Change (Current Year- Previous Year)", x = "Year") +
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  theme(axis.text = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+ 
  guides(fill = "none")+
  guides(colour= guide_legend(override.aes = list(size=1, linetype=1)))+
  guides(colour= guide_legend(title = "Age Class", ncol = 1))





# Relative change by agae ----






df_jacks <- read.csv("Data/dfo_chinook_final_final.csv", header = T)
##### Code #####
# Mixed effect % of jacks
#Check distribution of data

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

dat_pr<-dat_pr%>% filter(!prop_jacks %in% c(NA)) 
range(dat_pr$year)
dat_pr$prop_jacks
library(readxl)
data<-read_excel("data/OUT File Export 20230311_AllStocks.xlsx")
library(tidyverse)

#modeling gaps no goo, statistical difference doesn't matter as long as all the age groups were missed for those years. 



dat_ind<-read.csv("data/CWT_IndicatorStockInformation.csv")


# merge to indicator data frame calculate proportion of jacks per stock and year and save df as 'dat1'





# Step 1: Create a new column 'return_year'
df <- data %>%
  mutate(return_year = brood_year + age)

df<-subset(df, select=c(stock_code,brood_year, age, `Mature Term Run`, return_year))

# Step 2: Join the dataframe with itself to get the future `Mature Term Run`
df <- df %>%
  left_join(
   df %>%
      dplyr::select(stock_code, brood_year, age, future_mature_run = `Mature Term Run`),
    by = c("stock_code", "age", "return_year" = "brood_year")
  )

# Step 3: Calculate the difference
df$run_diff<-df$future_mature_run- df$`Mature Term Run`

df<-df%>% filter( stock_code%in% c(dat_pr$stock_code))
dat_pr<-df%>% filter(!future_mature_run %in% c(NA))
#dat_pr$`Mature Term Run`[dat_pr$`Mature Term Run`== 0] <- 1 #the rate can't be calulated with zero removing them disperotionally affects the 5 year class



dat_pr<-dat_pr%>% filter(!age %in% c(6)) #6 years only have 259 values and 11 locations
# need to remove sites that don't have all age classes 


dat_pr<- dat_pr %>%
  group_by(stock_code, brood_year) %>%
  filter(all(2:5 %in% age)) %>%
  ungroup()

dat_pr <-
  dat_ind %>%
  rename(stock_code = StockAcronym) %>%
  right_join(dat_pr, by = "stock_code") %>%
  mutate(age = case_when(
    SmoltAge == "oceantype"  & age <= 2 ~ "Jack",
    SmoltAge == "streamtype" & age <= 3 ~ "Jack",
    TRUE ~ as.character(age)  # preserve original age as character
  ))


dat_pr$age[dat_pr$age== 3] <- "3"
dat_pr$age[dat_pr$age== 4] <- "4"




df2<- dat_pr %>%
  group_by(age) %>%
  summarise(Value = mean( `Mature Term Run`))

df2

# Number of years covered for each age class

dat_pr$run_diff<-as.numeric(dat_pr$run_diff)
dat_pr$rate<-((dat_pr$future_mature_run-dat_pr$`Mature Term Run`)/dat_pr$`Mature Term Run`)
#mean rate
df2<- dat_pr %>%
  group_by(age) %>%
  summarise(Value = mean(rate))
df2

#Plot ----
ggplot(dat_pr, aes(y = rate, x = brood_year, fill=age))+
  geom_point(stat="summary", shape=21)+
  stat_summary(fun.data = mean_se,  
               geom = "errorbar", color="black")+
  geom_smooth(method="lm", se = F, color="black", size=1)+
  geom_smooth(method="lm", se = F,aes(color= age),fill="black", size=.75)+

  theme_classic()+
  labs(y = "Rate of Change (Future-Initial/Initial)", x = "Year") +
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  theme(axis.text = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+ 
  guides(fill = "none")+
  guides(colour= guide_legend(override.aes = list(size=1, linetype=1)))+
  guides(colour= guide_legend(title = "Age Class", ncol = 1))



dat_pr$year<-dat_pr$brood_year
jack<- dat_pr %>%
  filter(age== "Jack")
d<-jack%>%
  group_by(year) %>%
  summarise(jacks = mean(rate))

cor.test(d$jacks, d$year, method = "spearman")
cor.test(d$jacks, d$year)
d<- d %>%
  filter(
    !is.na(jacks),
    !is.nan(jacks),
    is.finite(jacks),
    !is.na(year)
  )

s <- lm(jacks ~ year, data = d)
summary(s)
# Assumptions
plot(d$year, d$jacks)
abline(s, col = "red") 
acf(residuals(s))

plot(s$fitted.values, residuals(s))
abline(h = 0, col = "red")
plot(s, which = 2)  # Q-Q plot
shapiro.test(residuals(s))
plot(s, which = 4)  # Cook's distance
plot(s, which = 5)  # Residuals vs leverage


#----
d<-dat_pr%>%
  group_by(year) %>%
  summarise(prop_jacks = mean(prop_jacks))
s<-lm(d$prop_jacks~d$year)
summary(s)

cor.test(d$prop_jacks, d$year, method = "spearman")
cor.test(d$prop_jacks, d$year)

shapiro.test(d$prop_jacks)
leveneTest(d$prop_jacks,d$year)


s<-lm(d$prop_jacks~d$year)
summary(s)

library(car)
#
s <- lm(prop_jacks ~ year, data = d)


# Assumptions
plot(d$year, d$prop_jacks)
abline(s, col = "red") 

acf(residuals(s))




plot(s$fitted.values, residuals(s))
abline(h = 0, col = "red")

plot(s, which = 2)  # Q-Q plot



plot(s, which = 4)  # Cook's distance
plot(s, which = 5)  # Residuals vs leverage

