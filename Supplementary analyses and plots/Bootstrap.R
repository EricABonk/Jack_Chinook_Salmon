library(readxl)
library(tidyverse)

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
dat_pr2<-dat_pr%>%
  group_by(year) %>%
  summarise(prop_jacks = mean(prop_jacks))

dat_pr2<-dat_pr%>%
  group_by(year) %>%
  summarise(location= length(unique(stock_code)))


dat_pr<-dat_pr%>% filter(year>=1978)

d<-dat_pr%>%
  group_by(year) %>%
  summarise(prop_jacks = mean(prop_jacks))
s<-lm(d$prop_jacks~d$year)

summary(s)

dat_pr<-dat_pr%>% filter(year>1977)

boot_results <- purrr::map_dfr(1:1000, function(i) {
  
  selected_stocks <- sample(unique(dat_pr$stock_code), 10, replace = FALSE)
  
  dat_pr %>%
    filter(stock_code %in% selected_stocks) %>%
    group_by(year) %>%
    summarise(
      prop_jacks = mean(prop_jacks, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(run = i)
  
})
d<-boot_results %>%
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

C<-ggplot(boot_results, aes(y = prop_jacks, x = year)) +
  geom_point( stat="summary",color="black")+
  stat_summary(fun.data = mean_se,  
               geom = "errorbar", color="black")+
  geom_smooth(data=d,method="lm", se = F, color="black")+
  
  labs(x= "Year", y = "Mean Proportion of Jacks") +
  theme_classic()+
  ylim(0,.6)+
  scale_fill_grey()+
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  guides(linetype = guide_legend(title = ""))+
  
  theme(axis.text.x = element_text(size=7,face="bold"))+
  theme(axis.text.y = element_text(size=7,face="bold"))+
  theme(axis.title = element_text(size = 7,face="bold"))

s<-lm(d$prop_jacks~d$year)
summary(s)

#Prop jack time and type----
dat_pr2 <- dat_pr %>%
  mutate(
    SmoltAge = ifelse(
      grepl("type", SmoltAge, ignore.case = TRUE),
      str_to_title(gsub("(?i)type", " Type", SmoltAge, perl = TRUE)),
      SmoltAge
    )
  )



boot_results <- purrr::map_dfr(1:1000, function(i) {
  
  selected_stocks <- sample(unique(dat_pr2$stock_code), 10, replace = FALSE)
  
  dat_pr2 %>%
    filter(stock_code %in% selected_stocks) %>%
    group_by(year, SmoltAge) %>%
    summarise(
      prop_jacks = mean(prop_jacks, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(run = i)
  
})
dat_pr3<-boot_results%>%
  group_by(year, SmoltAge) %>%
  summarise(prop_jacks = mean(prop_jacks))
C2<-ggplot(boot_results, aes(y = prop_jacks, x = year)) +
  geom_point(stat="summary")+
  stat_summary(fun.data = mean_se,  
               geom = "errorbar", color="black")+
  
  ylim(0,.4)+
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
c3<- dat_pr3 %>%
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

c3<- dat_pr3 %>%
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


c3<- dat_pr3 %>%
  filter(SmoltAge== "Stream Type")
c3<-c3%>%
  group_by(year) %>%
  summarise(prop_jacks = mean(prop_jacks))
s<-lm(prop_jacks ~year, data = c3)
summary(s)


d <- dat_pr %>%
  mutate(sst_bin = floor(mean_sst / 0.25) * 0.25)





boot_results <- purrr::map_dfr(1:1000, function(i) {
  
  selected_locations <- sample(unique(d$location), 10, replace = FALSE)
  
  d %>%
    filter(location %in% selected_locations) %>%
    group_by(sst_bin) %>%
    summarise(
      prop_jacks = mean(prop_jacks, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(run = i)
  
})
d2<-boot_results %>%
  group_by(sst_bin) %>%
  summarise(prop_jacks = mean(prop_jacks))



G<-ggplot(boot_results , aes(y = prop_jacks, x = sst_bin)) +
  geom_point( stat="summary",color="black")+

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



s <- lm(prop_jacks ~ sst_bin, data = d2)
summary(s)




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

set.seed(123)

boot_results <- purrr::map_dfr(1:1000, function(i) {
  
  selected_locations <- sample(unique(d$location), 10, replace = FALSE)
  
  d %>%
    filter(location %in% selected_locations) %>%
    group_by(sst_bin, SmoltAge) %>%
    summarise(
      prop_jacks = mean(prop_jacks, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(run = i)
  
})
c3<-boot_results%>%
  group_by(sst_bin, SmoltAge) %>%
  summarise(prop_jacks = mean(prop_jacks))





G2<-ggplot(boot_results, aes(y = prop_jacks, x = sst_bin)) +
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

c3<- boot_results%>%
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

c3<- boot_results %>%
  filter(SmoltAge== "Stream Type")
c3<-c3%>%
  group_by(sst_bin) %>%
  summarise(prop_jacks = mean(prop_jacks))
s<-lm(prop_jacks ~ sst_bin, data = c3)
summary(s)



dat_pr_long<- dat_pr_long %>%
  filter(!Type== "prop_jacks")
dat_pr_long <- dat_pr_long %>%
  mutate(Type = str_to_sentence(Type))




sum <- dat_pr_long%>%
  group_by(year, Type) %>%
  summarise(Values=mean(Values))

set.seed(123)

boot_results <- purrr::map_dfr(1:1000, function(i) {
  
  selected_locations <- sample(unique(dat_pr_long$location), 10, replace = FALSE)
  
  dat_pr_long %>%
    filter(location %in% selected_locations) %>%
    group_by(year, Type) %>%
    summarise(
      Values = mean(Values, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(run = i)
  
})


sum <- boot_results%>%
  group_by(year, Type) %>%
  summarise(Values=mean(Values))

D<-ggplot(boot_results, aes(y = Values, x = year, fill=Type))+
  geom_point(stat="summary", shape=21, aes(fill=Type))+
  stat_summary(fun.data = mean_se,  
               geom = "errorbar")+
  geom_smooth(data=sum,se = F, size=1, color="black",method="lm",formula = y ~ poly(x, 2))+
  geom_smooth(data=sum,se = F, size=.75, aes(color=Type),method="lm", formula = y ~ poly(x,2))+
  
  ylim(0,3000)+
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



library(plotrix)


jack<- boot_results %>%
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




adults<- boot_results %>%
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
total<- boot_results %>%
  filter(Type== "Total")
d<-total%>%
  group_by(year) %>%
  summarise(total = mean(Values))
s<-lm(d$total~d$year)

s<-lm(total ~ poly(year, 2), data = d)
summary(s)
anova(s)
# Assumptions for linear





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

set.seed(123)

boot_results <- purrr::map_dfr(1:1000, function(i) {
  
  selected_locations <- sample(unique(d$location), 10, replace = FALSE)
  
  d %>%
    filter(location %in% selected_locations) %>%
    group_by(sst_bin, Type) %>%
    summarise(
      Values = mean(Values, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(run = i)
  
})

d2<-boot_results %>%
  group_by(sst_bin, Type) %>%
  summarise(Values = mean(Values))


D2<- ggplot(boot_results , aes(y = Values, x = sst_bin, fill=Type))+
  geom_point(stat="summary", shape=21, aes(fill=Type, color=Type))+
  stat_summary(fun.data = mean_se,  
               geom = "errorbar")+
  ylim(0,2000)+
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


d2<-boot_results %>%
  group_by(sst_bin, Type) %>%
  summarise(mean = mean(Values))

total<- d2 %>%
  filter(Type== "Total")


s <- lm(mean ~ poly(sst_bin,3), data = total)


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


library(ggpubr)

P1<-ggarrange(C,C2,labels = c("A","B"), ncol=1,common.legend = FALSE, legend = "right",font.label = list(size=10))
P2<-ggarrange(D,labels = c("C"), ncol=1,common.legend = FALSE, legend = "right",font.label = list(size=10))
P3<-ggarrange(P1,P2, ncol=1,common.legend = FALSE, legend = "right",font.label = list(size=10))
P4<-ggarrange(G,G2,labels = c("D", "E"), ncol=1,common.legend = FALSE, legend = "right",font.label = list(size=10))
P5<-ggarrange(D2,labels = c("F"), ncol=1,common.legend = FALSE, legend = "right",font.label = list(size=10))
P6<-ggarrange(P4,P5, ncol=1,common.legend = FALSE, legend = "right",font.label = list(size=10))
Pfinal<-ggarrange(P3,P6, nrow=1,common.legend = FALSE, legend = "right",font.label = list(size=10))

