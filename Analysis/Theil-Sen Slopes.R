library(NSM3)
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

?geom_bar()



library(tidyverse)
library(RColorBrewer)
library(beepr)
library(NSM3)
citation("NSM3")
##### Calculate Slope by River using Theil-Sen Slope 

df_jacks<- dat_pr %>% dplyr::select(stock_code, year, prop_jacks) %>%
  filter(! (stock_code == "KLM"|
              stock_code == "ATN"|
              stock_code == "MSH"|
              stock_code == "QUE"|
              stock_code == "SUM"|
              stock_code == "ELW"
  ))

#Initialize an empty data frame to store the results
ts_slopes <- data.frame(stock_code = character(), 
                        slopes = numeric(), 
                        intercept = numeric(), 
                        p_value = numeric(), 
                        adj_r_squared = numeric(), 
                        std_error = numeric())

stock_id <- unique(df_jacks$stock_code)

#Loop through each Stock ID
for(stock in stock_id) {
  #Extract the time series for the current stock
  time_series_data <- subset(df_jacks, stock_code == stock)
  print(unique(time_series_data$stock_code))
  
  #Fit Theil-Sen to calculate Residuals and Detrend data
  model_fit <- mblm(prop_jacks ~ year, repeated = F, data = time_series_data)
  summary(model_fit)
  
  slope <- model_fit$coefficients[2]
  int <- model_fit$coefficients[1]
  p <- summary(model_fit)$coefficients["year", 4]
  r2 <- summary(model_fit)$adj.r.squared
  std_error <- summary(model_fit)$coefficients["year", 2]
  df <- summary(model_fit)$df[2] 
  
  #Append the results
  ts_slopes <- rbind(ts_slopes, data.frame(stock_code = stock, DF = df, slopes = slope, intercept = int, p_value = p, adj_r_squared = r2, std_error = std_error))
}

ts_slopes$t_value <- qt(0.975, df = ts_slopes$DF)

df_ts_slopes <- ts_slopes %>%
  mutate(conf_int = t_value * std_error) %>%
  arrange(stock_code)

df_ts_mean_slopes <- ts_slopes %>%
  mutate(count = n()) %>%
  reframe(stock_code = "Mean Slope",
          DF = NA,
          count = mean(count),
          mean_slope = mean(slopes),
          intercept = NA,
          p_value = NA,
          adj_r_squared = NA,
          std_error = NA,
          t_value = NA,
          conf_int = sd(slopes)) %>%
  dplyr::select(-count) %>%
  rename(slopes = mean_slope)

df_ts_slopes$stock_code <- factor(df_ts_slopes$stock_code, levels = df_ts_slopes$stock_code)

df_all_slopes <- rbind(df_ts_slopes, df_ts_mean_slopes)
unique(df_all_slopes$stock_code)
df_ts_slopes_prop_jacks<-df_ts_slopes

f <- df_ts_slopes %>% filter(slopes>0)
length(f$slopes)
24/35
fB<-left_join(f, dat_pr)
fB$SmoltAge
length(unique(fB$stock_code))
g<-fB%>%
  group_by(SmoltAge) %>%
  summarise(value= length(unique(stock_code)))

g <- g %>%
  mutate(
    SmoltAge = dplyr::recode(
      SmoltAge,
      "oceantype" = "Ocean Type",
      "streamtype" = "Stream Type"
    )
  )
g$value<-g$value/j$value
plotsup2<-ggplot(g, aes(SmoltAge,value)) +
  geom_bar(stat = "summary", color="black")+
  stat_summary(fun.data = mean_se,geom = "errorbar", color="black") +
  labs(x="Life History", y= "Proportion of Locations with Positive Theil–Sen Slopes for Jack Proportion")+
  guides(fill = "none")+
  guides(color = "none")+
  
  theme_classic()+
  
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  guides(linetype = guide_legend(title = ""))+
  theme(axis.text.x = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+
  theme(axis.text.y = element_text(size=8,face="bold")) + theme(legend.position = "none")



Fb2<-fB%>%
  group_by(stock_code) %>%
  summarise(SmoltAge = unique(SmoltAge), 
            Slope=unique(slopes))
Fb2%>%
  group_by(SmoltAge) %>%
  summarise(mean=mean(Slope), 
            std=std.error(Slope))

fB2<-left_join(df_ts_slopes, dat_pr)

fB2<-fB2%>%
  group_by(stock_code) %>%
  summarise(SmoltAge = unique(SmoltAge), 
            Slope=unique(slopes))
j<-fB2%>%
  group_by(SmoltAge) %>%
  summarise(value=length(unique(stock_code)))
fB22<-fB2%>%
  group_by(SmoltAge) %>%
  summarise(mean=mean(Slope), 
            std=std.error(Slope))
fB22 <- fB2 %>%
  mutate(
    SmoltAge = dplyr::recode(
      SmoltAge,
      "oceantype" = "Ocean Type",
      "streamtype" = "Stream Type"
    )
  )
plotsup1<-ggplot(fB22, aes(SmoltAge, Slope)) +
  geom_bar(stat = "summary", color="black")+
  stat_summary(fun.data = mean_se,geom = "errorbar", color="black") +
  labs(x="Life History", y= "Mean Increase in Jack Proportion per Year (Across All Locations)")+
  guides(fill = "none")+
  guides(color = "none")+
  
  theme_classic()+
  
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  guides(linetype = guide_legend(title = ""))+
  theme(axis.text.x = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+
  theme(axis.text.y = element_text(size=8,face="bold")) + theme(legend.position = "none")

ggarrange(plotsup1, plotsup2, labels = c("A", "B"),nrow=1, font.label = list(size=10))



library(plotrix)
std.error(df_ts_slopes$slopes)

mean(df_ts_slopes$slopes)
#SST
df_jacks<- dat_pr %>% dplyr::select(stock_code, year,mean_sst, prop_jacks) %>%
  filter(! (stock_code == "KLM"|
              stock_code == "ATN"|
              stock_code == "MSH"|
              stock_code == "QUE"|
              stock_code == "SUM"|
              stock_code == "ELW"
  ))

#Initialize an empty data frame to store the results
ts_slopes2 <- data.frame(stock_code = character(), 
                         slopes = numeric(), 
                         intercept = numeric(), 
                         p_value = numeric(), 
                         adj_r_squared = numeric(), 
                         std_error = numeric())

stock_id <- unique(df_jacks$stock_code)

#Loop through each Stock ID
for(stock in stock_id) {
  #Extract the time series for the current stock
  time_series_data <- subset(df_jacks, stock_code == stock)
  print(unique(time_series_data$stock_code))
  
  #Fit Theil-Sen to calculate Residuals and Detrend data
  model_fit <- mblm(prop_jacks ~mean_sst, repeated = F, data = time_series_data)
  summary(model_fit)
  
  slope <- model_fit$coefficients[2]
  int <- model_fit$coefficients[1]
  p <- summary(model_fit)$coefficients["mean_sst", 4]
  r2 <- summary(model_fit)$adj.r.squared
  std_error <- summary(model_fit)$coefficients["mean_sst", 2]
  df <- summary(model_fit)$df[2] 
  
  #Append the results
  ts_slopes2 <- rbind(ts_slopes2, data.frame(stock_code = stock, DF = df, slopes = slope, intercept = int, p_value = p, adj_r_squared = r2, std_error = std_error))
}

ts_slopes2$t_value <- qt(0.975, df = ts_slopes2$DF)

df_ts_slopes2 <- ts_slopes2 %>%
  mutate(conf_int = t_value * std_error) %>%
  arrange(stock_code)

df_ts_mean_slopes2 <- ts_slopes2 %>%
  mutate(count = n()) %>%
  reframe(stock_code = "Mean Slope",
          DF = NA,
          count = mean(count),
          mean_slope = mean(slopes),
          intercept = NA,
          p_value = NA,
          adj_r_squared = NA,
          std_error = NA,
          t_value = NA,
          conf_int = sd(slopes)) %>%
  dplyr::select(-count) %>%
  rename(slopes = mean_slope)

df_ts_slopes2$stock_code <- factor(df_ts_slopes2$stock_code, levels = df_ts_slopes2$stock_code)

df_all_slopes2 <- rbind(df_ts_slopes2, df_ts_mean_slopes2)
unique(df_all_slopes2$stock_code)


f2 <- df_ts_slopes2 %>% filter(slopes>0)
length(df_ts_slopes2$slopes)
mean(df_ts_slopes2$slopes)
std.error(df_ts_slopes2$slopes)
20/35
library(dplyr)

fB<-left_join(f2, dat_pr)
fB$SmoltAge
length(unique(fB$stock_code))
fB%>%
  group_by(SmoltAge) %>%
  summarise(value= length(unique(stock_code)))
Fb2<-fB%>%
  group_by(stock_code) %>%
  summarise(SmoltAge = unique(SmoltAge), 
            Slope=unique(slopes))
Fb2%>%
  group_by(SmoltAge) %>%
  summarise(mean=mean(Slope))


j<-dplyr::intersect(f$stock_code,f2$stock_code)
a<-c(f$stock_code,f2$stock_code)
a<-unique(a)
#remotes::install_github("EricABonk/eDNA-EF-Meta-Analysis")
library(AccCon)
length(j)
length(a)
j<-f2$stock_code
a<-f$stock_code
j<-data.frame(Location=c(j))
a<-data.frame(Location=c(a))

j$Value<-1
a$Value<-1

Overall<-Accuracy_Consistency(j, a,"")
length(j$Location)
18/20
length(a$Location)
length(j)/length(a)
Overall<-Accuracy_Consistency( a,j,"")
library(plotrix)
std.error(df_ts_slopes$slopes)
df_all_slopes2$Relationship<-"Mean SST"
df_all_slopes2$Type<-"Proportion of Jacks"
df_all_slopes$Relationship<-"Year"
df_all_slopes$Type<-"Proportion of Jacks"
df_all_slopes2_A<-df_all_slopes2
df_all_slopes_A<-df_all_slopes
sites
sites$stock_code<-sites$location

f<-left_join(df_all_slopes,sites)

f <- f %>%
  arrange(Group, stock_code) %>%
  mutate(stock_code_ordered = factor(stock_code, levels = rev(unique(stock_code))))
y_levels <- levels(f$stock_code_ordered)


prop_jacks_other<-ggplot() +
  geom_point(data = f, aes( y = factor(stock_code_ordered, levels = y_levels), x = slopes), fill="black", shape=21, position = position_dodge2(width = 1)) +
  geom_errorbarh(data = f, aes(y = fct_rev(stock_code), xmin = slopes - conf_int, xmax = slopes + conf_int),position = position_dodge2(width = 1), size=1, color="black")+
  geom_errorbarh(data = f, aes(y = fct_rev(stock_code), xmin = slopes - conf_int, xmax = slopes + conf_int, color=as.factor(Group)),position = position_dodge2(width = 1))+
  geom_vline(xintercept = 0, linetype = "dashed", color = "black") +
  labs(x = "Theil-Sen Slope Proportion of Jacks and Year", y = "Stock Code") +
  guides(fill = "none")+
  guides(color = "none")+
  
  theme_classic()+
  
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  guides(linetype = guide_legend(title = ""))+
  theme(axis.text.x = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+
  theme(axis.text.y = element_text(size=8,face="bold")) + theme(legend.position = "none")


#Plot Slopes by Stock Code
f<-left_join(df_all_slopes2,sites)

f <- f %>%
  arrange(Group, stock_code) %>%
  mutate(stock_code_ordered = factor(stock_code, levels = rev(unique(stock_code))))

prop_jacksB_other<-ggplot() +
  geom_point(data = f, aes( y = factor(stock_code_ordered, levels = y_levels), x = slopes), fill="black", shape=21, position = position_dodge2(width = 1)) +
  geom_errorbarh(data = f, aes(y = fct_rev(stock_code), xmin = slopes - conf_int, xmax = slopes + conf_int),position = position_dodge2(width = 1), color="black")+
  
  geom_vline(xintercept = 0, linetype = "dashed", color = "black") +
  labs(x = "Theil-Sen Slope Proportion of Jacks and Mean SST", y = "Stock Code") +
  
  theme_classic()+
  guides(fill = "none")+
  guides(color = "none")+
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  guides(linetype = guide_legend(title = ""))+
  theme(axis.text.x = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+
  theme(axis.text.y = element_text(size=8,face="bold"))+  theme(legend.position = "none")

ggarrange(prop_jacks_other, prop_jacksB_other)

prop_jacks<-ggplot() +
  geom_point(data = df_all_slopes, aes(y = fct_rev(stock_code), x = slopes, color=Relationship, fill=Relationship), shape=21, position = position_dodge2(width = 1)) +
  geom_errorbarh(data = df_all_slopes, aes(y = fct_rev(stock_code), xmin = slopes - conf_int, xmax = slopes + conf_int, color=Relationship), 
                 position = position_dodge2(width = 1))+
  geom_vline(xintercept = 0, linetype = "dashed", color = "black") +
  labs(x = "Theil-Sen Slope Proportion of Jacks and Year", y = "Stock Code") +
  guides(fill = "none")+
  guides(color = "none")+
  scale_color_grey()+
  scale_fill_grey()+
  theme_classic()+
  
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  guides(linetype = guide_legend(title = ""))+
  theme(axis.text.x = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+
  theme(axis.text.y = element_text(size=8,face="bold"))
?geom_vline()

df_lines <- df_all_slopes %>%
  filter(Relationship == "Year", stock_code != "Mean Slope") %>%
  mutate(
    x_start = 1971,
    x_end = 2016,
    y_start = slopes * x_start + intercept,
    y_end = slopes * x_end + intercept
  )

df_mean <- df_lines %>%
  summarise(
    x_start = mean(x_start),
    x_end = mean(x_end),
    y_start = mean(y_start),
    y_end = mean(y_end)
  )

FIG3_line1<-ggplot(df_lines, aes(color = stock_code)) +
  geom_segment(
    aes(
      x = x_start,
      xend = x_end,
      y = y_start,
      yend = y_end,
      group = stock_code
    )
  ) +
  geom_segment(
    data = df_mean,
    aes(
      x = x_start,
      xend = x_end,
      y = y_start,
      yend = y_end
    ),
    color = "black", size=1.5
  ) +
  labs(
    x = "Theil-Sen Lines for Proportion of Jacks and Year",
    y = "Stock Code"
  ) +
  theme_classic() +
  theme(
    legend.text = element_text(size = 8, face = "bold"),
    legend.key.size = unit(.2, "cm"),
    legend.title = element_text(size = 8, face = "bold"),
    axis.text.x = element_text(size = 8, face = "bold"),
    axis.title = element_text(size = 8, face = "bold"),
    axis.text.y = element_text(size = 8, face = "bold")
  ) +
  guides(color = guide_legend(title = "Location"))

df_lines <- df_all_slopes2 %>%
  filter(Relationship == "Mean SST", stock_code != "Mean Slope") %>%
  mutate(
    x_start = 9,
    x_end = 15,
    y_start = slopes * x_start + intercept,
    y_end = slopes * x_end + intercept
  )

df_mean <- df_lines %>%
  summarise(
    x_start = mean(x_start),
    x_end = mean(x_end),
    y_start = mean(y_start),
    y_end = mean(y_end)
  )

FIG3_line2<-ggplot(df_lines, aes(color = stock_code)) +
  geom_segment(
    aes(
      x = x_start,
      xend = x_end,
      y = y_start,
      yend = y_end,
      group = stock_code
    )
  ) +
  geom_segment(
    data = df_mean,
    aes(
      x = x_start,
      xend = x_end,
      y = y_start,
      yend = y_end
    ),
    color = "black", size=1.5
  ) +
  labs(
    x = "Theil-Sen Lines for Proportion of Jacks and Mean SST",
    y = "Stock Code"
  ) +
  theme_classic() +
  theme(
    legend.text = element_text(size = 8, face = "bold"),
    legend.key.size = unit(.2, "cm"),
    legend.title = element_text(size = 8, face = "bold"),
    axis.text.x = element_text(size = 8, face = "bold"),
    axis.title = element_text(size = 8, face = "bold"),
    axis.text.y = element_text(size = 8, face = "bold")
  ) +
  guides(color = guide_legend(title = "Location"))

ggarrange(FIG3_line1,FIG3_line2, common.legend = TRUE, legend = "right")
prop_jacksB<-ggplot() +
  geom_point(data = df_all_slopes2, aes(y = fct_rev(stock_code), x = slopes, color=Relationship, fill=Relationship), shape=21, position = position_dodge2(width = 1)) +
  geom_errorbarh(data = df_all_slopes2, aes(y = fct_rev(stock_code), xmin = slopes - conf_int, xmax = slopes + conf_int, color=Relationship), 
                 position = position_dodge2(width = 1))+
  geom_vline(xintercept = 0, linetype = "dashed", color = "black") +
  labs(x = "Theil-Sen Slope Proportion of Jacks and Mean SST", y = "Stock Code") +
  scale_color_grey()+
  scale_fill_grey()+
  theme_classic()+
  guides(fill = "none")+
  guides(color = "none")+
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  guides(linetype = guide_legend(title = ""))+
  theme(axis.text.x = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+
  theme(axis.text.y = element_text(size=8,face="bold"))
prop_jacks
df_ts_mean_slopes
class(df_jacks$year)
library(ggplot2)
#model_fit <- mblm(prop_jacks ~ year, repeated = F, data = df_jacks)
#summary(model_fit)

intercept<-model_fit$coefficients[1]
slope<-model_fit$coefficients[2]
m<-data.frame(intercept=intercept,slope=slope)

m$stock_code<-"All"
m$slope
mean(df_ts_slopes$slopes)
ggplot(df_jacks, aes(year,prop_jacks,color=stock_code)) +
  geom_point(alpha=0.25) +
  
  geom_abline(data = df_all_slopes, aes(intercept = intercept, slope =slopes, color=stock_code))+
  #geom_abline(data=m, aes(intercept = intercept, slope =slope),color="black", size=1)+
  labs(y = "Theil-Sen Slope Proportion of Jacks", x = "Stock Code") +
  theme_classic()+
  theme(legend.text =element_text(size = 8,face = "bold"))+
  guides(colour = guide_legend(title = "Stock Code",ncol = 1))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  guides(linetype = guide_legend(title = ""))+
  theme(axis.text.x = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+
  theme(axis.text.y = element_text(size=8,face="bold"))
df_jacks

8.049633e-04

#Number of Jacks ----

df_jacks<- dat_pr %>% dplyr::select(stock_code, year, jacks) %>%
  filter(! (stock_code == "KLM"|
              stock_code == "ATN"|
              stock_code == "MSH"|
              stock_code == "QUE"|
              stock_code == "SUM"|
              stock_code == "ELW"
  ))

#Initialize an empty data frame to store the results
ts_slopes <- data.frame(stock_code = character(), 
                        slopes = numeric(), 
                        intercept = numeric(), 
                        p_value = numeric(), 
                        adj_r_squared = numeric(), 
                        std_error = numeric())

stock_id <- unique(df_jacks$stock_code)

#Loop through each Stock ID
for(stock in stock_id) {
  #Extract the time series for the current stock
  time_series_data <- subset(df_jacks, stock_code == stock)
  print(unique(time_series_data$stock_code))
  
  #Fit Theil-Sen to calculate Residuals and Detrend data
  model_fit <- mblm(jacks ~ year, repeated = F, data = time_series_data)
  summary(model_fit)
  
  slope <- model_fit$coefficients[2]
  int <- model_fit$coefficients[1]
  p <- summary(model_fit)$coefficients["year", 4]
  r2 <- summary(model_fit)$adj.r.squared
  std_error <- summary(model_fit)$coefficients["year", 2]
  df <- summary(model_fit)$df[2] 
  
  #Append the results
  ts_slopes <- rbind(ts_slopes, data.frame(stock_code = stock, DF = df, slopes = slope, intercept = int, p_value = p, adj_r_squared = r2, std_error = std_error))
}


ts_slopes$t_value <- qt(0.975, df = ts_slopes$DF)

df_ts_slopes <- ts_slopes %>%
  mutate(conf_int = t_value * std_error) %>%
  arrange(stock_code)

df_ts_mean_slopes <- ts_slopes %>%
  mutate(count = n()) %>%
  reframe(stock_code = "Mean Slope",
          DF = NA,
          count = mean(count),
          mean_slope = mean(slopes),
          intercept = NA,
          p_value = NA,
          adj_r_squared = NA,
          std_error = NA,
          t_value = NA,
          conf_int = sd(slopes)) %>%
  dplyr::select(-count) %>%
  rename(slopes = mean_slope)

df_ts_slopes$stock_code <- factor(df_ts_slopes$stock_code, levels = df_ts_slopes$stock_code)
mean(df_ts_slopes$slopes)
std.error(df_ts_slopes$slopes)
max(df_ts_slopes$slopes)
median(df_ts_slopes$slopes)
min(df_ts_slopes$slopes)
f1 <- df_ts_slopes %>% filter(slopes>0)

df_all_slopes <- rbind(df_ts_slopes, df_ts_mean_slopes)
length(intersect(f$stock_code, f1$stock_code))
length(dplyr::intersect(f$stock_code, f1$stock_code))
f1



#remotes::install_github("EricABonk/eDNA-EF-Meta-Analysis")
library(AccCon)

j<-f1$stock_code
a<-f$stock_code
j<-data.frame(Location=c(j))
a<-data.frame(Location=c(a))

j$Value<-1
a$Value<-1

Overall<-Accuracy_Consistency(j, a,"")
length(j$Location)
18/20
length(a$Location)
length(j)/length(a)
Overall<-Accuracy_Consistency( a,j,"")
library(plotrix)


#SST
df_jacks<- dat_pr %>% dplyr::select(stock_code, year,mean_sst, jacks) %>%
  filter(! (stock_code == "KLM"|
              stock_code == "ATN"|
              stock_code == "MSH"|
              stock_code == "QUE"|
              stock_code == "SUM"|
              stock_code == "ELW"
  ))

#Initialize an empty data frame to store the results
ts_slopes2 <- data.frame(stock_code = character(), 
                         slopes = numeric(), 
                         intercept = numeric(), 
                         p_value = numeric(), 
                         adj_r_squared = numeric(), 
                         std_error = numeric())

stock_id <- unique(df_jacks$stock_code)

#Loop through each Stock ID
for(stock in stock_id) {
  #Extract the time series for the current stock
  time_series_data <- subset(df_jacks, stock_code == stock)
  print(unique(time_series_data$stock_code))
  
  #Fit Theil-Sen to calculate Residuals and Detrend data
  model_fit <- mblm(jacks ~mean_sst, repeated = F, data = time_series_data)
  summary(model_fit)
  
  slope <- model_fit$coefficients[2]
  int <- model_fit$coefficients[1]
  p <- summary(model_fit)$coefficients["mean_sst", 4]
  r2 <- summary(model_fit)$adj.r.squared
  std_error <- summary(model_fit)$coefficients["mean_sst", 2]
  df <- summary(model_fit)$df[2] 
  
  #Append the results
  ts_slopes2 <- rbind(ts_slopes2, data.frame(stock_code = stock, DF = df, slopes = slope, intercept = int, p_value = p, adj_r_squared = r2, std_error = std_error))
}

ts_slopes2$t_value <- qt(0.975, df = ts_slopes2$DF)

df_ts_slopes2 <- ts_slopes2 %>%
  mutate(conf_int = t_value * std_error) %>%
  arrange(stock_code)

df_ts_mean_slopes2 <- ts_slopes2 %>%
  mutate(count = n()) %>%
  reframe(stock_code = "Mean Slope",
          DF = NA,
          count = mean(count),
          mean_slope = mean(slopes),
          intercept = NA,
          p_value = NA,
          adj_r_squared = NA,
          std_error = NA,
          t_value = NA,
          conf_int = sd(slopes)) %>%
  dplyr::select(-count) %>%
  rename(slopes = mean_slope)

df_ts_slopes2$stock_code <- factor(df_ts_slopes2$stock_code, levels = df_ts_slopes2$stock_code)

df_all_slopes2 <- rbind(df_ts_slopes2, df_ts_mean_slopes2)
unique(df_all_slopes2$stock_code)


mean(df_ts_slopes2$slopes)
std.error(df_ts_slopes2$slopes)

f2 <- df_ts_slopes2 %>% filter(slopes>0)
length(f2$slopes)
19/35
20/35
library(plotrix)
std.error(df_ts_slopes2$slopes)
df_all_slopes2$Relationship<-"Mean SST"
df_all_slopes2$Type<-"Number of Jacks"
df_all_slopes$Relationship<-"Year"
df_all_slopes$Type<-"Number of Jacks"
df_all_slopes2_B<-df_all_slopes2
df_all_slopes_B<-df_all_slopes


f<-left_join(df_all_slopes,sites)

f <- f %>%
  arrange(Group, stock_code) %>%
  mutate(stock_code_ordered = factor(stock_code, levels = rev(unique(stock_code))))

Number_jacks_other<-ggplot() +
  geom_point(data = f, aes( y = factor(stock_code_ordered, levels = y_levels), x = slopes), fill="black", shape=21, position = position_dodge2(width = 1)) +
  geom_errorbarh(data = f, aes(y = fct_rev(stock_code), xmin = slopes - conf_int, xmax = slopes + conf_int),position = position_dodge2(width = 1), size=1, color="black")+
  geom_errorbarh(data = f, aes(y = fct_rev(stock_code), xmin = slopes - conf_int, xmax = slopes + conf_int, color=as.factor(Group)),position = position_dodge2(width = 1))+
  geom_vline(xintercept = 0, linetype = "dashed", color = "black") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "black") +
  labs(x = "Theil-Sen Slope Number of Jacks and Year", y = "Stock Code") +
  theme_classic()+
  guides(fill = "none")+
  guides(color = "none")+
  
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  guides(linetype = guide_legend(title = ""))+
  theme(axis.text.x = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+
  theme(axis.text.y = element_text(size=8,face="bold"))+  theme(legend.position = "none")

#Plot Slopes by Stock Code
Number_jacks<-ggplot() +
  geom_point(data = df_all_slopes, aes(y = fct_rev(stock_code), x = slopes, color=Relationship, fill=Relationship), shape=21, position = position_dodge2(width = 1)) +
  geom_errorbarh(data = df_all_slopes, aes(y = fct_rev(stock_code), xmin = slopes - conf_int, xmax = slopes + conf_int, color=Relationship), 
                 position = position_dodge2(width = 1))+
  scale_fill_grey()+
  scale_color_grey()+
  geom_vline(xintercept = 0, linetype = "dashed", color = "black") +
  labs(x = "Theil-Sen Slope Number of Jacks and Year", y = "Stock Code") +
  theme_classic()+
  guides(fill = "none")+
  guides(color = "none")+
  
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  guides(linetype = guide_legend(title = ""))+
  theme(axis.text.x = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+
  theme(axis.text.y = element_text(size=8,face="bold"))


f<-left_join(df_all_slopes2,sites)

f <- f %>%
  arrange(Group, stock_code) %>%
  mutate(stock_code_ordered = factor(stock_code, levels = rev(unique(stock_code))))

Number_jacksB_other<-ggplot() +
  geom_point(data = f, aes( y = factor(stock_code_ordered, levels = y_levels), x = slopes), fill="black", shape=21, position = position_dodge2(width = 1)) +
  geom_errorbarh(data = f, aes(y = fct_rev(stock_code), xmin = slopes - conf_int, xmax = slopes + conf_int),position = position_dodge2(width = 1), size=1, color="black")+
  geom_errorbarh(data = f, aes(y = fct_rev(stock_code), xmin = slopes - conf_int, xmax = slopes + conf_int, color=as.factor(Group)),position = position_dodge2(width = 1))+
  geom_vline(xintercept = 0, linetype = "dashed", color = "black") +
  labs(x = "Theil-Sen Slope Number of Jacks and Mean SST", y = "Stock Code") +
  theme_classic()+
  guides(fill = "none")+
  guides(color = "none")+
  
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  guides(linetype = guide_legend(title = ""))+
  theme(axis.text.x = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+
  theme(axis.text.y = element_text(size=8,face="bold"))



Number_jacksB<-ggplot() +
  geom_point(data = df_all_slopes2, aes(y = fct_rev(stock_code), x = slopes, color=Relationship, fill=Relationship), shape=21, position = position_dodge2(width = 1)) +
  geom_errorbarh(data = df_all_slopes2, aes(y = fct_rev(stock_code), xmin = slopes - conf_int, xmax = slopes + conf_int, color=Relationship), 
                 position = position_dodge2(width = 1))+
  scale_fill_grey()+
  scale_color_grey()+
  geom_vline(xintercept = 0, linetype = "dashed", color = "black") +
  labs(x = "Theil-Sen Slope Number of Jacks and Mean SST", y = "Stock Code") +
  theme_classic()+
  guides(fill = "none")+
  guides(color = "none")+
  
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  guides(linetype = guide_legend(title = ""))+
  theme(axis.text.x = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+
  theme(axis.text.y = element_text(size=8,face="bold"))

# Number of adults ----
df_adults<- dat_pr %>% dplyr::select(stock_code, year, adults) %>%
  filter(! (stock_code == "KLM"|
              stock_code == "ATN"|
              stock_code == "MSH"|
              stock_code == "QUE"|
              stock_code == "SUM"|
              stock_code == "ELW"
  ))

#Initialize an empty data frame to store the results
ts_slopes <- data.frame(stock_code = character(), 
                        slopes = numeric(), 
                        intercept = numeric(), 
                        p_value = numeric(), 
                        adj_r_squared = numeric(), 
                        std_error = numeric())

stock_id <- unique(df_adults$stock_code)

#Loop through each Stock ID
for(stock in stock_id) {
  #Extract the time series for the current stock
  time_series_data <- subset(df_adults, stock_code == stock)
  print(unique(time_series_data$stock_code))
  
  #Fit Theil-Sen to calculate Residuals and Detrend data
  model_fit <- mblm(adults ~ year, repeated = F, data = time_series_data)
  summary(model_fit)
  
  slope <- model_fit$coefficients[2]
  int <- model_fit$coefficients[1]
  p <- summary(model_fit)$coefficients["year", 4]
  r2 <- summary(model_fit)$adj.r.squared
  std_error <- summary(model_fit)$coefficients["year", 2]
  df <- summary(model_fit)$df[2] 
  
  #Append the results
  ts_slopes <- rbind(ts_slopes, data.frame(stock_code = stock, DF = df, slopes = slope, intercept = int, p_value = p, adj_r_squared = r2, std_error = std_error))
}


ts_slopes$t_value <- qt(0.975, df = ts_slopes$DF)

df_ts_slopes <- ts_slopes %>%
  mutate(conf_int = t_value * std_error) %>%
  arrange(stock_code)

df_ts_mean_slopes <- ts_slopes %>%
  mutate(count = n()) %>%
  reframe(stock_code = "Mean Slope",
          DF = NA,
          count = mean(count),
          mean_slope = mean(slopes),
          intercept = NA,
          p_value = NA,
          adj_r_squared = NA,
          std_error = NA,
          t_value = NA,
          conf_int = sd(slopes)) %>%
  dplyr::select(-count) %>%
  rename(slopes = mean_slope)

df_ts_slopes$stock_code <- factor(df_ts_slopes$stock_code, levels = df_ts_slopes$stock_code)

df_all_slopes <- rbind(df_ts_slopes, df_ts_mean_slopes)
mean(df_ts_slopes$slopes)
std.error(df_ts_slopes$slopes)
max(df_ts_slopes$slopes)
median(df_ts_slopes$slopes)
min(df_ts_slopes$slopes)
f3 <- df_ts_slopes %>% filter(slopes>0)
z<-intersect(f$stock_code, f1$stock_code)
z<-as.data.frame(z)
length(intersect(z$z,f3$stock_code))
intersect_f1_f2 <- intersect(f1$stock_code, f2$stock_code)
# Step 2: Find intersection with f
final_intersection <- intersect(intersect_f1_f2, f$stock_code)
# Step 3: Get the length of the final intersection
length(final_intersection)



#SST
df_jacks<- dat_pr %>% dplyr::select(stock_code, year,mean_sst, adults) %>%
  filter(! (stock_code == "KLM"|
              stock_code == "ATN"|
              stock_code == "MSH"|
              stock_code == "QUE"|
              stock_code == "SUM"|
              stock_code == "ELW"
  ))

#Initialize an empty data frame to store the results
ts_slopes2 <- data.frame(stock_code = character(), 
                         slopes = numeric(), 
                         intercept = numeric(), 
                         p_value = numeric(), 
                         adj_r_squared = numeric(), 
                         std_error = numeric())

stock_id <- unique(df_jacks$stock_code)

#Loop through each Stock ID
for(stock in stock_id) {
  #Extract the time series for the current stock
  time_series_data <- subset(df_jacks, stock_code == stock)
  print(unique(time_series_data$stock_code))
  
  #Fit Theil-Sen to calculate Residuals and Detrend data
  model_fit <- mblm(adults ~mean_sst, repeated = F, data = time_series_data)
  summary(model_fit)
  
  slope <- model_fit$coefficients[2]
  int <- model_fit$coefficients[1]
  p <- summary(model_fit)$coefficients["mean_sst", 4]
  r2 <- summary(model_fit)$adj.r.squared
  std_error <- summary(model_fit)$coefficients["mean_sst", 2]
  df <- summary(model_fit)$df[2] 
  
  #Append the results
  ts_slopes2 <- rbind(ts_slopes2, data.frame(stock_code = stock, DF = df, slopes = slope, intercept = int, p_value = p, adj_r_squared = r2, std_error = std_error))
}

ts_slopes2$t_value <- qt(0.975, df = ts_slopes2$DF)

df_ts_slopes2 <- ts_slopes2 %>%
  mutate(conf_int = t_value * std_error) %>%
  arrange(stock_code)

df_ts_mean_slopes2 <- ts_slopes2 %>%
  mutate(count = n()) %>%
  reframe(stock_code = "Mean Slope",
          DF = NA,
          count = mean(count),
          mean_slope = mean(slopes),
          intercept = NA,
          p_value = NA,
          adj_r_squared = NA,
          std_error = NA,
          t_value = NA,
          conf_int = sd(slopes)) %>%
  dplyr::select(-count) %>%
  rename(slopes = mean_slope)

df_ts_slopes2$stock_code <- factor(df_ts_slopes2$stock_code, levels = df_ts_slopes2$stock_code)

df_all_slopes2 <- rbind(df_ts_slopes2, df_ts_mean_slopes2)
unique(df_all_slopes2$stock_code)

mean(df_ts_slopes2$slopes)
std.error(df_ts_slopes2$slopes)
f2 <- df_ts_slopes2 %>% filter(slopes>0)
length(f2$slopes)
20/35

library(plotrix)
std.error(df_ts_slopes2$slopes)
df_all_slopes2$Relationship<-"Mean SST"
df_all_slopes2$Type<-"Number of Adults"
df_all_slopes$Relationship<-"Year"
df_all_slopes$Type<-"Number of Adults"
df_all_slopes2_C<-df_all_slopes2
df_all_slopes_C<-df_all_slopes


f<-left_join(df_all_slopes,sites)

f <- f %>%
  arrange(Group, stock_code) %>%
  mutate(stock_code_ordered = factor(stock_code, levels = rev(unique(stock_code))))

Number_adults_other<-ggplot() +
  geom_point(data = f, aes( y = factor(stock_code_ordered, levels = y_levels), x = slopes), fill="black", shape=21, position = position_dodge2(width = 1)) +
  geom_errorbarh(data = f, aes(y = fct_rev(stock_code), xmin = slopes - conf_int, xmax = slopes + conf_int),position = position_dodge2(width = 1), size=1, color="black")+
  geom_errorbarh(data = f, aes(y = fct_rev(stock_code), xmin = slopes - conf_int, xmax = slopes + conf_int, color=as.factor(Group)),position = position_dodge2(width = 1))+
  geom_vline(xintercept = 0, linetype = "dashed", color = "black") +
  labs(x = "Theil-Sen Slope Number of Adults and Year", y = "Stock Code") +
  theme_classic()+
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  guides(linetype = guide_legend(title = ""))+
  theme(axis.text.x = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+
  theme(axis.text.y = element_text(size=8,face="bold"))+
  theme(legend.position = "none")




#Plot Slopes by Stock Code
Number_adults<-ggplot() +
  geom_point(data = df_all_slopes, aes(y = fct_rev(stock_code), x = slopes, color=Relationship, fill=Relationship), shape=21, position = position_dodge2(width = 1)) +
  geom_errorbarh(data = df_all_slopes, aes(y = fct_rev(stock_code), xmin = slopes - conf_int, xmax = slopes + conf_int, color=Relationship), 
                 position = position_dodge2(width = 1))+
  scale_fill_grey()+
  scale_color_grey()+
  guides(fill = "none")+
  guides(color = "none")+
  geom_vline(xintercept = 0, linetype = "dashed", color = "black") +
  labs(x = "Theil-Sen Slope Number of Adults and Year", y = "Stock Code") +
  theme_classic()+
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  guides(linetype = guide_legend(title = ""))+
  theme(axis.text.x = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+
  theme(axis.text.y = element_text(size=8,face="bold"))

Number_adultsB<-ggplot() +
  geom_point(data = df_all_slopes2, aes(y = fct_rev(stock_code), x = slopes, color=Relationship, fill=Relationship), shape=21, position = position_dodge2(width = 1)) +
  geom_errorbarh(data = df_all_slopes2, aes(y = fct_rev(stock_code), xmin = slopes - conf_int, xmax = slopes + conf_int, color=Relationship), 
                 position = position_dodge2(width = 1))+
  scale_fill_grey()+
  scale_color_grey()+
  guides(fill = "none")+
  guides(color = "none")+
  geom_vline(xintercept = 0, linetype = "dashed", color = "black") +
  labs(x = "Theil-Sen Slope Number of Adults and Mean SST", y = "Stock Code") +
  theme_classic()+
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  guides(linetype = guide_legend(title = ""))+
  theme(axis.text.x = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+
  theme(axis.text.y = element_text(size=8,face="bold"))
#Number total----


df_total<- dat_pr %>% dplyr::select(stock_code, year, total) %>%
  filter(! (stock_code == "KLM"|
              stock_code == "ATN"|
              stock_code == "MSH"|
              stock_code == "QUE"|
              stock_code == "SUM"|
              stock_code == "ELW"
  ))

#Initialize an empty data frame to store the results
ts_slopes <- data.frame(stock_code = character(), 
                        slopes = numeric(), 
                        intercept = numeric(), 
                        p_value = numeric(), 
                        adj_r_squared = numeric(), 
                        std_error = numeric())

stock_id <- unique(df_total$stock_code)

#Loop through each Stock ID
for(stock in stock_id) {
  #Extract the time series for the current stock
  time_series_data <- subset(df_total, stock_code == stock)
  print(unique(time_series_data$stock_code))
  
  #Fit Theil-Sen to calculate Residuals and Detrend data
  model_fit <- mblm(total ~ year, repeated = F, data = time_series_data)
  summary(model_fit)
  
  slope <- model_fit$coefficients[2]
  int <- model_fit$coefficients[1]
  p <- summary(model_fit)$coefficients["year", 4]
  r2 <- summary(model_fit)$adj.r.squared
  std_error <- summary(model_fit)$coefficients["year", 2]
  df <- summary(model_fit)$df[2] 
  
  #Append the results
  ts_slopes <- rbind(ts_slopes, data.frame(stock_code = stock, DF = df, slopes = slope, intercept = int, p_value = p, adj_r_squared = r2, std_error = std_error))
}


ts_slopes$t_value <- qt(0.975, df = ts_slopes$DF)

df_ts_slopes <- ts_slopes %>%
  mutate(conf_int = t_value * std_error) %>%
  arrange(stock_code)

df_ts_mean_slopes <- ts_slopes %>%
  mutate(count = n()) %>%
  reframe(stock_code = "Mean Slope",
          DF = NA,
          count = mean(count),
          mean_slope = mean(slopes),
          intercept = NA,
          p_value = NA,
          adj_r_squared = NA,
          std_error = NA,
          t_value = NA,
          conf_int = sd(slopes)) %>%
  dplyr::select(-count) %>%
  rename(slopes = mean_slope)

df_ts_slopes$stock_code <- factor(df_ts_slopes$stock_code, levels = df_ts_slopes$stock_code)

df_all_slopes <- rbind(df_ts_slopes, df_ts_mean_slopes)
mean(df_ts_slopes$slopes)
std.error(df_ts_slopes$slopes)
max(df_ts_slopes$slopes)
median(df_ts_slopes$slopes)
min(df_ts_slopes$slopes)
f4 <- df_ts_slopes %>% filter(slopes>0)
length(f$slopes)


length(intersect(f2$stock_code, f4$stock_code))
length(f$slopes)
intersect_f1_f2 <- intersect(f1$stock_code, f2$stock_code)
# Step 2: Find intersection with f
intersect_f1_f2 <- intersect(intersect_f1_f2, f$stock_code)
final_intersection <- intersect(intersect_f1_f2, f4$stock_code)
# Step 3: Get the length of the final intersection
length(final_intersection)


#SST
df_jacks<- dat_pr %>% dplyr::select(stock_code, year,mean_sst, total) %>%
  filter(! (stock_code == "KLM"|
              stock_code == "ATN"|
              stock_code == "MSH"|
              stock_code == "QUE"|
              stock_code == "SUM"|
              stock_code == "ELW"
  ))

#Initialize an empty data frame to store the results
ts_slopes2 <- data.frame(stock_code = character(), 
                         slopes = numeric(), 
                         intercept = numeric(), 
                         p_value = numeric(), 
                         adj_r_squared = numeric(), 
                         std_error = numeric())

stock_id <- unique(df_jacks$stock_code)

#Loop through each Stock ID
for(stock in stock_id) {
  #Extract the time series for the current stock
  time_series_data <- subset(df_jacks, stock_code == stock)
  print(unique(time_series_data$stock_code))
  
  #Fit Theil-Sen to calculate Residuals and Detrend data
  model_fit <- mblm(total ~mean_sst, repeated = F, data = time_series_data)
  summary(model_fit)
  
  slope <- model_fit$coefficients[2]
  int <- model_fit$coefficients[1]
  p <- summary(model_fit)$coefficients["mean_sst", 4]
  r2 <- summary(model_fit)$adj.r.squared
  std_error <- summary(model_fit)$coefficients["mean_sst", 2]
  df <- summary(model_fit)$df[2] 
  
  #Append the results
  ts_slopes2 <- rbind(ts_slopes2, data.frame(stock_code = stock, DF = df, slopes = slope, intercept = int, p_value = p, adj_r_squared = r2, std_error = std_error))
}

ts_slopes2$t_value <- qt(0.975, df = ts_slopes2$DF)

df_ts_slopes2 <- ts_slopes2 %>%
  mutate(conf_int = t_value * std_error) %>%
  arrange(stock_code)

df_ts_mean_slopes2 <- ts_slopes2 %>%
  mutate(count = n()) %>%
  reframe(stock_code = "Mean Slope",
          DF = NA,
          count = mean(count),
          mean_slope = mean(slopes),
          intercept = NA,
          p_value = NA,
          adj_r_squared = NA,
          std_error = NA,
          t_value = NA,
          conf_int = sd(slopes)) %>%
  dplyr::select(-count) %>%
  rename(slopes = mean_slope)

df_ts_slopes2$stock_code <- factor(df_ts_slopes2$stock_code, levels = df_ts_slopes2$stock_code)

df_all_slopes2 <- rbind(df_ts_slopes2, df_ts_mean_slopes2)
unique(df_all_slopes2$stock_code)
mean(df_ts_slopes2$slopes)
std.error(df_ts_slopes2$slopes)
f2 <- df_ts_slopes2 %>% filter(slopes>0)
length(f2$slopes)


library(plotrix)
std.error(df_ts_slopes2$slopes)
df_all_slopes2$Relationship<-"Mean SST"
df_all_slopes2$Type<-"Number of Total Chinook Salmon"
df_all_slopes$Relationship<-"Year"
df_all_slopes$Type<-"Number of Total Chinook Salmon"
df_all_slopes2_D<-df_all_slopes2
df_all_slopes_D<-df_all_slopes


f<-left_join(df_all_slopes,sites)

f <- f %>%
  arrange(Group, stock_code) %>%
  mutate(stock_code_ordered = factor(stock_code, levels = rev(unique(stock_code))))

Number_total_other<-ggplot() +
  geom_point(data = f, aes( y = factor(stock_code_ordered, levels = y_levels), x = slopes), fill="black", shape=21, position = position_dodge2(width = 1)) +
  geom_errorbarh(data = f, aes(y = fct_rev(stock_code), xmin = slopes - conf_int, xmax = slopes + conf_int),position = position_dodge2(width = 1), size=1, color="black")+
  geom_errorbarh(data = f, aes(y = fct_rev(stock_code), xmin = slopes - conf_int, xmax = slopes + conf_int, color=as.factor(Group)),position = position_dodge2(width = 1))+
  geom_vline(xintercept = 0, linetype = "dashed", color = "black") +
  labs(x = "Theil-Sen Slope Number of Total Chinook Salmon and Year", y = "Stock Code") +
  theme_classic()+
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  guides(linetype = guide_legend(title = ""))+
  theme(axis.text.x = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+
  theme(axis.text.y = element_text(size=8,face="bold"))+
  theme(legend.position = "none")



#Plot Slopes by Stock Code
Number_total<-ggplot() +
  
  geom_point(data = df_all_slopes, aes(y = fct_rev(stock_code), x = slopes, color=Relationship, fill=Relationship), shape=21, position = position_dodge2(width = 1)) +
  geom_errorbarh(data = df_all_slopes, aes(y = fct_rev(stock_code), xmin = slopes - conf_int, xmax = slopes + conf_int, color=Relationship), 
                 position = position_dodge2(width = 1))+
  scale_fill_grey()+
  scale_color_grey()+
  guides(fill = "none")+
  guides(color = "none")+
  geom_vline(xintercept = 0, linetype = "dashed", color = "black") +
  labs(x = "Theil-Sen Slope Number of Total Chinook Salmon and Year", y = "Stock Code") +
  theme_classic()+
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  guides(linetype = guide_legend(title = ""))+
  theme(axis.text.x = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+
  theme(axis.text.y = element_text(size=8,face="bold"))

Number_totalB<-ggplot() +
  
  geom_point(data = df_all_slopes2, aes(y = fct_rev(stock_code), x = slopes, color=Relationship, fill=Relationship), shape=21, position = position_dodge2(width = 1)) +
  geom_errorbarh(data = df_all_slopes2, aes(y = fct_rev(stock_code), xmin = slopes - conf_int, xmax = slopes + conf_int, color=Relationship), 
                 position = position_dodge2(width = 1))+
  scale_fill_grey()+
  scale_color_grey()+
  guides(fill = "none")+
  guides(color = "none")+
  geom_vline(xintercept = 0, linetype = "dashed", color = "black") +
  labs(x = "Theil-Sen Slope Number of Total Chinook Salmon and Mean SST", y = "Stock Code") +
  theme_classic()+
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  guides(linetype = guide_legend(title = ""))+
  theme(axis.text.x = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+
  theme(axis.text.y = element_text(size=8,face="bold"))
#Combine dataset
Year<-vctrs::vec_c(df_all_slopes_B,df_all_slopes_C,df_all_slopes_D)
SST<-vctrs::vec_c(df_all_slopes2_B,df_all_slopes2_C,df_all_slopes2_D)
Year$Dataframe<-"Year"
SST$Dataframe<-"SST"
c<-vctrs::vec_c(Year, SST)
P_good<-ggplot() +
  geom_point(data = c, aes(y = fct_rev(stock_code), x = slopes, color=Type, fill=Type,group = Type), shape=21,position = position_dodge2(width = 1))+
  geom_errorbarh(data = c, aes(y = fct_rev(stock_code), xmin = slopes - conf_int, xmax = slopes + conf_int, color=Type),position = position_dodge2(width = 1))+
  scale_fill_grey()+
  scale_color_grey()+
  geom_vline(xintercept = 0, linetype = "dashed", color = "black") +
  labs(x = "Theil-Sen Slope", y = "Stock Code") +
  theme_classic()+
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  guides(color = "none")+
  guides(fill = guide_legend(title = ""))+
  theme(axis.text.x = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+
  theme(axis.text.y = element_text(size=8,face="bold"))+facet_wrap(~ Dataframe,scales = "free_x") 

?position_dodge2()

Year_plotA<-ggplot() +
  geom_point(data = Year, aes(y = fct_rev(stock_code), x = slopes, color=Type, fill=Type), shape=21,position = position_dodge2(width = 1))+
  geom_errorbarh(data = Year, aes(y = fct_rev(stock_code), xmin = slopes - conf_int, xmax = slopes + conf_int, color=Type),position = position_dodge2(width = .5))+
  scale_fill_grey()+
  scale_color_grey()+
  geom_vline(xintercept = 0, linetype = "dashed", color = "black") +
  labs(x = "Theil-Sen Slope With Year", y = "Stock Code") +
  theme_classic()+
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  guides(color = "none")+
  guides(fill = guide_legend(title = ""))+
  theme(axis.text.x = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+
  theme(axis.text.y = element_text(size=8,face="bold"))


SST_plotA<-ggplot() +
  geom_point(data = SST, aes(y = fct_rev(stock_code), x = slopes, color=Type, fill=Type), shape=21,position = position_dodge2(width = 1))+
  geom_errorbarh(data = SST, aes(y = fct_rev(stock_code), xmin = slopes - conf_int, xmax = slopes + conf_int, color=Type),position = position_dodge2(width = .5))+
  scale_fill_grey()+
  scale_color_grey()+
  geom_vline(xintercept = 0, linetype = "dashed", color = "black") +
  labs(x = "Theil-Sen Slope With Mean SST", y = "Stock Code") +
  theme_classic()+
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  guides(linetype = guide_legend(title = ""))+
  theme(axis.text.x = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+
  guides(color = "none")+
  guides(fill = guide_legend(title = ""))+
  theme(axis.text.y = element_text(size=8,face="bold"))
Prop<-vctrs::vec_c(df_all_slopes_A,df_all_slopes2_A)

Prop_plot<-ggplot() +
  geom_point(data = Prop, aes(y = fct_rev(stock_code), x = slopes, color=Relationship, fill=Relationship), shape=21,position = position_dodge2(width = 1))+
  geom_errorbarh(data = Prop, aes(y = fct_rev(stock_code), xmin = slopes - conf_int, xmax = slopes + conf_int, color=Relationship),position = position_dodge2(width = .5))+
  scale_fill_grey()+
  scale_color_grey()+
  geom_vline(xintercept = 0, linetype = "dashed", color = "black") +
  labs(x = "Theil-Sen Slope Proportion of Jacks", y = "Stock Code") +
  theme_classic()+
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  guides(linetype = guide_legend(title = ""))+
  theme(axis.text.x = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+
  guides(color = "none")+
  guides(fill = guide_legend(title = ""))+
  theme(axis.text.y = element_text(size=8,face="bold"))
# Combine plots----
p<-ggarrange(Year_plotA,SST_plotA, labels = c("B", "C"),nrow=1, font.label = list(size=10))
p1<-ggarrange(Prop_plot,p, labels = c("A",""),ncol=1, font.label = list(size=10))
p1

p<-ggarrange(Prop_plot,Year_plotA,SST_plotA, labels = c("A","B", "C"),nrow=1, font.label = list(size=10))
p<-ggarrange(Prop_plot,P_good, labels = c("A","B"),nrow=1, font.label = list(size=10))
p<-ggarrange(Prop_plot,Year_plotA,SST_plotA, labels = c("A","B", "C"),ncol=1, font.label = list(size=10))



p<-ggarrange(Number_jacks, Number_adults, Number_total, labels = c("C", "D", "E"),font.label = list(size=10), nrow=1)
p1<-ggarrange(prop_jacks,prop_jacksB,labels = c("A","B"),font.label = list(size=10))
ggarrange(p1,p, ncol=1, font.label = list(size=10))


p<-ggarrange(Number_jacks_other, Number_adults_other, Number_total_other, labels = c("C", "D", "E"),font.label = list(size=10), nrow=1)
p1<-ggarrange(prop_jacks_other,prop_jacksB_other,labels = c("A","B"),font.label = list(size=10))
ggarrange(p1,p, ncol=1, font.label = list(size=10))





ggarrange(prop_jacks_other, Number_jacks_other, Number_adults_other,Number_total_other, labels = c("A","B", "C", "D"),font.label = list(size=10))
p1<-ggarrange(prop_jacks_other,prop_jacksB_other,labels = c("A","B"),font.label = list(size=10))
ggarrange(p1,p, ,ncol=1, font.label = list(size=10),labels = c("","","E"))

p<-ggarrange(Number_jacks_other, Number_adults_other, labels = c("C", "D"),font.label = list(size=10), nrow=1)
p1<-ggarrange(prop_jacks_other,prop_jacksB_other,labels = c("A","B"),font.label = list(size=10))
ggarrange(p1,p, Number_total_other,ncol=1, font.label = list(size=10),labels = c("","","E"))


p<-ggarrange(prop_jacks,Number_jacks,Number_adults, Number_total, labels = c("A", "B", "C", "D"),font.label = list(size=10))
p1<-ggarrange(Prop_plot,p, labels = c("A",""),ncol=1, font.label = list(size=10))

ggarrange(prop_jacksB_other,Number_jacksB,Number_adultsB, Number_totalB, labels = c("A","B", "C", "D"), font.label = list(size=10))


ggarrange(prop_jacks,Number_jacks,Number_adults, Number_total, labels = c("A", "B", "C", "D"),font.label = list(size=10))




p<-ggarrange(Number_jacks_other, Number_jacks_other, labels = c("C", "D"),font.label = list(size=10), nrow=1)
p1<-ggarrange(prop_jacks_other,Number_jacks_other, Number_jacks_other, Number_total_other,labels = c("A","B", "C", "D"),font.label = list(size=10))
ggarrange(p1,p, Number_total_other,ncol=1, font.label = list(size=10),labels = c("","","E"))
