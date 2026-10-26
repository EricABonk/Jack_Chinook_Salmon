# NPGO ---
library(readxl)
df_jacks <- read.csv("Data/dfo_chinook_final_final.csv", header = T)
NPGO<-read_excel("Data/NPGO index.xlsx")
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



NPGO<-NPGO%>%
  group_by(year) %>%
  summarise(NPGO = mean(NPGO))


dat_pr_NPGO<-left_join(dat_pr, NPGO)
    view(dat_pr_NPGO)  
    view(NPGO)
  
d<-dat_pr_NPGO%>%
      group_by(NPGO) %>%
      summarise(prop_jacks = mean(prop_jacks))
s<-lm(d$prop_jacks~d$NPGO)
summary(s)
    
shapiro.test(residuals(s))
    
plot(s, which = 1)
plot(s, which = 2)
plot(s, which = 1)
par(mfrow = c(2, 2))
    plot(s)
    
P1<-ggplot(dat_pr_NPGO, aes(y = prop_jacks, x = NPGO)) +
      geom_point(stat="summary", color="black")+
      stat_summary(fun.data = mean_se,  
                   geom = "errorbar", color="black")+
      geom_smooth(data=d,method="lm", se = F, color="black")+
      
      labs(x= "NPGO", y = "Mean Proportion of Jacks") +
      theme_classic()+
      
      scale_fill_grey()+
      theme(legend.text =element_text(size = 8,face = "bold"))+
      theme(legend.key.size = unit(.2, 'cm')) + 
      theme(legend.title = element_text(size = 8,face = "bold"))+
      guides(linetype = guide_legend(title = ""))+
      
      theme(axis.text.x = element_text(size=7,face="bold"))+
      theme(axis.text.y = element_text(size=7,face="bold"))+
      theme(axis.title = element_text(size = 7,face="bold")) 
    
    
    
    
    
    
    
    
    
    

d <- dat_pr_NPGO %>%
  mutate(NPGO_bin = floor(NPGO / 0.05) * 0.05)
d2<-d%>%
  group_by(NPGO_bin) %>%
  summarise(prop_jacks = mean(prop_jacks))

P2<-ggplot(d, aes(y = prop_jacks, x = NPGO_bin)) +
  geom_point(stat="summary", color="black")+
  stat_summary(fun.data = mean_se,  
               geom = "errorbar", color="black")+
  geom_smooth(data=d2,method="lm", se = F, color="black")+
  coord_cartesian(ylim = c(-0.4, 0.4)) +
  
  labs(x= "NPGO (0.05 Increments)", y = "Mean Proportion of Jacks") +
  theme_classic()+
  
  scale_fill_grey()+
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  guides(linetype = guide_legend(title = ""))+
  
  theme(axis.text.x = element_text(size=7,face="bold"))+
  theme(axis.text.y = element_text(size=7,face="bold"))+
  theme(axis.title = element_text(size = 7,face="bold"))
s <- lm(prop_jacks ~NPGO_bin, data = d2)
summary(s)
shapiro.test(residuals(s))

plot(s, which = 1)
plot(s, which = 2)
plot(s, which = 1)
par(mfrow = c(2, 2))
plot(s)

ggarrange(P1,P2)
