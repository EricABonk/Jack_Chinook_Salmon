#Supp plot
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

dat<-dat%>% filter(!prop_jacks %in% c(NA)) #make sure all NA's are removed incase we missed a site or something earlier 
length(unique(dat$stock_code)) # confirm 35 sites 
d<-dat%>%
  group_by(stock_code) %>%
  summarise(av_year = (length(unique(year))))
mean(d$av_year)  # Confirm 34.17143
range(dat_pr$year)# Confrim 1971 2016



range(dat$year)# Confrim 1971 2016
range(dat$prop_jacks) #confrim no NA should be 0.001 to 0.750
d<-dat%>%
  group_by(year) %>%
  summarise(av_stock= (length(unique(stock_code))))



ggplot(dat, aes(y = prop_jacks, x = year, color=Group)) +
  geom_point()+
 geom_line()+
  
  
  labs(x= "Year", y = "Proportion of Jacks") +
  theme_classic()+
  
  scale_fill_grey()+
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  guides(linetype = guide_legend(title = ""))+
  
  theme(axis.text.x = element_text(size=7,face="bold"))+
  theme(axis.text.y = element_text(size=7,face="bold"))+
  theme(axis.title = element_text(size = 7,face="bold"))+ facet_wrap(~location,scales = "free_y")
