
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
d<-dat_pr%>%
  group_by(year) %>%
  summarise(prop_jacks = mean(prop_jacks))
s<-lm(d$prop_jacks~d$year)
s$coefficients[2]

summary(s)



annual_means <- dat_pr %>%
  group_by(year) %>%
  summarise(
    mean_prop = mean(prop_jacks, na.rm = TRUE),
    n = sum(!is.na(prop_jacks)),
    sd = sd(prop_jacks, na.rm = TRUE),
    se = sd / sqrt(n)
  )
model_wls <- lm(
  mean_prop ~ year,
  data = annual_means,
  weights = n
)

summary(model_wls)



ggplot(annual_means, aes(x = year, y = mean_prop)) +
  geom_point(aes(size = n)) +
  geom_smooth(
    method = "lm",
    formula = y ~ x,
    aes(weight = n),
    se = TRUE
  ) +
  scale_y_continuous(labels = scales::percent) +
  labs(
    x = "Year",
    y = "Mean Jack Proportion",
    size = "Number of locations"
  ) +
  theme_classic()
shapiro.test(residuals(model_wls))



#Jackknife -----
jackknife_results <- map_dfr(
  unique(dat_pr$location),
  function(loc) {
    
    annual_means_jack <- dat_pr %>%
      filter(location != loc) %>%
      group_by(year) %>%
      summarise(
        mean_prop = mean(prop_jacks, na.rm = TRUE),
        .groups = "drop"
      )
    
    model <- lm(mean_prop ~ year, data = annual_means_jack)
    
    tibble(
      location_removed = loc,
      slope = coef(model)[["year"]],
      p_value = summary(model)$coefficients["year", "Pr(>|t|)"],
      r_squared = summary(model)$r.squared
    )
  }
)
model_ols <- lm(
  mean_prop ~ year,
  data = annual_means
)
original_slope <- unname(s$coefficients[2])
p9<-ggplot(jackknife_results,
       aes(x = reorder(location_removed, slope),
           y = slope)) +
  geom_point() +
  geom_hline(
    yintercept = original_slope,
    linetype = "dashed"
  ) +
  coord_flip() +
  labs(
    x = "Location Removed",
    y = "Estimated Annual Slope"
  ) +
  theme_classic()+
  ylim(0,0.0017)+
  scale_fill_grey()+
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  guides(linetype = guide_legend(title = ""))+
  
  theme(axis.text.x = element_text(size=7,face="bold"))+
  theme(axis.text.y = element_text(size=7,face="bold"))+
  theme(axis.title = element_text(size = 7,face="bold"))

ggarrange(p9, labels = "G",font.label = list(size=10))
mean(jackknife_results$slope)
mean(abs(jackknife_results$slope - original_slope), na.rm = TRUE)
mean(jackknife_results$slope - original_slope, na.rm = TRUE)
view(jackknife_results)
