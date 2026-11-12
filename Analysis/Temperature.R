# Theil-Sen Slopes 
#Note you need dat_pr from gamm script for this to work
install.packages("devtools")
library(devtools)
install_github(repo = "michaelmalick/r-ersst")
library(ersst)
library(raster)


# Get SST Data----

# get temp data for 1970 to 2016 for all groups 
# source the code that calculated proportion of jacks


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

# loop# out the plots but if you want to see them pop up as you run it you can remove them
for(i in 1:length(ld)) {
  df <- ld[[i]]
  year <- df$year[1]
  df <- df[,c(3, 2, 4, 5)]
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
new_sst_df_1 <- new_sst_df %>% filter(lat  %in% dat_pr$lat)
new_sst_df_1 <- new_sst_df_1 %>% filter(lon  %in% dat_pr$lon)

dat_pr_1 <- dat_pr[, c("location", "lat", "lon")]
data3<-merge(new_sst_df_1, dat_pr_1)
library(readxl)
library(tidyverse)

x<-read_xlsx("Data/Map with groups.xlsx")
sites <- x %>% filter(!Location  %in% c( "Entry"))
sites <- sites %>%
  rename(location = Location)
subset_sites <- sites %>% 
  dplyr::select(location, Group)
dat<-left_join(data3, subset_sites)
dat$Group<-as.factor(dat$Group)
unique(dat$location)


# Mean SST ----
unique(dat$stock_code)
dat <- dat %>% dplyr::select( location, Group, year, lon, lat, mean_sst, sd_sst) %>%
  filter(! (location == "KLM"|
              location == "ATN"|
              location == "MSH"|
              location == "QUE"|
              location == "SUM"|
              location == "ELW"
  ))
dat12<-dat
dat<- dat[!duplicated(dat[c("Group", "mean_sst", "year")]), ]
dat$stock_code<-dat$Group

unique(dat$stock_code)
#Initialize an empty data frame to store the results
ts_slopes <- data.frame(stock_code = character(), 
                        slopes = numeric(), 
                        intercept = numeric(), 
                        p_value = numeric(), 
                        adj_r_squared = numeric(), 
                        std_error = numeric())

stock_id <- unique(dat$stock_code)

#Loop through each Stock ID
for(stock in stock_id) {
  #Extract the time series for the current stock
  time_series_data <- subset(dat, stock_code == stock)
  print(unique(time_series_data$stock_code))
  
  #Fit Theil-Sen to calculate Residuals and Detrend data
  model_fit <- mblm(mean_sst ~ year, repeated = F, data = time_series_data)
  summary(model_fit)

  slope <- model_fit$coefficients[2]
  int <- model_fit$coefficients[1]
  p <- summary(model_fit)$coefficients["year", 4]
 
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

#Plot Slopes by Stock Code

df_all_slopes<-df_all_slopes%>% filter(!stock_code%in% c("Mean Slope"))
df_all_slopes
range(df_all_slopes$slopes)
mean(df_all_slopes$slopes)
library(plotrix)
std.error(df_all_slopes$slopes)
std.error(df_all_slopes$adj_r_squared)
mean(df_all_slopes$adj_r_squared)
Mean_SST<-ggplot() +
  geom_point(data = df_all_slopes, aes(y = fct_rev(stock_code), x = slopes)) +
  geom_errorbarh(data = df_all_slopes, aes(y = fct_rev(stock_code), color = stock_code, xmin = slopes - conf_int, xmax = slopes + conf_int),show.legend = FALSE, height = 0.5) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "black") +
  labs(x = "Theil-Sen Slope Mean SST (1970-2022)", y = "Sea Entry Point") +
  theme_classic()+
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  guides(linetype = guide_legend(title = ""))+
  theme(axis.text.x = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+
  theme(axis.text.y = element_blank())+
  theme(axis.ticks.y = element_blank())




# SD SST----

#Initialize an empty data frame to store the results
ts_slopes <- data.frame(stock_code = character(), 
                        slopes = numeric(), 
                        intercept = numeric(), 
                        p_value = numeric(), 
                        adj_r_squared = numeric(), 
                        std_error = numeric())

stock_id <- unique(dat$stock_code)

#Loop through each Stock ID
for(stock in stock_id) {
  #Extract the time series for the current stock
  time_series_data <- subset(dat, stock_code == stock)
  print(unique(time_series_data$stock_code))
  
  #Fit Theil-Sen to calculate Residuals and Detrend data
  model_fit <- mblm(sd_sst ~ year, repeated = F, data = time_series_data)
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

#Plot Slopes by Stock Code

df_all_slopes<-df_all_slopes%>% filter(!stock_code%in% c("Mean Slope"))

range(df_all_slopes$slopes)

mean(df_all_slopes$slopes)
std.error(df_all_slopes$slopes)
mean(df_all_slopes$adj_r_squared)
std.error(df_all_slopes$adj_r_squared)
sd_sst<-ggplot() +
  geom_point(data = df_all_slopes, aes(y = fct_rev(stock_code), x = slopes)) +
  geom_errorbarh(data = df_all_slopes, aes(y = fct_rev(stock_code), color = stock_code, xmin = slopes - conf_int, xmax = slopes + conf_int),show.legend = FALSE, height = 0.5) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "black") +
  labs(x = "Theil-Sen Slope SD SST (1970-2022)", y = "Sea Entry Point") +
  theme_classic()+
  theme(legend.text =element_text(size = 8,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(size = 8,face = "bold"))+
  guides(linetype = guide_legend(title = ""))+
  theme(axis.text.x = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+
  theme(axis.text.y = element_blank())+
  theme(axis.ticks.y = element_blank())







# Map----
library(ggplot2)
library(RgoogleMaps)  
library(ggmap)
register_stadiamaps("7553dafa-48e9-487d-967a-24bd2688b865", write = FALSE)
base = get_map(location=c(-140,40,-110,60),zoom=8, maptype="stamen_terrain") # Get base map
map1 = ggmap(base)

x<-read_xlsx("Data/Map with groups.xlsx")

#Map with circles behind points
x<-x %>% filter(Location  %in% dat12$location)
sites <- x %>% filter(!Location  %in% c( "Entry"))
sites <- x %>% filter(!Location  %in% c( "Entry"))
map2 <- map1 +  
  
  geom_point(data = sites, aes(y = Lat, x = Lon, fill = as.factor(Group)), color="black",alpha=0.5, size=8, shape=21, show.legend = FALSE)+
  geom_point(data = sites, aes(y = Lat, x = Lon, fill = as.factor(Group)),alpha=0.5, size=8, shape=21,stroke=NA, show.legend = FALSE)+
  geom_point(data = sites, aes(y = Lat, x = Lon, color = Location, group = as.factor(Group)),color="black", size=2.5) +
  geom_point(data = sites, aes(y = Lat, x = Lon, color = Location, group = as.factor(Group)),size=2) +
  
  
  labs(y = "Latitude (°)", x = "Longitude (°)") +
  theme_bw()  +
  guides(color = guide_legend(title = "Location", ncol = 1))+
  labs(y="Latitude (\u00B0)", x="Longitude (\u00B0)") +
  theme_bw() + theme(legend.position="right", axis.text = element_text(size = rel(0.75)), legend.key = element_rect(colour = "white"), axis.text.x = element_text(angle=45, vjust=0.5))+
  theme(legend.text =element_text(size = 6,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(face = "bold"))+
  guides(colour = guide_legend(title = "Location",ncol = 1))+
  theme(legend.title = element_text(size=7))+
  theme(axis.text.x = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+
  theme(axis.text.y = element_text(face="bold"))
map2
# zoomed in map----

base = get_map(location=c(-127.5,46,-120,51),zoom=8, maptype="stamen_terrain") # Get base map
map1 = ggmap(base)

x<-read_xlsx("Data/Map with groups.xlsx")

#Map with circles behind points
x<-x %>% filter(Location  %in% dat12$location)
sites <- x %>% filter(!Location  %in% c( "Entry"))
sites <- x %>% filter(!Location  %in% c( "Entry"))
map2 <- map1 +  
  
  geom_point(data = sites, aes(y = Lat, x = Lon, fill = as.factor(Group)), color="black",alpha=0.5, size=8, shape=21, show.legend = FALSE)+
  geom_point(data = sites, aes(y = Lat, x = Lon, fill = as.factor(Group)),alpha=0.5, size=8, shape=21,stroke=NA, show.legend = FALSE)+
  geom_point(data = sites, aes(y = Lat, x = Lon, color = Location, group = as.factor(Group)),color="black", size=2.5) +
  geom_point(data = sites, aes(y = Lat, x = Lon, color = Location, group = as.factor(Group)),size=2) +
  
  
  labs(y = "Latitude (°)", x = "Longitude (°)") +
  theme_bw()  +
  guides(color = guide_legend(title = "Location", ncol = 1))+
  labs(y="Latitude (\u00B0)", x="Longitude (\u00B0)") +
  theme_bw() + theme(legend.position="right", axis.text = element_text(size = rel(0.75)), legend.key = element_rect(colour = "white"), axis.text.x = element_text(angle=45, vjust=0.5))+
  theme(legend.text =element_text(size = 6,face = "bold"))+
  theme(legend.key.size = unit(.2, 'cm')) + 
  theme(legend.title = element_text(face = "bold"))+
  guides(colour = guide_legend(title = "Location",ncol = 1))+
  theme(legend.title = element_text(size=7))+
  theme(axis.text.x = element_text(size=8,face="bold"))+
  theme(axis.title = element_text(size = 8,face="bold"))+
  theme(axis.text.y = element_text(face="bold"))
map2




c<-ggplot() +
  geom_point(
    data = dat,
    aes(x = year, y = mean_sst, color = factor(stock_code)),
    alpha = 1
  ) +
  geom_line(
    data = dat,
    aes(
      x = year,
      y = mean_sst,
      color = factor(stock_code),
      group = stock_code
    ),
    alpha = 0.75,
    show.legend = FALSE
  )+
  labs(
    x = "Year",
    y = "Mean SST (1970-2022)"
  ) +
  theme_classic() +
  theme(
    axis.text.x = element_text(size = 8, face = "bold"),
    axis.title = element_text(size = 8, face = "bold"),
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    legend.position = "none"
  )

ggarrange(c, labels = "C",common.legend = FALSE,font.label = list(size=10))


#Temperature line plot
library(ggpubr)

# Combine plots ----
p<-ggarrange(Mean_SST, sd_sst, labels = c("A", "B"),font.label = list(size=10))
p<-ggarrange(Mean_SST, labels = c("B"),font.label = list(size=10))
ggarrange(p, map2, nrow=2,labels = c("", "C"),font.label = list(size=10))
ggarrange( map2, Mean_SST, labels = c("A", "B"),font.label = list(size=10), legend = "right")

ggarrange(p1, p2, map2,labels = c("A", "B", "C"),font.label = list(size=10))






