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
dat3<-
  dat2 %>%
  mutate(Lat = as.numeric(Lat),
         Long = as.numeric(Long)) %>%
  mutate(lat = floor(Lat),
         lon = ceiling(Long)) %>%
  left_join(new_sst_df)
dat2
# visualise data
ggplot(dat3, aes(x = lat, y = mean_sst, group = year, colour = stock_code)) +
  geom_point() +
  facet_wrap(~year)

# find the stocks with nas and how many for each - these are the sites where we had issue merging sst to entry points and need to fix
# this is key for now
missing_data <-
  dat3 %>%
  filter(is.na(mean_sst)) %>%
  group_by(stock_code) %>%
  summarise(n = n())

#write.csv(dat3, "dfo_chinook_final_final.csv")



