# load packages
library(readxl)
library(tidyverse)

# increase penalty to use scientific notation cuz it's a pain
options(scipen = 99999)

#read in files
dat<-read_xlsx("data/OUT File Export 20230311_AllStocks.xlsx")
dat_ind<-read.csv("data/CWT_Indicator_With_Modified_Lat_and_Lon_2.csv")

#remove any stock that has not had its run year yet
dat <- dat %>% filter(! run_year > 2019)

# merge to indicator data frame calculate proportion of jacks per stock and year and save df as 'dat1'
dat1 <-
  dat_ind %>%
  rename(stock_code = StockAcronym) %>%
  right_join(dat, by = "stock_code") %>%
  mutate(jack = case_when(
    SmoltAge =="oceantype" & age <= 2 ~ 1,
    SmoltAge == "oceantype" & age > 2 ~ 0,
    SmoltAge == "streamtype" & age <= 3 ~ 1,
    SmoltAge == "streamtype" & age > 3 ~ 0
  )) %>%
  group_by(stock_code, brood_year) %>% 
  summarise(
    adults = sum(`Mature Term Run`[jack == 0], na.rm = T),
    jacks = sum(`Mature Term Run`[jack == 1], na.rm = T),
    total = adults + jacks,
    prop_jacks = jacks/total
  )

# join fish data to the stock data
dat2 <-
  dat_ind %>%
  rename(stock_code = StockAcronym) %>%
  right_join(dat1, by = "stock_code") %>%
  rename(year = brood_year)

# check data quick
tibble(dat2)

