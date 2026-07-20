rm(list=ls())

library(tidyverse) ## load tidyverse package
library(lubridate)
library(dataRetrieval) ## https://cran.r-project.org/web/packages/dataRetrieval/vignettes/dataRetrieval.html
library(sf)
options(scipen = 999)

## set data directory
datadir <- "/Users/dhardy/Dropbox/r_data/georgia_flood_risk"

####################################################
## read tide data 
####################################################

# download USGS Hudson Creek, Meridian, GA observed high tides
# local time (lst or lst/ldt?)
siteNo <- "USGS-022035975"
pCode <- "00065" ## gage height data in meters
statCode <- "00021" ## tidal high-high values
start.date <- "2026-01-01" ## earliest available date
end.date <- "2026-12-31"

ob <- 
  read_waterdata_daily(
    monitoring_location_id = siteNo,
    parameter_code = pCode,
    statistic_id = statCode,
    time = c(start.date, end.date)
    ) %>%
  select(time, value) %>%
  rename(date = time, height = value) %>%
  st_drop_geometry %>%
  mutate(height = height + 4.18, type = 'observed', unit = 'ft mllw')

# ob$datetime <- as.POSIXct(ob$datetime) ## convert datetime column to correct format

## read in NOAA Hudson Creek entrance tide predictions, station id 8675245
## lst
pr <- read_tsv(paste0(datadir, '/data/8675245_annual2026_local.txt'), skip = 19,
                 col_select = c(1,4,8)) %>%
  rename(date = Date, height = Time, type = 'High/Low') %>%
  filter(type == 'H' & date < '2026-12-31') %>%
  mutate(type = 'predicted', unit = 'ft mllw') %>%
  slice_max(height, by = date)

pr %>% filter(height >= 8.5) %>%
  summarise(n = n())

df <- rbind(ob, pr) %>%
  mutate(quarter = if_else(date <'2026-04-01', 'first',
                           if_else(date < '2026-07-01' & date > '2026-03-31', 'second',
                                   if_else(date < '2026-10-01' & date > '2026-06-30', 'third', 'fourth'))))

fig <- ggplot(filter(df, quarter == 'second'), aes(date, height, color = type)) + 
  geom_point() + 
  labs(x = 'Month', y = 'Tidal Height (ft MLLW)') + 
  ggtitle('2026 Tides at Hudson Creek, Meridian Landing') + 
  scale_x_date(date_breaks = 'weeks', date_labels = '%m/%d',
               date_minor_breaks = 'days') + 
  scale_y_continuous(breaks = seq(5,10,0.1)) + 
  theme_bw(base_size = 13) + 
  theme(legend.position = c(0.92,0.13))
fig

png(file.path(datadir, 'figures/2026tides-second-quarter.png'), res = 150, unit = 'in',
    width = 9, height = 6)
fig
dev.off()

df.sp <- df %>%
  pivot_wider(names_from = type, values_from = height) %>%
  mutate(diff = round(observed - predicted, 2))

ggplot(df.sp, aes(date, diff)) + 
  geom_point() + 
  geom_smooth(method = 'loess') + 
  labs(x = 'Month', y = 'Observed - Predicted Tide (ft MLLW)') + 
  ggtitle('2026 Tidal Anomolies at Hudson Creek, Meridian Landing')

