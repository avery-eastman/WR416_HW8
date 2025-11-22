library(tidyverse)
library(ggplot2)
library(ggpubr)
library(lubridate)

data <- read_csv("soilmoisture.csv")
data$Date = mdy(data$Date)

data$LD_rain = ifelse(data$LD_SWE_in==0, data$LD_P_snowadj_in,0)

data$snowmelt=0

for (i in 2:nrow(data)) {
  data[i, 'snowmelt'] = ifelse(data[i, 'LD_SWE_in'] < data[i-1, 'LD_SWE_in'],
                               data[i-1, 'LD_SWE_in'] - data[i,'LD_SWE_in'], 0)
}

# Long Draw station
# Rain & snowmelt
input = gather(data, type, value, LD_rain:snowmelt)

input_plot = ggplot() +
  geom_line(data = input, aes(x = Date, y = value, color = type)) +
  scale_y_reverse() +
  scale_x_date(date_labels = '%m') +
  labs(x = "Month", y = "Rain & Snowmelt")

# Soil moisture
sm = gather(data, depth, value, LD_SM_2, LD_SM_8, LD_SM_20)

sm_plot = ggplot() +
  geom_line(data = sm, aes(x = Date, y = value, color = depth)) +
  scale_x_date(date_labels = '%m') +
  labs(x = "Month", y = "Soil Moisture")

# Combining rain, snowmelt, soil moisture into one graph
ggarrange(input_plot, sm_plot, ncol = 1, nrow = 2, legend = 'bottom')


# Soil temperature
st = gather(data, depth, value, LD_T_2, LD_T_8, LD_T_20)

st_plot = ggplot() +
  geom_line(data = st, aes(x = Date, y = value, color = depth)) +
  scale_x_date(date_labels = '%m') +
  labs(x = "Month", y = "Soil Temperature")

# Combining rain, snowmelt, soil temperature into one graph
ggarrange(input_plot, st_plot, ncol = 1, nrow = 2, legend = 'bottom')


# Nunn station
# Precipitation plot
precip = gather(data, depth, value, N_P_in)

precip_plot = ggplot() +
  geom_line(data = precip, color = "blue", aes(x = Date, y = value)) +
  scale_y_reverse() +
  scale_x_date(date_labels = '%m') +
  labs(x = "Month", y = "Precipitation (in)")

# Soil moisture
N_sm = gather(data, depth, value, N_SM_2, N_SM_8, N_SM_20)

N_sm_plot = ggplot() +
  geom_line(data = N_sm, aes(x = Date, y = value, color = depth)) +
  scale_x_date(date_labels = '%m') +
  labs(x = "Month", y = "Soil Moisture")

# Combining precip and soil moisture into one graph
ggarrange(precip_plot, N_sm_plot, ncol = 1, nrow = 2, legend = 'bottom')

# Soil temp
N_st = gather(data, depth, value, N_T_2, N_T_8, N_T_20)

N_st_plot = ggplot() +
  geom_line(data = N_st, aes(x = Date, y = value, color = depth)) +
  scale_x_date(date_labels = '%m') +
  labs(x = "Month", y = "Soil Temperature")

# Combining precip and soil temp into one graph
ggarrange(precip_plot, N_st_plot, ncol = 1, nrow = 2, legend = 'bottom')


# Summary data
sum(data$LD_P_in, na.rm = TRUE)
sum(data$LD_P_snowadj_in, na.rm = TRUE)
mean(data$LD_SM_8, na.rm = TRUE)
mean(data$LD_T_8, na.rm = TRUE)

sum(data$N_P_in, na.rm = TRUE)
mean(data$N_SM_8, na.rm = TRUE)
mean(data$N_T_8, na.rm = TRUE)
