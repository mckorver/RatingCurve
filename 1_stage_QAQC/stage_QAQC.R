## This script is for processing and QAQC of river stage data
## Double hashtags (##) indicate and explanation. Single hashtags (#) can be uncommented for additional analyses.

## Load packages
library(data.table)
library(tidyverse)
library(zoo)
library(xts)
library(plotly)
library(readxl)
library(htmlwidgets)
library(glue)

## Set working directory
setwd("K:/tire-toxin/data")
## Enter sensor names. Stage1 is the stage dataset that you want to QAQC. 
watershed = "chase"
stage1_name = "chase_usBT"
stage2_name = "chase_us"
stage3_name = "chase_ds"

## Load datasets
## If you have more than one stage sensor and would like to inspect them all, uncomment the 'stage2' and 'stage3' lines.
## NOTE that stage data needs to have been pre-processed: datetimes have been rounded to whole 5 min
rain = fread("Precipitation/Chase_DS-Georgia-Ave_HourlyPrecip.csv")
rain = rain[, Datetime := ymd_hm(Datetime)]  
stage1 = data.table(read_excel(glue("Discharge/Stage/processed/{stage1_name}_stage_master.xlsx")))
stage2 = data.table(read_excel(glue("Discharge/Stage/processed/{stage2_name}_stage_master.xlsx")))
stage3 = data.table(read_excel(glue("Discharge/Stage/processed/{stage3_name}_stage_master.xlsx")))

## Inspect and prep available stage and rain data
stage1 = stage1[, Sensor:= stage1_name]
stage1 = stage1[,c("Datetime", "Sensor", "Water Level (m)")]
stage1 = setnames(stage1,"Water Level (m)", "Stage_m")
#stage1 = stage1[, Datetime := round_date(Datetime, unit = "5 min")]
Datetime_seq = data.table(Datetime = full_seq(c(stage1$Datetime[1],tail(stage1$Datetime,n=1)), period = 300)) # Check for missing datetimes
stage1 = merge(stage1, Datetime_seq, all.y = T, by = 'Datetime') # Missing datetimes get assigned NA values
stage1 = stage1[, Stage_cm_raw := Stage_m * 100] # Convert to cm
stage1 = stage1[, Stage_cm_corr := ifelse(Stage_cm_raw < 0, NA, Stage_cm_raw)] # Remove all negative measurements
stage1 = stage1[Datetime != shift(Datetime, fill = 0),] # Remove duplicate timestamps

stage2 = stage2[, Sensor:= stage2_name]
stage2 = stage2[,c("Datetime", "Sensor", "Water Level (m)")]
stage2 = setnames(stage2,"Water Level (m)", "Stage_m")
#stage2 = stage2[, Datetime := round_date(Datetime, unit = "5 min")]
Datetime_seq = data.table(Datetime = full_seq(c(stage2$Datetime[1],tail(stage2$Datetime,n=1)), period = 300)) # Check for missing datetimes
stage2 = merge(stage2, Datetime_seq, all.y = T, by = 'Datetime') # Missing datetimes get assigned NA values
stage2 = stage2[, Stage_cm_raw := Stage_m * 100] # Convert to cm
stage2 = stage2[, Stage_cm_corr := ifelse(Stage_cm_raw < 0, NA, Stage_cm_raw)] # Remove all negative measurements
stage2 = stage2[Datetime != shift(Datetime, fill = 0),] # Remove duplicate timestamps

stage3 = stage3[, Sensor:= stage3_name]
stage3 = stage3[,c("Datetime", "Sensor", "Water Level (m)")]
stage3 = setnames(stage3,"Water Level (m)", "Stage_m")
#stage3 = stage3[, Datetime := round_date(Datetime, unit = "5 min")]
Datetime_seq = data.table(Datetime = full_seq(c(stage3$Datetime[1],tail(stage3$Datetime,n=1)), period = 300)) # Check for missing datetimes
stage3 = merge(stage3, Datetime_seq, all.y = T, by = 'Datetime') # Missing datetimes get assigned NA values
stage3 = stage3[, Stage_cm_raw := Stage_m * 100] # Convert to cm
stage3 = stage3[, Stage_cm_corr := ifelse(Stage_cm_raw < 0, NA, Stage_cm_raw)] # Remove all negative measurements
stage3 = stage3[Datetime != shift(Datetime, fill = 0),] # Remove duplicate timestamps

dt = copy(stage1)
stage = rbindlist(list(stage1,stage2,stage3))
gg1 = ggplotly(ggplot() +
  geom_line(data = stage, aes(x = Datetime, y = Stage_cm_corr, color = Sensor)) + 
  geom_line(data = rain,  aes(x = Datetime, y = Precip_hr_mm*10), color = "darkgrey") +
  theme_bw() + ylab("Stage [cm]") + xlab(""))
saveWidget(ggplotly(gg1), file = glue("Discharge/Stage/quality_controlled/QC_plots/{watershed}_allsensors_qaqc.html"))
remove(Datetime_seq)

#### Flagging and corrections of stage data ------
## Load flagging file
flags = fread(glue("Discharge/Stage/quality_controlled/Flagging/{stage1_name}_flags.csv"))
flags = flags[, datetime_start := mdy_hm(datetime_start)]
flags = flags[, datetime_end := mdy_hm(datetime_end)]

## Load and incorporate estimated stage data
est = fread(glue("Discharge/Stage/quality_controlled/Estimations/{stage1_name}_stage_estimation.csv"))
est = est[, c('Datetime',glue('Stage_{stage1_name}_cm_model'),'CI_max','CI_min')]
setnames(est, glue('Stage_{stage1_name}_cm_model'), 'Stage_cm_model')
dt = merge(dt, est, by = 'Datetime', all.x = T)
for (x in 1:nrow(flags[Stage_flag == "EST"])) {
  dt = dt[, Stage_cm_corr := ifelse(Datetime >= flags[Stage_flag == "EST"]$datetime_start[x] & Datetime <= flags[Stage_flag == "EST"]$datetime_end[x], Stage_cm_model, Stage_cm_corr)]
}

### Remove starting and ending rows with no or faulty data.
## Gap fill NA values linearly
## Apply a half-hourly moving average. 
dt = dt[-c(1:3)]
dt = head(dt,-3)
na_indices = which(is.na(dt$Stage_cm_corr))
dt$Stage_cm_corr = na.approx(dt$Stage_cm_corr)
dt = dt[, Stage_cm_corr := rollmean(Stage_cm_corr, k = 6, align = "center", fill = NA)] #smoothing timeseries to halfhourly averages
dt = dt[, CI_max := rollmean(CI_max, k = 6, align = "center", fill = NA)] #smoothing timeseries to halfhourly averages
dt = dt[, CI_min := rollmean(CI_min, k = 6, align = "center", fill = NA)] #smoothing timeseries to halfhourly averages

## Add flags and flag comments
dt = dt[, Stage_flag := NA]
dt = dt[, Stage_flag_comment := NA]
for (x in 1:nrow(flags)) {
  dt = dt[, Stage_flag := ifelse(Datetime >= flags$datetime_start[x] & Datetime <= flags$datetime_end[x], flags$Stage_flag[x],Stage_flag)]
  dt = dt[, Stage_flag_comment := ifelse(Datetime >= flags$datetime_start[x] & Datetime <= flags$datetime_end[x], flags$Stage_flag_comment[x],Stage_flag_comment)]
}
dt = dt[na_indices, Stage_flag := "EST"]
dt = dt[na_indices, Stage_flag_comment := "Missing data - linear gap filled"]
dt = dt[, Stage_flag := ifelse(is.na(Stage_flag), "AV", Stage_flag)]
dt = dt[-c(1:2)]
dt = head(dt,-3)

plot = dt[,c('Datetime','Stage_cm_raw','Stage_cm_corr','CI_max','CI_min')]
plot = data.table(pivot_longer(plot, cols = 2:5, names_to = "Stage_type", values_to = "Stage_cm"))
plot = plot[, Stage_type := factor(Stage_type,levels = c("CI_max","CI_min","Stage_cm_raw","Stage_cm_corr"),
                                      labels = c("CI_max","CI_min","Stage_cm_raw","Stage_cm_corr"))]
plot = setorder(plot, Stage_type, Datetime)
gg1 = ggplotly(ggplot(data = plot) + 
                 geom_line(aes(x = Datetime, y = Stage_cm, color = Stage_type)) +
                 scale_x_datetime(date_breaks = "1 month",  date_labels = "%b %Y") +
                 scale_color_manual(values = c("blue","lightblue","red","black")) +
                 geom_line(data = rain,  aes(x = Datetime, y = Precip_hr_mm*10), color = "darkgrey") +
                 #scale_y_continuous(limits = c(0,170)) + 
                 theme_bw() + ylab("Stage [cm] / Precipitation [mm/hr*10]") + xlab("")) %>%
  layout(legend = list(title=NA,orientation = 'v', x = 0.7, y = 0.8))

saveWidget(ggplotly(gg1), file = glue("Discharge/Stage/quality_controlled/QC_plots/{stage1_name}_qaqc.html"))

# Write final corrected datafile
final = dt[, c('Datetime', 'Stage_cm_corr', 'CI_max', 'CI_min', 'Stage_cm_raw', 'Stage_flag', 'Stage_flag_comment')]
final = final[, Datetime := format(Datetime, "%Y-%m-%d %H:%M")]
fwrite(final, glue("Discharge/Stage/quality_controlled/{stage1_name}_stage_QAQC.csv"))
