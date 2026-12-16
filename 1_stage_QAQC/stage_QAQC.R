## This script is for processing and QAQC of river stage data
## Input stage data file is assumed to have two columns:
## Column 1: datetime in ymd_hm
## Column 2: stage data in meters/precip data in mm per hr/airtemp data in degree C

# Load packages
library(data.table)
library(tidyverse)
library(zoo)
library(xts)
library(plotly)
library(readxl)
library(htmlwidgets)
library(glue)

### Setup -----
# Set working directory
setwd("K:/Autosalt/rating_curves/Data")
Sys.setenv(TZ = "Etc/GMT+8")

# Enter sensor names. Stage1 is the sensor you will QAQC
# Uncomment and enter sensor names of sensors you would like to consult for QAQC-ing stage1.
watershed = "Stephanie"
stage1_name = "Stephanie_ASUS"
#stage2_name = "chase_us"
#stage3_name = "chase_ds"
rain1_name = "steph6"
rain2_name = "steph7"
#airtemp1_name = ""

# Enter the timezone, the time unit of the stage sensor and the number of seconds in that unit
timezone = "Etc/GMT+8"
stage_time = "5 min"
stage_seconds = 300

# Enter the years you want to QAQC
year_start = 2018
year_end = 2026

### Load raw datasets ----
stage1 = fread(glue("Stage/raw/{stage1_name}_stage_raw.csv"))
if (exists("stage2_name")) {
  stage2 = fread(glue("Stage/raw/{stage2_name}_stage_raw.csv"))
}
if (exists("stage3_name")) {
  stage3 = fread(glue("Stage/raw/{stage3_name}_stage_raw.csv"))
}
if (exists("rain1_name")) {
  rain1 = fread(glue("Precipitation/Precipitation_{rain1_name}.csv"))
}
if (exists("rain2_name")) {
  rain2 = fread(glue("Precipitation/Precipitation_{rain2_name}.csv"))
}
if (exists("airtemp1_name")) {
  airtemp1 = fread(glue("Airtemp/Airtemp_{airtemp1_name}.csv"))
}

### Formatting and automated cleaning ----
format_clean_stage = function(a,b){
  setnames(a, 1, "Datetime")
  setnames(a, 2, "Stage_m")
  a = a[, Datetime := ymd_hm(Datetime, tz = timezone)]
  a = a[, Sensor:= b]
  a = a[,c("Datetime", "Sensor", "Stage_m")]
  a = a[, Datetime := round_date(Datetime, unit = stage_time)]
  Datetime_seq = data.table(Datetime = full_seq(c(a$Datetime[1],tail(a$Datetime,n=1)), period = stage_seconds)) # Check for missing datetimes
  a = merge(a, Datetime_seq, all.y = T, by = 'Datetime') # Missing datetimes get assigned NA values
  a = a[, Stage_cm_raw := Stage_m * 100] # Convert to cm
  a = a[, Stage_cm_corr := ifelse(Stage_cm_raw < 0, NA, Stage_cm_raw)] # Remove all negative measurements
  a = a[Datetime != shift(Datetime, fill = 0),] # Remove duplicate timestamps
}

format_clean_gauge = function(a,b){
  setnames(a, 1, "Datetime")
  setnames(a, 2, "Value")
  a = a[, Datetime := ymd_hm(Datetime, tz = timezone)]
  a = a[, Value := as.numeric(Value)]
  a = a[, Gauge:= b]
}

stage1_cleaned = format_clean_stage(stage1,stage1_name)
if (exists("stage2_name")) {
  stage2_cleaned = format_clean_stage(stage2,stage2_name)
}
if (exists("stage3_name")) {
  stage3_cleaned = format_clean_stage(stage3,stage3_name)
}
if (exists("rain1_name")) {
  rain1 = format_clean_gauge(rain1,rain1_name)
}
if (exists("rain2_name")) {
  rain2 = format_clean_gauge(rain2,rain2_name)
}
if (exists("airtemp1_name")) {
  airtemp1 = format_clean_gauge(airtemp1,airtemp1_name)
}

### Plot data for visual inspection ----
if (exists("stage2_name") & exists("stage3_name")) {
  stage = rbindlist(list(stage1_cleaned,stage2_cleaned,stage3_cleaned))
} else if (exists("stage2_name")){
  stage = rbindlist(list(stage1_cleaned,stage2_cleaned))
} else {
  stage = copy(stage1_cleaned)
}

if (exists("rain1_name") & exists("rain2_name")) {
  rain = rbindlist(list(rain1,rain2))
} else if (exists("rain1_name")){
  rain = copy(rain1)
} else {
  rain = data.table()
}

if (exists("airtemp1_name")) {
  airtemp = copy(airtemp1)
} else {
  airtemp = data.table()
}

smax = round(max(stage$Stage_cm_corr,na.rm=T)/5)*5 #round to 5 cm
smin = round(min(stage$Stage_cm_corr,na.rm=T)/5)*5
if (nrow(rain) == 0 & nrow(airtemp) == 0) {
  invisible(lapply(year_start:year_end, function(yr) {
    gg1 = ggplotly(ggplot() +
                  geom_line(data = stage, aes(x = Datetime, y = Stage_cm_corr, color = Sensor)) +
                  geom_point(data = stage, aes(x = Datetime, y = Stage_cm_corr, color = Sensor),size=0.5) +
                  scale_y_continuous(limits=c(smin,smax),breaks=seq(smin,smax,5))+
                  scale_x_datetime(date_breaks="7 days",date_labels="%Y-%m-%d",
                                    limits = as.POSIXct(c(glue("{yr}-01-01 00:00"),
                                                          glue("{yr + 1}-01-01 00:00")), tz = timezone))+
                   theme_bw() + xlab(""))
    saveWidget(ggplotly(gg1), file = glue("Stage/quality_controlled/QC_plots/{watershed}_ASUS_qaqc_{yr}.html"))
  }))
} else if (nrow(airtemp) == 0) {
  coeff = max(stage$Stage_cm_corr,na.rm=T)/max(rain$Value,na.rm=T)
  invisible(lapply(year_start:year_end, function(yr) {
    gg1 = ggplotly(ggplot() +
                  geom_line(data = rain, aes(x = Datetime, y = Value * coeff, color = Gauge)) +
                  geom_line(data = stage, aes(x = Datetime, y = Stage_cm_corr, color = Sensor)) +
                  geom_point(data = stage, aes(x = Datetime, y = Stage_cm_corr, color = Sensor),size=0.5) +
                  scale_y_continuous(name = "Stage [cm]",breaks=seq(smin,smax,5),
                                        sec.axis = sec_axis(~ . / coeff, name = "Precip [mm]"))+
                     scale_x_datetime(date_breaks="7 days",date_labels="%Y-%m-%d",
                                      limits = as.POSIXct(c(glue("{yr}-01-01 00:00"),
                                                            glue("{yr + 1}-01-01 00:00")), tz = timezone))+
                     theme_bw() + xlab(""))
    saveWidget(ggplotly(gg1), file = glue("Stage/quality_controlled/QC_plots/{watershed}_ASUS_qaqc_{yr}.html"))
  }))
} else if (nrow(rain) == 0) {
  coeff = max(stage$Stage_cm_corr,na.rm=T)/max(airtemp$Value,na.rm=T)
  invisible(lapply(year_start:year_end, function(yr) {
    gg1 = ggplotly(ggplot() +
                     geom_line(data = airtemp, aes(x = Datetime, y = Value * coeff, color = Gauge)) +
                     geom_line(data = stage, aes(x = Datetime, y = Stage_cm_corr, color = Sensor)) +
                     geom_point(data = stage, aes(x = Datetime, y = Stage_cm_corr, color = Sensor),size=0.5) +
                     scale_y_continuous(name = "Stage [cm]",,breaks=seq(smin,smax,5),
                                        sec.axis = sec_axis(~ . / coeff, name = "Air Temp [C]"))+
                     scale_x_datetime(date_breaks="7 days",date_labels="%Y-%m-%d",
                                      limits = as.POSIXct(c(glue("{yr}-01-01 00:00"),
                                                            glue("{yr + 1}-01-01 00:00")), tz = timezone))+
                     theme_bw() + xlab(""))
    saveWidget(ggplotly(gg1), file = glue("Stage/quality_controlled/QC_plots/{watershed}_ASUS_qaqc_{yr}.html"))
  }))
} else {
  coeff = max(stage$Stage_cm_corr,na.rm=T)/max(c(airtemp$Value,rain$Value),na.rm=T)
  invisible(lapply(year_start:year_end, function(yr) {
    gg1 = ggplotly(ggplot() +
                     geom_line(data = rain, aes(x = Datetime, y = Value * coeff, color = Gauge)) +
                     geom_line(data = airtemp, aes(x = Datetime, y = Value * coeff, color = Gauge)) +
                     geom_line(data = stage, aes(x = Datetime, y = Stage_cm_corr, color = Sensor)) +
                     geom_point(data = stage, aes(x = Datetime, y = Stage_cm_corr, color = Sensor),size=0.5) +
                     scale_y_continuous(name = "Stage [cm]",,breaks=seq(smin,smax,5),
                                        sec.axis = sec_axis(~ . / coeff, name = "Precip [mm]/Air Temp [C]"))+
                     scale_x_datetime(date_breaks="7 days",date_labels="%Y-%m-%d",
                                      limits = as.POSIXct(c(glue("{yr}-01-01 00:00"),
                                                            glue("{yr + 1}-01-01 00:00")), tz = timezone))+
                     theme_bw() + xlab(""))
    saveWidget(ggplotly(gg1), file = glue("Stage/quality_controlled/QC_plots/{watershed}_ASUS_qaqc_{yr}.html"))
  }))
}

### Flagging and corrections of stage data ----
# Visually inspect the interactive plots saved in "/Data/Stage/quality_controlled/QC_plots"
# and fill out the "[stage1_name]_delete.csv" (data points that need to be removed) 
# and "[stage1_name]_flags.csv" (data points that need to be flagged) files.
# If there are gaps >1 hr that can not be approximated with linear infilling,
# prepare a "Stage/quality_controlled/Estimations/[stage1_name]_stage_estimations.csv" file

dt = copy(stage1_cleaned)
dt = dt[,-'Stage_m']

## Load and incorporate estimated stage data
#est = fread(glue("Discharge/Stage/quality_controlled/Estimations/{stage1_name}_stage_estimation.csv"))
#est = est[, c('Datetime',glue('Stage_{stage1_name}_cm_model'),'CI_max','CI_min')]
#setnames(est, glue('Stage_{stage1_name}_cm_model'), 'Stage_cm_model')
#dt = merge(dt, est, by = 'Datetime', all.x = T)

## Load deletion file and delete corrected stage values
del = fread(glue("Stage/quality_controlled/Flagging/{stage1_name}_delete.csv"))
del = del[, datetime_start := ymd_hm(datetime_start, tz = timezone)]
del = del[, datetime_end := ymd_hm(datetime_end, tz = timezone)]

for (x in 1:nrow(del)) {
  dt = dt[Datetime >= del$datetime_start[x] & Datetime <= del$datetime_end[x], Stage_cm_corr := NA]
}

## Gap fill NA values linearly & apply a half-hourly moving average. 
na_indices = which(is.na(dt$Stage_cm_corr))
dt$Stage_cm_corr = na.approx(dt$Stage_cm_corr)
dt = dt[, Stage_cm_corr := rollmean(Stage_cm_corr, k = 6, align = "center", fill = NA)] #smoothing timeseries to halfhourly averages
dt = dt[, Stage_cm_corr := round(Stage_cm_corr,2)]
dt = dt[, CI_max := Stage_cm_corr]
dt = dt[, CI_min := Stage_cm_corr]
#dt = dt[, CI_max := rollmean(CI_max, k = 6, align = "center", fill = NA)] #smoothing timeseries to halfhourly averages
#dt = dt[, CI_min := rollmean(CI_min, k = 6, align = "center", fill = NA)] #smoothing timeseries to halfhourly averages

## Load flagging file
flags = fread(glue("Stage/quality_controlled/Flagging/{stage1_name}_flags.csv"))
flags = flags[, datetime_start := ymd_hm(datetime_start, tz = timezone)]
flags = flags[, datetime_end := ymd_hm(datetime_end, tz = timezone)]

## Add flags and flag comments
dt = dt[, Stage_flag := NA]
dt = dt[, Stage_flag_comment := NA]
for (x in 1:nrow(flags)) {
  dt = dt[, Stage_flag := ifelse(Datetime >= flags$datetime_start[x] & Datetime <= flags$datetime_end[x], flags$Stage_flag[x],Stage_flag)]
  dt = dt[, Stage_flag_comment := ifelse(Datetime >= flags$datetime_start[x] & Datetime <= flags$datetime_end[x], flags$Stage_flag_comment[x],Stage_flag_comment)]
}
dt = dt[na_indices, Stage_flag := "EST"]
dt = dt[na_indices, Stage_flag_comment := "Noise, removed and linearly infilled."]
dt = dt[, Stage_flag := ifelse(is.na(Stage_flag), "AV", Stage_flag)]

### Final plot ----
ymin = floor(min(dt$Stage_cm_corr, na.rm = TRUE) / 5) * 5
ymax = ceiling(max(dt$Stage_cm_corr, na.rm = TRUE) / 5) * 5
yinterval = 5

plot = copy(dt[, .(Datetime, Stage_cm_raw, Stage_cm_corr, Stage_flag)])
plot[is.na(Stage_flag) | Stage_flag == "", Stage_flag := "none"]   # label unflagged points
plot[, Stage_flag := factor(Stage_flag)]
plot[, hover := paste0("Datetime: ", format(Datetime, "%Y-%m-%d %H:%M", tz = timezone),
                       "<br>Stage: ", round(Stage_cm_corr, 2), " cm",
                       "<br>Flag: ", Stage_flag)]

invisible(lapply(year_start:year_end, function(yr) {
  p1 = ggplot(plot, aes(x = Datetime)) +
        geom_point(aes(y = Stage_cm_corr, color = Stage_flag, text = hover),
               size = 0.8, na.rm = TRUE) +                                          # corr, colored by flag
        scale_x_datetime(date_breaks="7 days",date_labels="%Y-%m-%d",
                     limits = as.POSIXct(c(glue("{yr}-01-01 00:00"),
                                           glue("{yr + 1}-01-01 00:00")), tz = timezone))+
        scale_y_continuous(limits = c(ymin, ymax), breaks = seq(ymin, ymax, yinterval)) +
        theme_bw() + ylab("Stage [cm]") + xlab("") + labs(color = "Flag")
  
  gg1 = ggplotly(p1, tooltip = "text") %>%
          layout(legend = list(orientation = "v", x = 0.7, y = 0.8))
  
  p2 = ggplot(data = plot) +
    geom_line(aes(x = Datetime, y = Stage_cm_raw,  color = "Raw")) +
    geom_line(aes(x = Datetime, y = Stage_cm_corr, color = "Corrected")) +
    scale_color_manual(name = "Stage type",                      # legend title
                       values = c("Raw" = "red", "Corrected" = "black"),
                       breaks = c("Corrected", "Raw")) +         # legend order
    scale_x_datetime(date_breaks = "7 days", date_labels = "%Y-%m-%d",
                     limits = as.POSIXct(c(glue("{yr}-01-01 00:00"),
                                           glue("{yr + 1}-01-01 00:00")), tz = timezone)) +
    scale_y_continuous(limits = c(ymin, ymax), breaks = seq(ymin, ymax, yinterval)) +
    theme_bw() + ylab("Stage [cm]") + xlab("")
  
  gg2 = ggplotly(p2) %>%
    layout(legend = list(title = list(text = "Stage type"),
                         orientation = "v", x = 0.7, y = 0.8))
  
  saveWidget(ggplotly(gg1), file = glue("Stage/quality_controlled/Final_plots/{stage1_name}_qaqc_flaglabels_{yr}.html"))
  saveWidget(ggplotly(gg2), file = glue("Stage/quality_controlled/Final_plots/{stage1_name}_qaqc_{yr}.html"))
}))

# Write final corrected datafile
final = dt[, c('Datetime', 'Stage_cm_corr', 'CI_max', 'CI_min', 'Stage_cm_raw', 'Stage_flag', 'Stage_flag_comment')]
final = final[, Datetime := format(Datetime, "%Y-%m-%d %H:%M")]
fwrite(final, glue("Stage/quality_controlled/{stage1_name}_stage_QAQC.csv"))
