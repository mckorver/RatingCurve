## This script is for extracting average stage data associated to a discharge measurement
## Double hashtags (##) indicate and explanation. Single hashtags (#) can be uncommented for additional analyses.

## Load packages
library(data.table)
library(tidyverse)
library(glue)

## Set working directory
setwd("K:/Autosalt/rating_curves")
Sys.setenv(TZ = "Etc/GMT+8")
timezone = "Etc/GMT+8"

## Enter site name.
site_name = "Stephanie_ASUS"
Qdownload = "20261216"

## Read discharge data file
q = fread(glue("Data/Discharge/Qdatabase_{Qdownload}.csv"))

## Reformat discharge data
met = copy(q)
met = q[,-c(13:16)] # remove stage data
colnames(met) = c('dose_id','CF_id','Date','EC_sensor','Start_time','End_time','Middle_peak_time',
                'Q_meas','Q_rel_unc','CF','Salt_amount','Mixing','Stage_delta','Q_flag','Comments') # Assign new colnames
met = met[, ID := ymd_hms(paste(Date,Middle_peak_time), tz = timezone)]
met = met[, ID := first(ID), by = dose_id]
met = met[, Final_rating_curve := 'Y']
met = met[, WTY := ifelse(month(Date) %in% c(10,11,12), year(Date) + 1, year(Date))]
met = met[, Shift := 0]
met = met[, Old_new := "New"]
setorder(met, ID)
met[, Event_no := cumsum(
  is.na(shift(ID)) |                                          # first row
    difftime(ID, shift(ID), units = "days") > 5 |               # gap of more than 5 days
    (shift(Stage_delta) == "F" & Stage_delta == "R" & !is.na(shift(Stage_delta)))  # F -> R
)]
met = met[, Method := "Salt Dilution"]
met = met[, c("ID","dose_id","Final_rating_curve","WTY","Shift","Old_new","Event_no",
              "Date","Method","EC_sensor","Start_time","End_time","Middle_peak_time",
              "Q_meas","Q_rel_unc","CF","CF_id","Q_flag","Salt_amount","Mixing",
              "Stage_delta","Comments")]

met = met[, ID:= format(ID, "%Y-%m-%d %H:%M:%S")]
fwrite(met, glue("Data/Discharge/Qdatabase_{Qdownload}_formatted.csv"))

