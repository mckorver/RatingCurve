## This script is for extracting average stage data associated to a discharge measurement
## Double hashtags (##) indicate and explanation. Single hashtags (#) can be uncommented for additional analyses.

## Load packages
library(data.table)
library(tidyverse)
library(zoo)
library(xts)
library(readxl)
library(glue)

## Set working directory
setwd("K:/Autosalt/rating_curves")
Sys.setenv(TZ = "Etc/GMT+8")
timezone = "Etc/GMT+8"

## Enter sensor names.
sensor_name = "Stephanie_ASUS"
Qdownload = "20261216_formatted"

## Load QAQC'd stage data
stage = fread(glue("Data/Stage/quality_controlled/{sensor_name}_stage_QAQC.csv"))
stage = stage[, Datetime := ymd_hm(Datetime, tz = timezone)]

## Read discharge data file
q = fread(glue("Data/Discharge/Qdatabase_{Qdownload}.csv"))
colnames_q = names(q)

## Format q
q = q[,start_date := round_date(ymd_hms(paste(Date,Start_time), tz = timezone), "5 minutes")]
q = q[, end_date := fifelse(End_time < Start_time,
                            round_date(ymd_hms(paste(Date + 1, End_time), tz = timezone), "5 minutes"),
                            round_date(ymd_hms(paste(Date,     End_time), tz = timezone), "5 minutes"))]

## Extract stage timeseries and calculate average
stage_avg = list()
stage_stdv = list()
stage_max = list()
stage_min = list()
stage_flag = list()
d = list()
for (x in 1:nrow(q)) {
  a = stage[Datetime >= q[x]$start_date & Datetime <= q[x]$end_date]
  stage_avg = append(stage_avg, mean(a$Stage_cm_corr))
  stage_stdv = append(stage_stdv, sd(a$Stage_cm_corr))
  stage_min = append(stage_min, min(a$Stage_cm_corr))
  stage_max = append(stage_max, max(a$Stage_cm_corr))
  stage_flag = append(stage_flag, a[1]$Stage_flag)
}

extract = data.table(dose_id = q$dose_id, EC_sensor = q$EC_sensor, CF_id = q$CF_id)
extract = extract[, Stage_avg := unlist(stage_avg)]
extract = extract[, Stage_stdv := unlist(stage_stdv)]
extract = extract[, Stage_max := unlist(stage_max)]
extract = extract[, Stage_min := unlist(stage_min)]
extract = extract[, Stage_flag := unlist(stage_flag)]
colnames_s = names(extract)

## Merge stage data with rating curve metadata file
colnames = c(colnames_q[1:20],c("Stage_avg","Stage_min","Stage_max","Stage_stdv","Stage_delta","Stage_flag","Comments"))
merged = merge(q, extract, all = T, by = c('dose_id','EC_sensor','CF_id'))
merged = merged[, ..colnames]

## Calculate averages in metadata file
avg_cols   = c("Q_meas","Q_rel_unc","Stage_avg","Stage_stdv")
other_cols = setdiff(names(merged), c("dose_id","CF_id", avg_cols, c("EC_sensor","Stage_max","Stage_min")))

a  = merged[, lapply(.SD, mean, na.rm = TRUE), by = c('dose_id','CF_id'), .SDcols = avg_cols]
o  = merged[, lapply(.SD, first),              by = c('dose_id','CF_id'), .SDcols = other_cols]
mx = merged[, .(Stage_max = max(Stage_max, na.rm = TRUE),
                Stage_min = min(Stage_min, na.rm = TRUE)), by = c('dose_id','CF_id')]

merge_avg = Reduce(function(x, y) x[y, on = c("dose_id","CF_id")], list(a, o, mx))
merge_avg = merge_avg[, EC_sensor := "Averaged"]
setcolorder(merge_avg, intersect(names(merged), names(merge_avg)))

## Create a final, formatted metadata file
final = rbind(merged, merge_avg)
setorder(final, ID,EC_sensor)
final = final[, Final_rating_curve := ifelse(EC_sensor == "Averaged", "Y","N")]
final = final[, ID:= format(ID, "%Y-%m-%d %H:%M")]

fwrite(final, glue("Metadata/{sensor_name}_ratingcurve_metadata_raw2.csv"))

