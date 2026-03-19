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
setwd("K:/tire-toxin/data")
## Enter sensor names.
watershed = "chase"
stage_name = "chase_usBT"
## Load QAQC'd stage data
stage = fread(glue("Discharge/Stage/quality_controlled/{stage_name}_stage_QAQC.csv"))
## Read discharge start and end times
q = fread(glue("Discharge/Stage/associated_stage/{watershed}_discharge_metadata.csv"))

## Format q
q$ID = ymd_hm(q$ID)
q = q[,Start_time := floor_date(ymd_hms(paste(Date,Start_time)), "5 minutes")]
q = q[,End_time := floor_date(ymd_hms(paste(Date,End_time)), "5 minutes")]
q = q[, c("ID", "Start_time", "End_time")]

## Extract stage timeseries and calculate average
stage_avg = list()
stage_stdv = list()
stage_max = list()
stage_min = list()
stage_flag = list()
d = list()
for (x in 1:nrow(q)) {
  a = stage[Datetime >= q[x]$Start_time & Datetime <= q[x]$End_time]
  stage_avg = append(stage_avg, mean(a$Stage_cm_corr))
  stage_stdv = append(stage_stdv, sd(a$Stage_cm_corr))
  stage_min = append(stage_min, min(a$Stage_cm_corr))
  stage_max = append(stage_max, max(a$Stage_cm_corr))
  stage_flag = append(stage_flag, a[1]$Stage_flag)
}

extract = data.table(ID = q$ID)
extract = extract[, Stage_avg := unlist(stage_avg)]
extract = extract[, Stage_stdv := unlist(stage_stdv)]
extract = extract[, Stage_max := unlist(stage_max)]
extract = extract[, Stage_min := unlist(stage_min)]
extract = extract[, Stage_delta := NA]
extract = extract[, Stage_flag := unlist(stage_flag)]

fwrite(extract, glue("Discharge/Stage/associated_stage/{watershed}_associated_stage.csv"))
