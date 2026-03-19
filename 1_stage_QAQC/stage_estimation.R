## Estimate stage data through LOESS regression with other sensor

## Load packages
library(data.table)
library(tidyverse)
library(readxl)
library(ggplot2)
library(plotly)
library(stats)
library(htmlwidgets)
library(glue)

## Set variables
setwd("K:/tire-toxin/data") # Set working directory
stage1_name = "chase_ds" # Enter sensor names. Stage1 is the dataset with data gaps.
stage2_name = "chase_usBT" # Stage2 is the dataset that you will use to fill those data gaps with estimates.
span_width = 0.5 # Set span width for LOESS regression
gap_start = ymd_hms("2024-11-30 20:55:00") # Set the time range of the gap: NOTE set it 10 min earlier
gap_end = ymd_hms("2024-12-12 10:05:00") # NOTE set it 10 min later
start_time = ymd_hms("2024-10-10 00:00:00") # Set the time range within which you want to establish a stage-stage relation
end_time = ymd_hms("2025-02-12 10:05:00")

## CALCULATIONS ----
## Load datasets
stage1 = data.table(read_excel(glue("Discharge/Stage/processed/{stage1_name}_stage_master.xlsx")))
stage2 = data.table(fread(glue("Discharge/Stage/quality_controlled/{stage2_name}_stage_QAQC.csv")))

## Prep/format datasets
stage1 = stage1[,c("Datetime", "Water Level (m)")]
stage1 = setnames(stage1,"Water Level (m)", "Stage_m")
#stage1 = stage1[, Datetime := round_date(Datetime, unit = "5 min")]
Datetime_seq = data.table(Datetime = full_seq(c(stage1$Datetime[1],tail(stage1$Datetime,n=1)), period = 300)) # Check for missing datetimes
stage1 = merge(stage1, Datetime_seq, all.y = T, by = 'Datetime') # Missing datetimes get assigned NA values
stage1 = stage1[, Stage1_cm_raw := Stage_m * 100] # Convert to cm
stage1 = stage1[, Stage1_cm_corr := ifelse(Stage1_cm_raw < 0, NA, Stage1_cm_raw)] # Remove all negative measurements
stage1 = stage1[Datetime != shift(Datetime, fill = 0),] # Remove duplicate timestamps

stage2 = stage2[,c("Datetime", "Stage_cm_corr")]
stage2 = setnames(stage2,"Stage_cm_corr", "Stage2_cm_corr")
stage2 = stage2[,Datetime := ymd_hm(Datetime)]
#stage2 = stage2[,c("Datetime", "Water Level (m)")]
#stage2 = setnames(stage2,"Water Level (m)", "Stage_m")
#stage2 = stage2[, Datetime := round_date(Datetime, unit = "5 min")]
#Datetime_seq = data.table(Datetime = full_seq(c(stage2$Datetime[1],tail(stage2$Datetime,n=1)), period = 300)) # Check for missing datetimes
#stage2 = merge(stage2, Datetime_seq, all.y = T, by = 'Datetime') # Missing datetimes get assigned NA values
#stage2 = stage2[, Stage2_cm_raw := Stage_m * 100] # Convert to cm
#stage2 = stage2[, Stage2_cm_corr := ifelse(Stage2_cm_raw < 0, NA, Stage2_cm_raw)] # Remove all negative measurements
#stage2 = stage2[Datetime != shift(Datetime, fill = 0),] # Remove duplicate timestamps

## Merge and filter for date range of regression
dt = merge(stage1[,c('Datetime','Stage1_cm_corr')],stage2[,c('Datetime','Stage2_cm_corr')], by = 'Datetime', all.x = T)
dt = dt[Datetime >= start_time & Datetime <= end_time]
dt = dt[,-'Datetime']
dt = na.omit(dt)
dt = setorder(dt,Stage2_cm_corr)

## Plot a loess regression predicting stage 1 from stage 2 and predict confidence intervals.
m1 = loess(Stage1_cm_corr ~ Stage2_cm_corr, data=dt, span=span_width)
dt = dt[, Stage1_cm_model := predict(m1)]
dt = dt[, e := residuals(m1)^2]
m2 = loess(e ~ Stage2_cm_corr, data=dt, span=span_width)
dt = dt[, sd := sqrt(predict(m2))]
dt = dt[, CI_max := Stage1_cm_model + (sd*1.96)]
dt = dt[, CI_min := Stage1_cm_model - (sd*1.96)]
dt = dt[,-c('e','sd')]
dt = na.omit(dt)

ggplot() +
  geom_point(data = dt, aes(x = Stage2_cm_corr, y = Stage1_cm_corr), size = 0.5, color = "#023E8A") +
  geom_ribbon(data = dt, aes(x = Stage2_cm_corr, ymin = CI_min, ymax = CI_max), fill = "grey", alpha = 0.5) +
  geom_line(data = dt, aes(x = Stage2_cm_corr, y = Stage1_cm_model),linewidth = 1) + 
  theme_bw() + xlab(glue("{stage2_name} [cm]")) + ylab(glue("{stage1_name} [cm]")) + 
  labs(title = glue("Loess fit - {stage1_name}")) +
  annotate(geom = "text", x = 60, y = c(120,130), label = list(paste0("Span width: ", span_width),
                                                             paste0("Regression period: ", start_time,
                                                                    " to ",end_time)), size = 4) 
ggsave(glue("Discharge/Stage/quality_controlled/Estimations/{stage1_name}_loess_regression.png"))

## Create stage2 - stage1 lookup table
lt = copy(dt)
lt = lt[, Stage2_cm_corr := round(Stage2_cm_corr, digits = 2)]
lt = lt[, Stage1_cm_model := round(Stage1_cm_model, digits = 2)]
lt = unique(lt, by = "Stage2_cm_corr")
lt = lt[,-'Stage1_cm_corr']
lt1 = as.data.table(approx(lt$Stage2_cm_corr, lt$Stage1_cm_model, method = "linear", n = ((max(lt$Stage2_cm_corr)*100 + 1)- (min(lt$Stage2_cm_corr)*100))))
lt2 = as.data.table(approx(lt$Stage2_cm_corr, lt$CI_max, method = "linear", n = ((max(lt$Stage2_cm_corr)*100 + 1)- (min(lt$Stage2_cm_corr)*100))))
lt3 = as.data.table(approx(lt$Stage2_cm_corr, lt$CI_min, method = "linear", n = ((max(lt$Stage2_cm_corr)*100 + 1)- (min(lt$Stage2_cm_corr)*100))))
lt = merge(merge(lt1,lt2, by = 'x', all.x = T),lt3, by = 'x', all.x = T)
colnames(lt) = c("Stage2_cm_corr","Stage1_cm_model","CI_max","CI_min")
lt = lt[, Stage2_cm_corr := round(Stage2_cm_corr, digits = 2)]
lt = lt[, Stage1_cm_model := round(Stage1_cm_model, digits = 2)]
lt = lt[, CI_max := round(CI_max, digits = 2)]
lt = lt[, CI_min := round(CI_min, digits = 2)]

## Add modeled stage 1 to timeseries of stage 2
stage2 = stage2[, Stage2_cm_corr := round(Stage2_cm_corr, digits = 2)]
final = merge(stage2, lt, by = 'Stage2_cm_corr', all.x = T)
final = merge(final, stage1, by = 'Datetime', all.x = T)
final = final[, Stage1_cm_model := ifelse(Datetime < start_time | Datetime > end_time, NA, Stage1_cm_model)]
final = final[, CI_max := ifelse(Datetime < start_time | Datetime > end_time, NA, CI_max)]
final = final[, CI_min := ifelse(Datetime < start_time | Datetime > end_time, NA, CI_min)]
final = final[, c('Datetime','Stage2_cm_corr','Stage1_cm_corr','Stage1_cm_model', 'CI_max','CI_min')]

## Calculate RMSE of predicted vs. observed stage
val = final[!(is.na(Stage1_cm_corr)) & !(is.na(Stage1_cm_model))]
val = val[, resid_sqr := (Stage1_cm_corr - Stage1_cm_model)^2]
RMSE = sqrt(sum(val$resid)/(nrow(val)-2))

## Plot and write results
plot = copy(final)
colnames(plot) = c('Datetime',glue('Stage_{stage2_name}_cm_corr'),glue('Stage_{stage1_name}_cm_corr'),
                    glue('Stage_{stage1_name}_cm_model'),'CI_max','CI_min')
plot = data.table(pivot_longer(plot, cols = 2:6, names_to = "Stage_type", values_to = "Stage_cm"))
plot = setorder(plot, Stage_type, Datetime)
gg1 = ggplotly(ggplot(data = plot) + 
  geom_line(aes(x = Datetime, y = Stage_cm, color = Stage_type)) +
  scale_x_datetime(date_breaks = "1 month",  date_labels = "%b %Y") +
  scale_color_manual(values = c("blue","lightblue","grey","black","red")) +
  theme_bw() + ylab("Stage [cm]") + xlab("") +
  annotate(geom = "text", x = ymd_hm("2025-06-01 00:00"),y = 150, label = paste0("RMSE: ", round(RMSE,3)))) %>%
  layout(legend = list(title=NA,orientation = 'v', x = 0.7, y = 0.8))
saveWidget(ggplotly(gg1), file = glue("Discharge/Stage/quality_controlled/QC_plots/{stage1_name}_estimation.html"))

final[, Stage1_cm_model := ifelse(Datetime < gap_start | Datetime > gap_end, NA, Stage1_cm_model)]
final[, CI_max := ifelse(Datetime <= gap_start | Datetime >= gap_end, NA, CI_max)]
final[, CI_min := ifelse(Datetime <= gap_start | Datetime >= gap_end, NA, CI_min)]
colnames(final) = c('Datetime',glue('Stage_{stage2_name}_cm_corr'),glue('Stage_{stage1_name}_cm_corr'),
                   glue('Stage_{stage1_name}_cm_model'),'CI_max','CI_min')
fwrite(final, glue("Discharge/Stage/quality_controlled/Estimations/{stage1_name}_stage_estimation.csv"))

