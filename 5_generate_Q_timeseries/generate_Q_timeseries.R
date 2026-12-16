## This script uses a rating curve to convert stage timeseries into discharge timeseries

# Install and/or load packages
#install.packages('ggplot2')
#install.packages('plotly')
#install.packages('tidyverse')
#install.packages('stats')
#install.packages('readxl')
#install.packages('KScorrect')
#install.packages('glue')

library(data.table)
library(tidyverse)
library(lubridate)
library(plotly)
library(htmlwidgets)
library(glue)

## Set stage location name and rating curve version
stage_name = "Chase_usBT"
version = "v1"
plot_title = "Chase river"

## Set working directory
setwd("K:/tire-toxin/data")

## Calculations ----
stage = fread(glue("Discharge/Stage/quality_controlled/{stage_name}_stage_QAQC.csv"))
stage = stage[, Stage_cm_corr_round := round(Stage_cm_corr, digits = 1)]
stage = stage[, CI_max_round := round(CI_max, digits = 1)]
stage = stage[, CI_min_round := round(CI_min, digits = 1)]
rc = fread(glue("RatingCurves/{stage_name}_ratingcurve_{version}.csv"))
rc = setnames(rc, c("Stage_avg", "Q_model", "Max_CI", "Min_CI"), c("Stage_cm_corr_round", "Q_model_m3s","Q_95CI_upper","Q_95CI_lower"))
rc = rc[, Stage_cm_corr_round := round(Stage_cm_corr_round, digits = 1)]

hQ = merge(stage[, c("Datetime","Stage_cm_corr","Stage_cm_corr_round","Stage_cm_raw","Stage_flag","Stage_flag_comment")], 
           rc[, c("Stage_cm_corr_round","Q_model_m3s","Q_95CI_upper","Q_95CI_lower")], 
           by = "Stage_cm_corr_round", all.x = T)
hQ2 = merge(stage[, c("Datetime","CI_max_round")], 
           rc[, c("Stage_cm_corr_round","Q_95CI_upper")], 
           by.x = "CI_max_round", by.y = "Stage_cm_corr_round", all.x = T)
hQ2 = setnames(hQ2, "Q_95CI_upper","Q_95CI_upper2")
hQ2 = hQ2[,-'CI_max_round']
hQ3 = merge(stage[, c("Datetime","CI_min_round")], 
            rc[, c("Stage_cm_corr_round","Q_95CI_lower")], 
            by.x = "CI_min_round", by.y = "Stage_cm_corr_round", all.x = T)
hQ3 = setnames(hQ3, "Q_95CI_lower","Q_95CI_lower2")
hQ3 = hQ3[,-'CI_min_round']
hQ = merge(merge(hQ,hQ2,by = 'Datetime', all.x = T),hQ3,by = 'Datetime', all.x = T)

hQ = hQ[, Q_95CI_upper := ifelse(is.na(Q_95CI_upper2) | (Q_95CI_upper > Q_95CI_upper2), Q_95CI_upper, Q_95CI_upper2)]
hQ = hQ[, Q_95CI_lower := ifelse(is.na(Q_95CI_lower2) | (Q_95CI_lower < Q_95CI_lower2), Q_95CI_lower, Q_95CI_lower2)]
hQ = hQ[, -c('Q_95CI_upper2','Q_95CI_lower2')]

hQ = hQ[,c("Datetime","Q_model_m3s","Q_95CI_upper","Q_95CI_lower","Stage_cm_corr","Stage_cm_raw","Stage_flag","Stage_flag_comment")]
hQ$Datetime = ymd_hm(hQ$Datetime)
hQ = hQ[order(Datetime)]

cols = c("Discharge"="black","Discharge 95% CI"="grey","Stage: AV"="blue","Stage: SVC"="red","Stage: EST"="green","Stage: EST;SVC"="darkgreen")
gg = ggplotly(ggplot() +
      geom_point(data = hQ[Stage_flag=="AV"], aes(x = Datetime, y = Stage_cm_corr/10, color = "Stage: AV", fill = "Stage: AV", group = Stage_flag_comment), size = 0.05) +
      geom_point(data = hQ[Stage_flag=="SVC"], aes(x = Datetime, y = Stage_cm_corr/10, color = "Stage: SVC", fill = "Stage: SVC", group = Stage_flag_comment), size = 0.05) +
      geom_point(data = hQ[Stage_flag=="EST"], aes(x = Datetime, y = Stage_cm_corr/10, color = "Stage: EST", fill = "Stage: EST", group = Stage_flag_comment), size = 0.05) +
      geom_point(data = hQ[Stage_flag=="EST;SVC"], aes(x = Datetime, y = Stage_cm_corr/10, color = "Stage: EST;SVC", fill = "Stage: EST;SVC", group = Stage_flag_comment), size = 0.05) +
      geom_ribbon(data = hQ, aes(x = Datetime, ymin = Q_95CI_lower, ymax = Q_95CI_upper, color = "Discharge 95% CI", fill = "Discharge 95% CI")) +
      geom_line(data = hQ, aes(x = Datetime, y = Q_model_m3s, color = "Discharge", fill = "Discharge")) +
      scale_x_datetime(date_breaks = "1 month",  date_labels = "%b %Y") +
      scale_colour_manual(name="",values=cols,guide = guide_legend(override.aes=aes(fill=NA))) +
      scale_fill_manual(name="",values=cols, guide="none") +
      theme_bw() + ggtitle(glue("{plot_title}")) +
        theme(legend.key.size = unit(24,"pt"),
              legend.text=element_text(size=12))) %>% 
  layout(legend = list(orientation = 'v', x = 0.75, y = 0.9),
         yaxis = list(title = "Stage (cm<sup>-1</sup>) / Discharge (m<sup>3</sup>/s)"))

### Output ----
saveWidget(ggplotly(gg), file = glue("Discharge/hQ_timeseries/Plots/{stage_name}_hQ_{version}.html"))
final = copy(hQ)
final = final[,Datetime := format(Datetime, "%Y-%m-%d %H:%M")]
fwrite(final, glue("Discharge/hQ_timeseries/{stage_name}_hQ_{version}.csv"))

### Outputs for specific occasions ----
## Tire toxin workshop
plot1 = copy(hQ)
plot1 = plot1[,c("Datetime", "Q_model_m3s","Stage_cm_corr")]
plot1 = data.table(pivot_longer(plot1, cols=c(2:3), names_to = "Variable", values_to = "value"))
plot1 = plot1[, Variable := Variable][Variable == "Stage_cm_corr", Variable := "Water level (cm)"]
plot1 = plot1[, Variable := Variable][Variable == "Q_model_m3s", Variable := "Discharge (m\u00b3/s)"]
plot1 = plot1[, Variable := factor(Variable, levels = c("Water level (cm)","Discharge (m\u00b3/s)"))]

ggplot(data = hQ) +
  geom_line(aes(x = Datetime, y = value, colour = Variable), linewidth = 1) +
  geom_ribbon(aes(x = Datetime, ymin = Q_95CI_lower, ymax = Q_95CI_upper), color = "grey", fill = "grey") +
  facet_grid(rows=vars(Variable), scales = 'free', switch = "y") +
  #geom_line(data = hQ, aes(x = Datetime, y = Q_model_m3s), color = "black") +
  scale_x_datetime(date_breaks = "3 month",  date_labels = "%b %Y") +
  scale_colour_manual(name="",values=c("Discharge (m\u00b3/s)"="black","Water level (cm)"="blue")) +
  theme_bw() + ggtitle(glue("{plot_title}"))+
  theme(panel.grid = element_blank(),
        plot.title = element_text(size = 18),
        legend.position = "none",
        strip.text = element_text(size = 16),
        strip.background = element_blank(),
        strip.placement = "outside",
        axis.title = element_blank(),
        axis.text = element_text(colour = "black", size = 14))
ggsave(glue("K:/tire-toxin/figures/{stage_name}_hQ_{version}_overview.png"))

plot2 = copy(hQ)
plot2 = plot2[,c("Datetime", "Stage_cm_corr")]
plot2 = plot2[Datetime > as.POSIXct("2025-01-03") & Datetime < as.POSIXct("2025-01-25")]

ggplot(data = plot2) +
  geom_line(aes(x = Datetime, y = Stage_cm_corr), colour = "blue", linewidth = 1) +
  scale_x_datetime(date_breaks = "5 days",  date_labels = "%d %b %y") +
  theme_bw() + ylab("Water level (cm)") + ggtitle(glue("{plot_title}"))+
  theme(panel.grid = element_blank(),
        plot.title = element_text(size = 22),
        legend.position = "none",
        axis.title.x = element_blank(),
        axis.title.y = element_text(colour = "black", size = 20),
        axis.text = element_text(colour = "black", size = 18))
ggsave(glue("K:/tire-toxin/figures/{stage_name}_hQ_{version}_example_dam_repares.png"))

plot3 = copy(hQ)
plot3 = plot3[,c(1:4)]
plot3 = plot3[Datetime > as.POSIXct("2024-10-01") & Datetime < as.POSIXct("2025-11-01")]

ggplot(data = plot3) +
  geom_ribbon(aes(x = Datetime, ymin = Q_95CI_lower, ymax = Q_95CI_upper, fill = "95% CI")) +
  geom_line(aes(x = Datetime, y = Q_model_m3s, colour = "Modelled discharge"), linewidth = 0.5) +
  annotate("rect",
           xmin = as.POSIXct(c("2024-12-05", "2025-01-29", "2025-09-27"), tz = "UTC"),
           xmax = as.POSIXct(c("2024-12-08", "2025-02-01", "2025-09-30"), tz = "UTC"),
           ymin = -Inf, ymax = Inf,
           fill = "yellow", alpha = 0.3) +
  scale_colour_manual(name = NULL,
                    values = c("Modelled discharge" = "#333333")) +
  scale_fill_manual(name = NULL, values = c("95% CI" = "grey")) +
  scale_x_datetime(breaks = "2 months", date_labels = "%B %Y") +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.05))) +
  xlab("") + 
  ylab(expression(Discharge~(m^3/s))) + 
  theme_bw() +
  theme(legend.position = c(0.65, 0.8),
        legend.spacing.x = unit(0, "cm"),
        legend.margin = margin(0, 0, 0, 0),
        axis.text.x = element_text(angle = 45, hjust = 1, size = 8),
        panel.grid = element_blank()) +
  guides(colour = guide_legend(order = 1),
         fill   = guide_legend(order = 2))
ggsave("Chase_Q_timeseries.png", width = 5.5, height = 4)              
