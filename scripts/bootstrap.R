library(tidyverse)
library(here)
library(boot)
library(knitr)
library(kableExtra)

df <- read.csv(here("data", "processed", "final_data.csv"), header = TRUE)

data2017 <- df %>%
  filter(year == 2017)

data2017_maternal <- df %>%
  filter(year == 2017 & !is.na(maternal_mortality))
data2017_infant <- df %>%
  filter(year == 2017 & !is.na(infant_mortality))
data2017_under5 <- df %>%
  filter(year == 2017 & !is.na(under5_mortality))
data2017_neonatal <- df %>%
  filter(year == 2017 & !is.na(neonatal_mortality))

# Create table of differences in median mortalities
table <- data.frame(
  mortality = c("Maternal", "Infant", "Under-5", "Neonatal")
)

#median <- data2017 |>
#  group_by(armed_conflict) |>
#  summarise(
#            median.maternal_mortality = median(maternal_mortality, na.rm = T),
#            median.infant_mortality = median(infant_mortality, na.rm = T),
#            median.under5_mortality = median(under5_mortality, na.rm = T),
#            median.neonatal_mortality = median(neonatal_mortality, na.rm = T)
#)

meddiff.maternal_mortality <- median(data2017[data2017$armed_conflict == 1,]$maternal_mortality, na.rm = T) -
  median(data2017[data2017$armed_conflict == 0,]$maternal_mortality, na.rm = T)

meddiff.infant_mortality <- median(data2017[data2017$armed_conflict == 1,]$infant_mortality, na.rm = T) -
  median(data2017[data2017$armed_conflict == 0,]$infant_mortality, na.rm = T)

meddiff.under5_mortality <- median(data2017[data2017$armed_conflict == 1,]$under5_mortality, na.rm = T) -
  median(data2017[data2017$armed_conflict == 0,]$under5_mortality, na.rm = T)

meddiff.neonatal_mortality <- median(data2017[data2017$armed_conflict == 1,]$neonatal_mortality, na.rm = T) -
  median(data2017[data2017$armed_conflict == 0,]$neonatal_mortality, na.rm = T)

table$meddif <- c(meddiff.maternal_mortality, meddiff.infant_mortality, meddiff.under5_mortality, meddiff.neonatal_mortality)

# Use bootstrap
get_maternal_median_diff <- function(data, indices) {
  sample_data <- data[indices, ]
  group_meds <- tapply(sample_data$maternal_mortality, sample_data$armed_conflict, FUN = median)
  meddiff <- group_meds[2] - group_meds[1]
  return(meddiff)
}
get_infant_median_diff <- function(data, indices) {
  sample_data <- data[indices, ]
  group_meds <- tapply(sample_data$infant_mortality, sample_data$armed_conflict, FUN = median)
  meddiff <- group_meds[2] - group_meds[1]
  return(meddiff)
}
get_under5_median_diff <- function(data, indices) {
  sample_data <- data[indices, ]
  group_meds <- tapply(sample_data$under5_mortality, sample_data$armed_conflict, FUN = median)
  meddiff <- group_meds[2] - group_meds[1]
  return(meddiff)
}
get_neonatal_median_diff <- function(data, indices) {
  sample_data <- data[indices, ]
  group_meds <- tapply(sample_data$neonatal_mortality, sample_data$armed_conflict, FUN = median)
  meddiff <- group_meds[2] - group_meds[1]
  return(meddiff)
}

set.seed(2026)
bootout_maternal <- boot(data2017_maternal, statistic = get_maternal_median_diff, strata = data2017_maternal$armed_conflict, R = 1000)
bootout_infant <- boot(data2017_infant, statistic = get_infant_median_diff, strata = data2017_infant$armed_conflict, R = 1000)
bootout_under5 <- boot(data2017_under5, statistic = get_under5_median_diff, strata = data2017_under5$armed_conflict, R = 1000)
bootout_neonatal <- boot(data2017_neonatal, statistic = get_neonatal_median_diff, strata = data2017_neonatal$armed_conflict, R = 1000)

boot.ci(boot.out = bootout_maternal, conf = 0.95, type = c("bca"))
boot.ci(boot.out = bootout_infant, conf = 0.95, type = c("bca"))
boot.ci(boot.out = bootout_under5, conf = 0.95, type = c("bca"))
boot.ci(boot.out = bootout_neonatal, conf = 0.95, type = c("bca"))

table$bootstrap_ci <- c("(42.6, 284.4)", "(7.67, 30.20)", "(8.85, 46.90)", "(4.02, 17.03)")

# Export table
tab <- kable(
  table,
  format = "html",
  caption = "Difference in Median Mortality (95% Bootstrap Confidence Intervals) Based on Armed Conflict",
  col.names = c("Mortality", "Difference in median mortality", "95% bootstrap confidence interval"),
  align = rep("c", ncol(table)))

tab <- gsub(
  "<table",
  '<table style="border-collapse:collapse; text-align:center; margin:auto;"',
  tab
)

tab <- gsub(
  "<th ",
  '<th style="text-align:center; border:1px solid black; padding:6px;" ',
  tab,
  fixed = TRUE
)

tab <- gsub(
  "<td",
  '<td style="text-align:center; border:1px solid black; padding:6px;"',
  tab
)

writeLines(tab, here("outputs", "table04_median-difference-mortality-bootstrap_ci.html"))
