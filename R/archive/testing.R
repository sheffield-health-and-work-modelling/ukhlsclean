
library(data.table)
library(tidyverse)
library(ukhlsclean)

#### read wave 16

data <- ukhls_read_wave1(
    root = c("X:/"),
    file = "HAR_PR/PR/USoc/Data/SN6614_2026_12_07/tab/ukhls/",
    full = TRUE)

inflation <- ukhlsclean::cpih
calendar_year <- FALSE

### do all the other cleaning

#######################################################################
#### Save out a dataset containing the key identifiers and weights ####

main_data <- data[, c("pidp", "hidp", "wave_no", "bhps_sample", "strata", "psu",
                      "istrtdaty", "istrtdatm", "istrtdatd")]

### survey weights
#print("survey weights")
weights <- ukhlsclean::clean_survey_weights(data = data)

### demographics
#print("demographics")
demographics <- ukhlsclean::clean_demographic(data = data)

### labour market
#print("labour market")
lmkt <- ukhlsclean::clean_labour_market(data = data,
                                        inflation = inflation)

### work
#print("work")
work <- ukhlsclean::clean_work(data = data, calendar_year = calendar_year)

### benefits
#print("benefits")
benefits <- ukhlsclean::clean_benefits(data = data)

### income
#print("income")
income <- ukhlsclean::clean_income(data = data)

### alcohol
#print("alcohol")
alcohol <- ukhlsclean::clean_alcohol(data = data)

### smoking
#print("smoking")
smoke <- ukhlsclean::clean_smoke(data = data)

### household
#print("household")
hhold <- ukhlsclean::clean_hhold(data = data, calendar_year = calendar_year, inflation = inflation)

### health conditions
#print("health conditions")
health_conditions <- ukhlsclean::clean_health_conditions(data = data)

### self-reported health and well-being
#print("health and wellbeing")
health <- ukhlsclean::clean_health(data = data)

######################
### Merge datasets ###
#print("merge datasets")

merged_data <- merge(main_data, weights,             by = c("pidp", "hidp", "wave_no"))
merged_data <- merge(merged_data, demographics,      by = c("pidp", "hidp", "wave_no"))
merged_data <- merge(merged_data, lmkt,              by = c("pidp", "hidp", "wave_no"))
merged_data <- merge(merged_data, work,              by = c("pidp", "hidp", "wave_no"))
merged_data <- merge(merged_data, benefits,          by = c("pidp", "hidp", "wave_no"))
merged_data <- merge(merged_data, income,            by = c("pidp", "hidp", "wave_no"))
merged_data <- merge(merged_data, alcohol,           by = c("pidp", "hidp", "wave_no"))
merged_data <- merge(merged_data, smoke,             by = c("pidp", "hidp", "wave_no"))
merged_data <- merge(merged_data, hhold,             by = c("pidp", "hidp", "wave_no"))
merged_data <- merge(merged_data, health_conditions, by = c("pidp", "hidp", "wave_no"))
merged_data <- merge(merged_data, health,            by = c("pidp", "hidp", "wave_no"))



mapped <- ukhlsclean::Map_EQ5D3L_EQ5D5L(merged_data)

merged_data2 <- merge(merged_data, mapped, by = "pidp", all.x = TRUE)



