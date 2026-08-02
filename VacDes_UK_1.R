# This code does data cleaning and EDA with the United Kingdom YouGov survey data.
# To note, the correlation plot or heatmap is required to be saved manually due to not using ggplot.
# Note: Set working directory to the 'Codes' folder. Ensure 'data' and 'images' are a subfolder inside it.
# Load the datasets.
library(tidyverse)
library(lubridate)
library(fastDummies)
library(rsample)
library(viridis)
library(ggridges)
library(ggplot2)
library(corrplot)
library(readr)

# Set the seed for reproducibility
set.seed(1826179)

# Read the United Kingdom data file from https://github.com/YouGov-Data/covid-19-tracker.
#Encoding was required due to difference in '-'.
df1 <- read_csv("./data/unitedkingdom.csv", locale = locale(encoding = "Windows-1252"))
# Change missing values to NA (eg.: NA, ,__NA__).
df1[df1 == "__NA__"] <- NA
df1[df1 == " "] <- NA
df1[df1 == ""] <- NA

# Convert string to date time.
df1$endtime <- as_date(dmy_hm(df1$endtime))

# Get as many of the vaccine variables in the dataframe.
vaccine_cols <- grep("vac|dose|booster|av1|av2|r1_", names(df1), ignore.case = TRUE, value = TRUE)

# Remove columns with more than 20% missing values except the vaccine columns.
df1 <- df1[, colMeans(is.na(df1)) < 0.2 | names(df1) %in% vaccine_cols]

# Cleaning similar to the face mask predictors reproduced work.
df1$household_size[df1$household_size == "8 or more"] <- "8"
df1$household_size[df1$household_size == "Prefer not to say"] <- NA
df1$household_size[df1$household_size == "Don't know"] <- NA

df1$household_children[df1$household_children == "5 or more"] <- "5"
df1$household_children[df1$household_children == "Prefer not to say"] <- NA

df1$r1_1[df1$r1_1 == "7 - Agree"] <- "7"
df1$r1_1[df1$r1_1 == "1 – Disagree"] <- "1"
df1$r1_2[df1$r1_2 == "7 - Agree"] <- "7"
df1$r1_2[df1$r1_2 == "1 – Disagree"] <- "1"
df1$r1_3[df1$r1_3 == "7 - Agree"] <- "7"
df1$r1_3[df1$r1_3 == "1 – Disagree"] <- "1"
df1$r1_4[df1$r1_4 == "7 - Agree"] <- "7"
df1$r1_4[df1$r1_4 == "1 – Disagree"] <- "1"
df1$r1_5[df1$r1_5 == "7 - Agree"] <- "7"
df1$r1_5[df1$r1_5 == "1 – Disagree"] <- "1"
df1$r1_6[df1$r1_6 == "7 - Agree"] <- "7"
df1$r1_6[df1$r1_6 == "1 – Disagree"] <- "1"
df1$r1_7[df1$r1_7 == "7 - Agree"] <- "7"
df1$r1_7[df1$r1_7 == "1 – Disagree"] <- "1"

protective_cols <- grep("^i12_", names(df1), value = TRUE)

df1[protective_cols][df1[protective_cols] == "Always"] <- "5"
df1[protective_cols][df1[protective_cols] == "Frequently"] <- "4"
df1[protective_cols][df1[protective_cols] == "Sometimes"] <- "3"
df1[protective_cols][df1[protective_cols] == "Rarely"] <- "2"
df1[protective_cols][df1[protective_cols] == "Not at all"] <- "1"

df1[c("PHQ4_1", "PHQ4_3", "PHQ4_4")][is.na(df1[c("PHQ4_1", "PHQ4_3", "PHQ4_4")])] <- "N/A"

df1 <- df1 %>% 
  mutate(across(c(i2_health, household_size, all_of(protective_cols)), as.integer))

# Drop NA values in the dataframe except the vaccine columns.
df1 <- df1 %>%
  drop_na(-all_of(vaccine_cols))


# Cleaning similar to reproduced work on face mask predictors.
df1$protective_behaviour_scale <- apply(df1[protective_cols], 1, median, na.rm = TRUE)

df1$protective_behaviour_binary <- ifelse(
  df1$protective_behaviour_scale >= 4, "Yes", "No"
)

d1_cols <- grep("^d1_", names(df1), value = TRUE)

df1$d1_comorbidities <- "Yes"
df1$d1_comorbidities[df1$d1_health_99 == "Yes"] <- "No"
df1$d1_comorbidities[df1$d1_health_99 == "N/A"] <- NA
df1$d1_comorbidities[df1$d1_health_98 == "Yes"] <- "Prefer_not_to_say"
df1 <- df1[, !names(df1) %in% d1_cols]
df1 <- subset(df1, select = -qweek)

# Perform cleaning in the vaccine columns (manually).
# vac9 is about after being vaccinated, hence not required.
df1 <- subset(df1, select = -c(vac3_other,vac12_booster_other, vac12_other, vac13, vac9,
                               vac10_1, vac10_2, vac10_3, vac10_4, vac10_5, vac10_99))

# This may be considered all "N/A" as the vaccine was not available at the start of the pandemic.
df1$vac3_sum <- "N/A"
df1$vac3_sum[df1$vac3_1 == "Yes"] <- "No"
df1$vac3_sum[df1$vac3_2 == "Yes"] <- "Yes"
df1$vac3_sum[df1$vac3_3 == "Yes"] <- "Yes"
df1$vac3_sum[df1$vac3_4 == "Yes"] <- "Yes"
df1$vac3_sum[df1$vac3_5 == "Yes"] <- "Yes"
df1$vac3_sum[df1$vac3_6 == "Yes"] <- "Yes"
df1$vac3_sum[df1$vac3_7 == "Yes"] <- "Yes"
df1$vac3_sum[df1$vac3_8 == "Yes"] <- "Yes"
df1$vac3_sum[df1$vac3_9 == "Yes"] <- "Yes"

df1 <- subset(df1, select = -c(vac3_1,vac3_2, vac3_3, vac3_4, vac3_5, vac3_6, vac3_7, vac3_8, vac3_9))
# Small notes: Intent to get vaccine and/booster.
df1$vac_1[df1$vac_1 == "1 - Strongly agree"] <- "1"
df1$vac_1[df1$vac_1 == "5 – Strongly disagree"] <- "5"
df1$vac_2[df1$vac_2 == "1 - Strongly agree"] <- "1"
df1$vac_2[df1$vac_2 == "5 – Strongly disagree"] <- "5"
df1$vac_3[df1$vac_3 == "1 - Strongly agree"] <- "1"
df1$vac_3[df1$vac_3 == "5 – Strongly disagree"] <- "5"
df1$vac4[df1$vac4 == "Not at all important"] <- "0"
df1$vac4[df1$vac4 == "A little important"] <- "0"
df1$vac4[df1$vac4 == "Moderately important"] <- "0"
df1$vac4[df1$vac4 == "Very important"] <- "1"
df1$vac5[df1$vac5 == "No"] <- "0"
df1$vac5[df1$vac5 == "Yes"] <- "1"
df1$vac5[df1$vac5 == "Not sure"] <- "N/A"
df1$vac6[df1$vac6 == "No"] <- "0"
df1$vac6[df1$vac6 == "Yes"] <- "1"
df1$vac6[df1$vac6 == "Not sure"] <- "N/A"
df1$vac_booster[df1$vac_booster == "1 - Strongly agree"] <- "1"
df1$vac_booster[df1$vac_booster == "5 – Strongly disagree"] <- "5"
df1$vac_boost_1[df1$vac_boost_1 == "Yes"] <- "1" # Technically wanted it cause they already have it.
df1$vac_boost_1[df1$vac_boost_1 == "No"] <- "0" # Technically wanted it cause they already have it.
df1$vac[df1$vac == "Yes, one dose"] <- "1"
df1$vac[df1$vac == "Yes, two doses"] <- "1"
df1$vac[df1$vac == "No, neither"] <- "0"
df1$childvac[df1$childvac == "1 - Strongly agree"] <- "1"
df1$childvac[df1$childvac == "5 – Strongly disagree"] <- "5"
df1$vac_boost_2[df1$vac_boost_2 == "1 - Strongly agree"] <- "1"
df1$vac_boost_2[df1$vac_boost_2 == "5 – Strongly disagree"] <- "5"
df1$vac_boost_beyond[df1$vac_boost_beyond == "1 - Strongly agree"] <- "1"
df1$vac_boost_beyond[df1$vac_boost_beyond == "5 – Strongly disagree"] <- "5"
df1$combi_vac[df1$combi_vac == "Yes, either together in one dose or separately in two doses"] <- "1"
df1$combi_vac[df1$combi_vac == "Yes, but only separately in two doses"] <- "1"
df1$combi_vac[df1$combi_vac == "No"] <- "0"
vac14_cols <- grep("^vac14_", names(df1), value = TRUE)
df1[vac14_cols][df1[vac14_cols] == "More likely to get vaccinated for Covid-19"] <- "1"
df1[vac14_cols][df1[vac14_cols] == "Neither more or less likely to get vaccinated for Covid-19"] <- "N/A"
df1[vac14_cols][df1[vac14_cols] == "Not sure"] <- "N/A"
df1[vac14_cols][df1[vac14_cols] == "Less likely to get vaccinated for Covid-19"] <- "0"

# Small notes: Health importance (1 not important --- 4 important)
# vac4

# Small notes: Worried about getting COVID-19
df1$vac2_1[df1$vac2_1 == "1 - Strongly agree"] <- "1"
df1$vac2_1[df1$vac2_1 == "5 – Strongly disagree"] <- "5"

# Small notes: worried about side effects of COVID-19 vaccination.
df1$vac2_2[df1$vac2_2 == "1 - Strongly agree"] <- "1"
df1$vac2_2[df1$vac2_2 == "5 – Strongly disagree"] <- "5"

# Small notes: trust in government health authorities for effective COVID-19 vaccine.
df1$vac2_3[df1$vac2_3 == "1 - Strongly agree"] <- "1"
df1$vac2_3[df1$vac2_3 == "5 – Strongly disagree"] <- "5"

# Small notes: trust in COVID-19 vaccine.
df1$vac2_4[df1$vac2_4 == "1 - Strongly agree"] <- "1"
df1$vac2_4[df1$vac2_4 == "5 – Strongly disagree"] <- "5"
df1$vac2_5[df1$vac2_5 == "1 - Strongly agree"] <- "1"
df1$vac2_5[df1$vac2_5 == "5 – Strongly disagree"] <- "5"
# Too many missing values not possible to use.
df1 <- subset(df1, select = -c(vac2_4,vac2_5))
#vac7
df1$r1_8[df1$r1_8 == "1 – Disagree"] <- "1"
df1$r1_8[df1$r1_8 == "7 - Agree"] <- "7"
df1$r1_9[df1$r1_9 == "1 – Disagree"] <- "1"
df1$r1_9[df1$r1_9 == "7 - Agree"] <- "7"
df1$vac2_7[df1$vac2_7 == "1 - Strongly agree"] <- "1"
df1$vac2_7[df1$vac2_7 == "5 – Strongly disagree"] <- "5"

# Small notes: regret missing COVID-19 vaccine.
df1$vac2_6[df1$vac2_6 == "1 - Strongly agree"] <- "1"
df1$vac2_6[df1$vac2_6 == "5 – Strongly disagree"] <- "5"

# Small notes: not available, cost too much, unable to go, too far (vaccination) inconvenient.
# vac3_2, vac3_3, vac3_4, vac3_5, ... vac3_other
df1$r1_10[df1$r1_10 == "1 – Disagree"] <- "1"
df1$r1_10[df1$r1_10 == "7 - Agree"] <- "7"

# Small notes: family /friends getting covid vaccine.
df1$vac8 <- as.integer(df1$vac8)

df1 <- df1 %>%
  mutate(vac8 = case_when(
    vac8 <= 5 ~ "Not many",
    vac8 > 5 & vac8 <= 20 ~ "A few",
    vac8 > 20 ~ "Lots"
  ))
df1$vac8[is.na(df1$vac8)] <- "Not sure"
df1$vac7[is.na(df1$vac7)] <- "Not sure"
# Small notes: vaccine publicity
#av1_1, av1_2, av1_3
df1$av2[df1$av2 == "Yes, I think more research needs to be done before I will consider receiving the vaccine"] <- "Yes"
df1$av2[df1$av2 == "No, I don't think more research needs to be done before I will consider receiving the vaccine"] <- "No"


# Small notes: reasons don't want to have the COVID vaccine/booster.
vac12_cols <- grep("^vac12_", names(df1), value = TRUE)
df1[vac12_cols][df1[vac12_cols] == "Yes"] <- "1"
df1[vac12_cols][df1[vac12_cols] == "No"] <- "0"

# Reverse such that all scales are similar. (1- strongly agree, 5 or 7 strongly disagree...)
cols_to_reverse <- c("r1_1","r1_2","r1_6","r1_7","r1_8","r1_9","r1_10")
df1 <- df1 %>% mutate(across(all_of(cols_to_reverse), as.integer))
df1[cols_to_reverse] <- 8 - df1[cols_to_reverse]
df1 <- df1 %>% mutate(across(all_of(cols_to_reverse), as.character))
#vac_cols <- grep("vac", names(df1), value = TRUE)
#df1 <- df1 %>%
#  mutate(across(all_of(vac_cols), as.numeric))

df1$av <- "Not sure"
df1$av[df1$av1_1 == "Yes"] <- "Yes"
df1$av[df1$av1_2 == "Yes"] <- "Yes"
df1$av[df1$av1_3 == "Yes"] <- "Yes"
df1$av[df1$av2 == "1"] <- "Yes"
df1$av[df1$av1_99 == "Yes"] <- "No"

df1 <- subset(df1, select = -c(av1_1, av1_2, av1_3, av2, av1_99))

# Looked through definitions of some of the variables in the https://github.com/YouGov-Data/covid-19-tracker data.
# Decided to use vaccine desirability as an alternative for vaccine usage.
# Depending on certain rows completion filter the dataframe (to not get rid of too much data).
df1 <- df1 %>%
  filter(
    rowSums(is.na(.)) == 0 |
      !is.na(vac_1) |
      !is.na(vac_2) |
      !is.na(vac_3) |
      !is.na(vac4) |
      !is.na(vac5) |
      !is.na(vac_booster) |
      !is.na(vac_boost_1) |
      !is.na(vac) |
      !is.na(childvac) |
      !is.na(vac_boost_2) |
      !is.na(vac_boost_beyond) |
      !is.na(combi_vac) |
      !is.na(vac14_1) |
      !is.na(vac14_2) |
      !is.na(vac14_3)
  )

###### Finish this part!!!
### These are assumptions! Required to talk about in report!
# Create a vaccine desire and usage binary value column depending on certain conditions met within certain observations found.

#df1 <- df1 %>%
#  mutate(
#    vaccine_desireusage = ifelse(
#      (ifelse(is.na(vac14_1), 0, vac14_1) == 1) |
#        (ifelse(is.na(vac14_2), 0, vac14_2) == 1) |
#        (ifelse(is.na(combi_vac), 0, combi_vac) == 1) |
#        (ifelse(is.na(vac), 0, vac) == 1) |
#        (ifelse(is.na(childvac), 0, childvac)  %in% c(1, 2)) |
#        (ifelse(is.na(vac_1), 0, vac_1) %in% c(1, 2)) |
#        (ifelse(is.na(vac_2), 0, vac_2) %in% c(1, 2)) |
#        (ifelse(is.na(vac_3), 0, vac_3) %in% c(1, 2)) |
#        (ifelse(is.na(vac4), 0, vac4) == 1) |
#        (ifelse(is.na(vac5), 0, vac5) == 1) |
#        (ifelse(is.na(vac6), 0, vac6) == 1) |
#        (ifelse(is.na(vac14_3), 0, vac14_3) == 1) |
#        (ifelse(is.na(vac_boost_1), 0, vac_boost_1) == 1) |
#        (ifelse(is.na(vac_boost_2), 0, vac_boost_2) %in% c(1, 2)) |
#        (ifelse(is.na(vac_booster), 0, vac_booster) %in% c(1, 2)),
#      1, 0
#    )
#  )


df1 <- df1 %>%
  mutate(
    vaccine_desire = ifelse(
      (ifelse(is.na(vac12_2), 0, vac12_2) == 1) |
        (ifelse(is.na(vac12_3), 0, vac12_3) == 1) |
        (ifelse(is.na(vac12_4), 0, vac12_4) == 1) |
        (ifelse(is.na(vac12_5), 0, vac12_5) == 1) |
        (ifelse(is.na(vac12_6), 0, vac12_6) == 1) |
        (ifelse(is.na(vac12_7), 0, vac12_7) == 1) |
        (ifelse(is.na(vac12_8), 0, vac12_8) == 1) |
        (ifelse(is.na(vac12_9), 0, vac12_9) == 1) |
        (ifelse(is.na(vac12_10), 0, vac12_10) == 1) |
        (ifelse(is.na(vac12_11), 0, vac12_11) == 1) |
        (ifelse(is.na(vac12_96), 0, vac12_96) == 1) |
        (ifelse(is.na(av), 0, av) == "Yes") |
        (ifelse(is.na(vac12_booster_2), 0, vac12_booster_2) == 1) |
        (ifelse(is.na(vac12_booster_3), 0, vac12_booster_3) == 1) |
        (ifelse(is.na(vac12_booster_4), 0, vac12_booster_4) == 1) |
        (ifelse(is.na(vac12_booster_5), 0, vac12_booster_5) == 1) |
        (ifelse(is.na(vac12_booster_6), 0, vac12_booster_6) == 1) |
        (ifelse(is.na(vac12_booster_7), 0, vac12_booster_7) == 1) |
        (ifelse(is.na(vac12_booster_9), 0, vac12_booster_9) == 1) |
        (ifelse(is.na(r1_10), 0, r1_10) %in% c(1, 2)),
      0,
      ifelse(
        (ifelse(is.na(combi_vac), 0, combi_vac) == 1) |
          (ifelse(is.na(vac), 0, vac) == 1) |
          (ifelse(is.na(childvac), 0, childvac) %in% c(1, 2)) |
          (ifelse(is.na(vac_1), 0, vac_1) %in% c(1, 2)) |
          (ifelse(is.na(vac_2), 0, vac_2) %in% c(1, 2)) |
          (ifelse(is.na(vac_3), 0, vac_3) %in% c(1, 2)) |
          (ifelse(is.na(vac4), 0, vac4) == 1) |
          (ifelse(is.na(vac5), 0, vac5) == 1) |
          (ifelse(is.na(vac6), 0, vac6) == 1) |
          (ifelse(is.na(vac_boost_1), 0, vac_boost_1) == 1) |
          (ifelse(is.na(vac_boost_2), 0, vac_boost_2) %in% c(1, 2)) |
          (ifelse(is.na(vac2_6), 0, vac2_6) %in% c(1, 2)) |
          (ifelse(is.na(vac2_7), 0, vac2_7) %in% c(1, 2)) |
          (ifelse(is.na(vac_booster), 0, vac_booster) %in% c(1, 2)),
        1,
        0
      )
    )
  )

# Cleaning similar to the face mask predictors reproduced work.
df1 <- df1 %>%
  mutate(
    start_date = min(endtime, na.rm = TRUE),
    week_number = as.numeric(difftime(endtime, start_date, units = "days")) %/% 14 + 1
  )

# Remove these columns as vaccine desirability and vaccine usage columns are already calculated.
df1 <- subset(df1, select = -c(vac14_1,vac14_2, combi_vac,vac, childvac,vac_1, r1_10, vac2_6, vac2_7,
                               vac12_booster_1,vac12_booster_2,vac12_booster_3, vac12_booster_4,vac12_booster_5,
                               vac12_booster_6,vac12_booster_7,vac12_booster_8,vac12_booster_9,vac12_booster_10,vac12_booster_96,vac_boost_beyond,
                               vac_2, vac_3, vac4, vac5,vac6, vac14_3,vac_boost_1,vac_boost_2,vac_booster, vac12_12, vac10_8, start_date))

df1$vac11[df1$vac11 == "8"] <- "Don't Know"
df1$vac11[is.na(df1$vac11)] <- "Don't Know"
# Make vaccine desire a factor variable.
df1$vaccine_desire <- factor(df1$vaccine_desire, ordered = TRUE)
#df1$vaccine_desire <- factor(df1$vaccine_desireusage, ordered = TRUE)

# Summarise columns to address missingness.
# Summary of vaccine mandatory
df1$vac_man_sum <- "N/A"
df1$vac_man_sum[df1$vac_man_1 == "Yes"] <- "Yes"
df1$vac_man_sum[df1$vac_man_2 == "Yes"] <- "Yes"
df1$vac_man_sum[df1$vac_man_3 == "Yes"] <- "Yes"
df1$vac_man_sum[df1$vac_man_4 == "Yes"] <- "Yes"
df1$vac_man_sum[df1$vac_man_5 == "Yes"] <- "Yes"
df1$vac_man_sum[df1$vac_man_6 == "Yes"] <- "Yes"
df1$vac_man_sum[df1$vac_man_7 == "Yes"] <- "Yes"
df1$vac_man_sum[df1$vac_man_96 == "Yes"] <- "Yes"
df1$vac_man_sum[df1$vac_man_99 == "Yes"] <- "No"

df1 <- df1 %>% mutate(across(c(r1_6, r1_7, r1_8, r1_9), as.integer))
df1$r1_6[is.na(df1$r1_6)] <- median(df1$r1_6, na.rm = TRUE)
df1$r1_7[is.na(df1$r1_7)] <- median(df1$r1_7, na.rm = TRUE)
df1$r1_8[is.na(df1$r1_8)] <- median(df1$r1_8, na.rm = TRUE)
df1$r1_9[is.na(df1$r1_9)] <- median(df1$r1_9, na.rm = TRUE)
df1 <- df1 %>% mutate(across(c(r1_6, r1_7, r1_8, r1_9), as.character))

df1 <- subset(df1, select = -c(vac_man_1, vac_man_2, vac_man_3, vac_man_4, vac_man_5, vac_man_6, vac_man_7, vac_man_96, vac_man_99, av,
                               vac12_1, vac12_2, vac12_3, vac12_4, vac12_5, vac12_6, vac12_7, vac12_8, vac12_9, vac12_10, vac12_11, vac12_13, vac12_96))
df1 <- subset(df1, select = -c(r1_3, r1_4, r1_5))

df_final <- dummy_cols(df1, select_columns = c('i9_health','i11_health', 'gender','region', 'employment_status','WCRex2','household_children',
                                               'WCRex1', 'PHQ4_1','PHQ4_2', 'PHQ4_3', 'PHQ4_4','vac3_sum','vac7','vac8','vac11',
                                               'vac3_sum','vac_man_sum', 'd1_comorbidities', 'protective_behaviour_binary'), remove_first_dummy = TRUE, remove_selected_columns = TRUE)

### EDA ###
# Create a histogram of vaccine desire in Australia.
# Use viridis package for colour blind friendly graphs.
p1 <- ggplot(df1, aes(x = vaccine_desire, fill = factor(vaccine_desire))) +
  geom_bar(position = "dodge") +
  scale_x_discrete(labels = c("0" = "No", "1" = "Yes")) +
  scale_fill_viridis_d(option = "cividis",    
                       name = "Vaccine Desire",
                       labels = c("0" = "No", "1" = "Yes")) +
  labs(x = "Vaccine Desire", y = "Count", fill = "Vaccine Desire", title = "Frequency of Vaccine Desire in the United Kingdom") +
  theme(
    plot.title = element_text(size = 34, face = "bold"),
    axis.title = element_text(size = 24), 
    axis.text = element_text(size = 22)
  ) +
  theme_minimal()
#Saves this plot in the images folder
ggsave("images/VaccineDes_Freq_UK.pdf", 
       plot = p1,
       width = 170,
       height = 113,
       units = "mm",
       dpi = 300
)

# Small table to know proportions of vaccine desire.
df1 %>%
  count(vaccine_desire) %>%
  mutate(prop = n / sum(n))

# Histogram based on gender vaccine desire.
ggplot(df1, aes(x = gender, fill = vaccine_desire)) +
  geom_bar(position = "fill") +
  theme_minimal()

# Histogram based on week number vaccine desire. 
p2 <- ggplot(df1, aes(x = week_number, fill = factor(vaccine_desire))) +
  geom_bar(position = position_dodge(width = 0.6),
           width = 0.6) + 
  scale_fill_viridis_d(option = "cividis",    
                       name = "Vaccine Desire",
                       labels = c("0" = "No", "1" = "Yes"))+
  labs(x = "Week Number", y = "Count", fill = "Vaccine Desire", title = "Vaccine Desirability in the United Kingdom During COVID-19") +
  theme(
    plot.title = element_text(size = 50, face = "bold"),
    axis.title = element_text(size = 24), 
    axis.text = element_text(size = 22)
  ) +
  theme_minimal()
#Saves this plot in the images folder
ggsave("images/VacDes_UK.pdf", 
       plot = p2,
       width = 240,
       height = 145,
       units = "mm",
       dpi = 300
)

# Save the dateframe.
write_csv(df_final, "./data/vac_des_uk_2.csv")

# Training and testing split. (seed was already set at the top of the code.)
data_split <- initial_split(df_final, prop = 0.70, strata = vaccine_desire)
train <- training(data_split)
test  <- testing(data_split)

write_csv(train, "./data/vac_des_uk_2_train.csv")
write_csv(test, "./data/vac_des_uk_2_test.csv")

ggplot(df1, aes(x = employment_status, fill = vaccine_desire)) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  labs(
    title = "Proportion of Vaccine Desire by Employment Status in the United Kingdom",
    x = "Employment Status",
    y = "Percentage",
    fill = "Vaccine Desire"
  ) +
  theme_minimal()

ggplot(df1, aes(x = age, fill = vaccine_desire)) +
  geom_density(alpha = 0.4) +
  labs(
    title = "Age Distribution Density by Vaccine Desire Status in the United Kingdom",
    x = "Age of Respondent",
    y = "Density",
    fill = "Vaccine Desire"
  ) +
  theme_minimal()

# To help make this violin plot Google AI was used (most likely will not be used in the report though).
ggplot(df1, aes(x = vaccine_desire, y = age, fill = vaccine_desire)) +
  geom_violin(alpha = 0.5, trim = FALSE) +
  geom_boxplot(width = 0.15, fill = "white", outlier.colour = "black") +
  labs(
    title = "Age Distribution by Vaccine Desire in the United Kingdom",
    x = "Vaccine Desire Status",
    y = "Age"
  ) +
  scale_x_discrete(labels = c("0" = "0 (No)", "1" = "1 (Yes)")) +
  theme_minimal() +
  theme(legend.position = "none")


# To show a correlation plot
df <- df_final %>%
  mutate(across(3:109, as.numeric))

cor_matrix <- cor(df[3:109], use = "complete.obs")

# Get the dependent variable
target_cor <- cor_matrix[, "vaccine_desire"]

# Get top 15 features for the correlation against vaccine desire
top_features <- names(sort(abs(target_cor), decreasing = TRUE))[1:15]

# Filter the orginal matrix such that only the top feature are used.
filtered_cor <- cor_matrix[top_features, top_features]

name_map <- c(
  "r1_1" = "Perceived COVID-19 Severity",
  "WCRex2_No confidence at all" = "No Confidence in NHS COVID-19 Response",
  "age" = "Age",
  "i12_health_3" = "Used Hand Sanitiser",
  "i12_health_22" = "Worn Face Mask In Supermarket",
  "i12_health_1" = "Worn Face Mask Outside",
  "vac11_Don't Know" = "Don't Know Which Vaccine To Trust",
  "week_number" = "Week Number",
  "vac8_Not sure" = "Unsure If Friends/Family Will Vaccinate",
  "i11_health_Very willing" = "Very Willing To Self-Isolate",
  "vaccine_desire" = "Vaccine Desire",
  "vac2_2" = "Vaccine Health Side Effects",
  "vac7_Very much" = "Very Much Trust in Vaccine",
  "vac11_Pfizer" = "Trust in Pfizer Vaccine",
  "vac11_None of the above" = "Don't Trust Any Vaccines",
  "vac2_3" = "Trust in Government Vaccine Efficacy",
  "vac7_Not at all" = "Not At All Trust in Vaccine",
  "r1_8" = "Belief Vaccine Will Protect Me", 
  "r1_9" = "Belief Vaccine Will Protect Others"
)
rownames(filtered_cor) <- name_map[rownames(filtered_cor)]
colnames(filtered_cor) <- name_map[colnames(filtered_cor)]

# Plot the correlation plot (used Google AI, to help make this graph readable).
# As this does not use ggplot, manual saving is required with the name 'Corrplot_VacDes_UK.pdf'
par(cex.main = 0.9)

corrplot(filtered_cor, 
         method = "color", 
         type = "upper",
         order = "hclust",         
         addCoef.col = "black", 
         number.cex = 0.5,
         tl.col = "black", 
         tl.srt = 45,
         tl.cex = 0.6,
         diag = FALSE,
         title = "The 15 Highest Ranked Features Correlated with Vaccine Desire in the United Kingdom",
         mar = c(0, 0, 2, 0)
)

# Boxplot through medians of ages based on regions.
# This graph tells us that with age depending on the region, 
#they are more likely to want the vaccine
p3 <- df1 %>%
  mutate(region = fct_reorder(region, age, .fun = median)) %>%
  ggplot(aes(x = age, y = region, fill = vaccine_desire)) +
  geom_boxplot(outlier.shape = NA, alpha = 0.8) + 
  scale_fill_viridis_d(option = "cividis",    
                       name = "Vaccine Desire",
                       labels = c("0" = "No", "1" = "Yes")) +
  labs(title = "Distribution of Ages Across Regions and Vaccine Desire in the United Kingdom",
       x = "Age", y = "Region", fill = "Vaccine Desire") +
  theme_minimal()
# Saves this plot in the images folder
ggsave("images/AgesRegionsVacDes_UK.pdf", 
       plot = p3,
       width = 220,
       height = 145,
       units = "mm",
       dpi = 300
)


# Conditional Density Plot
ggplot(df1, aes(x = protective_behaviour_scale, fill = vaccine_desire)) +
  geom_density(position = "fill") +
  labs(title = "Conditional Probability of Vaccine Desire by Protective Behaviour Scale in the United Kingdom",x = "Protective Behaviour Scale", y = "Conditional Probability", fill = "Vaccine Desire") +
  theme_minimal()

# Make a table
table(df1$protective_behaviour_scale)
