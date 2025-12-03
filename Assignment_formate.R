# Load necessary libraries
library(dplyr)
library(knitr)  
library(kableExtra) 
library(ggplot2)

# Clear environment
rm(list = ls())

# Set working directory
setwd("H:/2.MSc Buet/Annesha Mam/OneDrive_1_11-27-2025/Data_codebook_for_assignment")

# Load CSV files
hh   <- read.csv("hh_ga.csv", header = TRUE)
per  <- read.csv("per_ga.csv", header = TRUE)
veh  <- read.csv("veh_ga.csv", header = TRUE)
trip <- read.csv("trip_ga.csv", header = TRUE)

# Functions for summaries
continuous_summary <- function(x) {
  data.frame(
    Mean   = mean(x, na.rm = TRUE),
    Median = median(x, na.rm = TRUE),
    SD     = sd(x, na.rm = TRUE),
    Min    = min(x, na.rm = TRUE),
    Max    = max(x, na.rm = TRUE)
  )
}

categorical_summary <- function(x) {
  tbl <- table(x)
  pct <- prop.table(tbl) * 100
  data.frame(
    Category   = names(tbl),
    Count      = as.vector(tbl),
    Percentage = round(as.vector(pct), 2)
  )
}

# -----------------------------
# Household Data Summary
# -----------------------------
cat("===== Household Data Summary =====\n\n")

hh_hhsizesum <- continuous_summary(hh$HHSIZE)
kable(hh_hhsizesum, caption = "Household Size Summary") %>% kable_styling(full_width = F)

hh_vehcntsum <- continuous_summary(hh$HHVEHCNT)
kable(hh_vehcntsum, caption = "Household Vehicle Count Summary") %>% kable_styling(full_width = F)

hh_income <- categorical_summary(hh$HHFAMINC)
kable(hh_income, caption = "Household Income Category Summary") %>% kable_styling(full_width = F)

# -----------------------------
# Person Data Summary
# -----------------------------
cat("\n===== Person Data Summary =====\n\n")

per_agesum <- continuous_summary(per$R_AGE)
kable(per_agesum, caption = "Person Age Summary") %>% kable_styling(full_width = F)

per_driver <- categorical_summary(per$DRIVER)
kable(per_driver, caption = "Driver Status Summary") %>% kable_styling(full_width = F)

per_educ <- categorical_summary(per$EDUC)
kable(per_educ, caption = "Education Level Summary") %>% kable_styling(full_width = F)

# -----------------------------
# Vehicle Data Summary
# -----------------------------
cat("\n===== Vehicle Data Summary =====\n\n")

veh_annmiles <- continuous_summary(veh$ANNMILES)
kable(veh_annmiles, caption = "Vehicle Annual Miles Summary") %>% kable_styling(full_width = F)

veh_bestmile <- continuous_summary(veh$BESTMILE)
kable(veh_bestmile, caption = "Vehicle Best Miles Summary") %>% kable_styling(full_width = F)

veh_fuel <- categorical_summary(veh$FUELTYPE)
kable(veh_fuel, caption = "Vehicle Fuel Type Summary") %>% kable_styling(full_width = F)

# -----------------------------
# Trip Data Summary
# -----------------------------
cat("\n===== Trip Data Summary =====\n\n")

trip_miles <- continuous_summary(trip$TRPMILES)
kable(trip_miles, caption = "Trip Miles Summary") %>% kable_styling(full_width = F)

trip_trans <- categorical_summary(trip$TRPTRANS)
kable(trip_trans, caption = "Trip Transport Mode Summary") %>% kable_styling(full_width = F)

trip_purp <- categorical_summary(trip$TRIPPURP)
kable(trip_purp, caption = "Trip Purpose Summary") %>% kable_styling(full_width = F)

# Check correlation with numeric variables
cor(hh$CNTTDHH, hh$HHSIZE, use = "complete.obs")
cor(hh$CNTTDHH, hh$HHVEHCNT, use = "complete.obs")

# CNTTDHH vs Household Size
ggplot(hh, aes(x = HHSIZE, y = CNTTDHH)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm", se = FALSE, color = "blue") +
  labs(title = "Daily Household Trips vs Household Size",
       x = "Household Size",
       y = "Daily Trips (CNTTDHH)")

# CNTTDHH vs Household Vehicle Count
ggplot(hh, aes(x = HHVEHCNT, y = CNTTDHH)) +
  geom_jitter(alpha = 0.6, width = 0.2, height = 0) +
  geom_smooth(method = "lm", se = FALSE, color = "red") +
  labs(title = "Daily Household Trips vs Household Vehicle Count",
       x = "Number of Vehicles",
       y = "Daily Trips (CNTTDHH)")

ggplot(hh, aes(x = as.factor(HHFAMINC), y = CNTTDHH)) +
  geom_boxplot(fill = "lightgreen") +
  labs(title = "Daily Household Trips by Household Income Category",
       x = "Household Income Category",
       y = "Daily Trips (CNTTDHH)")


