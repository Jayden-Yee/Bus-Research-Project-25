library(arrow)
library(dplyr)
library(ggplot2)
library(GGally)
library(naniar)
library(randomForest)

bus_data <- read_csv_arrow("data/bus_data_V2.csv")

# Data cleaning and wrangling ----------------------------------------------
source("data_cleaning.R")
bus_data_clean <- clean_data(bus_data)
bus_data_clean |>
  select(previous_bus, semester) |>
  group_by(semester) |>
  miss_var_summary()

# Initial data profiling ------------------------------------------------
source("Initial data profiling.R")
source("quant_profiling/app.R")
profile_report(bus_data_clean, type = "All")
shiny_dist_quant(bus_data_clean)

# Exploratory Data Analysis ---------------------------------------------
# Check relationship of delay_minutes to each variable 
ggduo(
  bus_data_clean,
  columnsX = c("semester", "weather", "trainee_driver"),
  columnsY = "delay_minutes",
)
ggduo(
  bus_data_clean,
  columnsX = c("previous_bus", "num_people", "day_of_week"),
  columnsY = "delay_minutes",
)

# Look at full distribution of delay minutes
bus_data_clean |>
  ggplot(aes(x = delay_minutes)) +
  geom_bar() +
  labs(x = "Delay relative to scheduled time (minutes)", y = "Count") +
  scale_x_continuous(breaks = seq(-2, 8, by = 2)) +
  geom_vline(xintercept = 0, colour = "blue") +
  ggtitle("Blue line is 0")


# Modify all observations about rain to the broad "raining" category
bus_raining_combined <- bus_data_clean |>
  mutate(weather = recode(weather,
                          "light rain" = "raining",
                          "medium rain" = "raining"))
bus_raining_combined |>
  ggplot(aes(x = weather, y = delay_minutes)) +
  geom_boxplot()

# Check if there is an interactive effect between weather and previous_bus on delay
bus_raining_combined |>
  ggplot(aes(x = previous_bus, y = delay_minutes, fill = weather)) +
  geom_boxplot()

semester_means <- bus_data_clean |>
  group_by(semester) |>
  summarise(mean_delay = mean(delay_minutes, na.rm = TRUE))

# Compare distributions of delay across the semesters
bus_data_clean |>
  ggplot(aes(x = delay_minutes)) +
  geom_bar() +
  geom_vline(data = semester_means, 
             aes(xintercept = mean_delay),
             colour = "red",
             linewidth = 0.8) +
  geom_vline(xintercept = 0,
             colour = "blue",
             linewidth = 0.8) +
  facet_wrap(~ semester, ncol = 1) +
  scale_x_continuous(breaks = seq(-3, 8, 2)) +
  labs(title = "Red line is the mean delay. Blue line is 0.")

# Compare distribution of weather between semesters for potential confounding
bus_raining_combined |>
  ggplot(aes(x = semester, fill = weather)) +
  geom_bar(position = "fill") +
  labs(y = "Proportion")

# Explore relationship between the arrival delay and other variables across semesters
ggduo(
  bus_raining_combined,
  columnsX = c("weather", "trainee_driver", "previous_bus"),
  columnsY = "delay_minutes",
  mapping = aes(colour = semester),
  legend = c(1, 3)
)

# Check counts of each category of variables of interest across semesters
bus_raining_combined |>
  count(previous_bus, semester)

bus_raining_combined |>
  count(weather, semester)

# Statistical Modelling (Hypothesis testing) --------------------------------

# For all tests, I will be using a significance level of 0.05

# 1.
# Test whether arrival delay is significantly associated with weather

# H0: The distribution of arrival delay is the same on clear days and rainy days
# HA: The distribution of arrival delay differs between clear days and rainy days

# Assumptions: 
# 1. Assume arrival delay observations are independent of one another
# 2. Arrival delay satisfies the "ordinal" condition

wilcox.test(delay_minutes ~ weather, data = bus_raining_combined)

# As the p-value is greater than 0.05, we fail to reject the null hypothesis. Therefore,
# arrival delays do not significantly differ between clear and rainy days

# Test whether arrival delay is significantly associated with weather controlled for semester
wilcox.test(delay_minutes ~ weather, data = filter(bus_raining_combined, semester == "first"), exact = FALSE)
wilcox.test(delay_minutes ~ weather, data = filter(bus_raining_combined, semester == "second"), exact = FALSE)

# As the p-value is greater than 0.05 in both tests, we fail to reject the null hypothesis in each test. Therefore,
# arrival delays do not significantly differ between clear and rainy days in either semester.

# 2.
# Test whether arrival delay is significantly associated with trainee drivers

# H0: The distribution of arrival delay is the same between trainee drivers and non-trainee drivers
# HA: The distribution of arrival delay differs between trainee drivers and non-trainee drivers

# Assumptions: 
# 1. Assume arrival delay observations are independent of one another
# 2. Arrival delay satisfies the "ordinal" condition
wilcox.test(delay_minutes ~ trainee_driver, data = bus_data_clean)
mean(filter(bus_data_clean, trainee_driver == "no")$delay_minutes)
mean(filter(bus_data_clean, trainee_driver == "yes")$delay_minutes)

# As the p-value is less than 0.05, we reject the null hypothesis. Therefore,
# arrival delays significantly differ between trainee drivers and non-trainee drivers.
# In context of the boxplot, we can conclude that arrival delays tend to be significantly 
# larger for trainee drivers (~3.5 min later on average) than for non-trainee drivers.

# However, since we ran 6 primary hypothesis tests, we must perform multiple
# testing correction to control for the inflated false-positive rate

p.adjust(0.004028, method = "bonferroni", n = 6)

# Using the strictest multiple testing correction method in Bonferroni, the
# adjusted p-value still sits below the 0.05 significance threshold so this significance still holds.

# 3. 
# Test whether arrival delay is significantly associated with the timeliness of the bus prior 

# H0: The distribution of arrival delay is the same across all groups of timeliness of the bus prior
# HA: The distribution of arrival delay is different for at least one group of timeliness of the bus prior
# from the others

# Assumptions:
# 1. Assume arrival delay observations are independent of one another
# 2. Arrival delay satisfies the "ordinal" condition
kruskal.test(delay_minutes ~ previous_bus, data = bus_data_clean)

# As the p-value is greater than 0.05, we fail to reject the null hypothesis. Therefore,
# arrival delays do not significantly differ based on any of the groups of timeliness of the bus prior.

# 4.
# Test whether arrival delay is significantly associated with the number of people on the bus at the time of arrival

# H0: There is no monotonic association between arrival delay and number of people on the bus at the time of arrival
# HA: There is a monotonic association between arrival delay and number of people on the bus at the time of arrival

# Assumptions:
# 1. Assume arrival delay observations are independent of one another
# 2. Both arrival delay and number of people on the bus at arrival satisfy the "ordinal" condition
# 3. The monotonicity assumption does not hold, as the relationship is mostly flat

# Although the monotonicity assumption does not hold, using the p-value to test for 
# monotonic association is still valid.

cor.test(bus_data_clean$num_people, bus_data_clean$delay_minutes, method = "spearman", exact = FALSE)
# As the p-value is greater than 0.05, we fail to reject the null hypothesis. Therefore,
# there is no significant monotonic association between arrival delay and number of people 
# on the bus at the time of arrival.

# 5.
# Test whether arrival delay is significantly associated with whether the bus trip was on Monday, Wednesday, or Thursday

# H0: The distribution of arrival delay is the same between trips on Monday, Wednesday, and Thursday
# HA: The distribution of arrival delay is different between trips on at least one of Monday, Wednesday, and Thursday
# from the others

# Assumptions:
# 1. Assume arrival delay observations are independent of one another
# 2. Arrival delay satisfies the "ordinal" condition

bus_DoW_filtered <- bus_data_clean |>
  filter(!(day_of_week %in% c("Tuesday", "Friday")))
kruskal.test(delay_minutes ~ day_of_week, data = bus_DoW_filtered)

# As the p-value is greater than 0.05, we fail to reject the null hypothesis. Therefore,
# arrival delays do not significantly differ between trips on Monday, Wednesday, and Thursday.

# 6. 
# Test whether arrival delay is significantly associated with the semester

# H0: The distribution of arrival delay is the same in the first and second semesters
# HA: The distribution of arrival delay differs between the first and second semesters

# 1. Assume arrival delay observations are independent of one another
# 2. Arrival delay satisfies the "ordinal" condition

wilcox.test(delay_minutes ~ semester, data = bus_data_clean, exact = FALSE)
mean(filter(bus_data_clean, semester == "first")$delay_minutes)
mean(filter(bus_data_clean, semester == "second")$delay_minutes)
# As the p-value is less than 0.05, we reject the null hypothesis. Therefore,
# arrival delays differ significantly between the first and second semester.
# In context of the bar plots of arrival delay between semesters, trips in the second
# semester tend to arrive earlier (~1.5 min earlier on average) than trips in the first semester.

# Test whether this significance changes when controlled for trainee drivers
wilcox.test(delay_minutes ~ semester, data = filter(bus_data_clean, trainee_driver == "no"), exact = FALSE)

# Even after controlling for trainee drivers, the significance holds.

# However, since we ran 6 primary hypothesis tests, we must perform multiple
# testing correction to control for the inflated false-positive rate

p.adjust(0.0001933, method = "bonferroni", n = 6)

# Using the strictest multiple testing correction method in Bonferroni, the
# adjusted p-value still sits well below the 0.05 significance threshold so this significance still holds.

# Random forest model for verification of importance of variables in predicting arrival delay

# Remove the variables num_people and day_of_week as those are not NA only for second semester
bus_data_small <- bus_raining_combined |>
  select(-arrival_time, -num_people, -day_of_week) |>
  na.omit()

set.seed(9)
rf_model <- randomForest(
  delay_minutes ~ ., 
  data = bus_data_small, 
  ntree = 1000,
  mtry = 2,
  importance = TRUE
)

varImpPlot(rf_model, type = 1, main = "Variable Importance for Arrival Delay")
importance(rf_model, type = 1)

# Statistical Modelling (Prediction) --------------------------------------
# Determine the 95% prediction interval for all future observations of arrival delay
quantile(bus_data_clean$delay_minutes, probs = c(0.025, 0.975))

# For both semesters, the 95% prediction interval for arrival delay is [-3, 4.2] mins.
# In other words, we expect that 95% of future bus trips at this time and location are arriving 
# 3 mins early to 4.2 mins late (between 6:09 and 6:16). 

# However, the adjusted second semester schedule for the bus prior may be a better indicator
# of what future bus arrival times we may see to match the current schedule. 

quantile(filter(bus_data_clean, semester == "second")$delay_minutes, probs = c(0.025, 0.975))
# For only the second semester, the 95% prediction interval for arrival delay is [-3, 0.125] mins. 
# In other words, we expect that 95% of future bus trips at this time and location are arriving 
# 3 mins early to 0.125 mins late (between 6:09 and 6:12)