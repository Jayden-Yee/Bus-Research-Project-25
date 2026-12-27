library(dplyr)
library(stringr)
library(hms)
library(arrow)

clean_data <- function(df) {
  # Trims off whitespace in start and end of values and converts "NA" strings to NA
  clean_col <- function(col) {
    col <- str_trim(col, side = "both")
    col <- if_else(col == "NA",
                   NA,
                   col)
    return(col)
  }
  
  bus_data_clean <- df |>
    mutate(across(everything(), ~clean_col(.x)))
  
  # Removed because only 1 trip was cancelled and is not important for my analysis
  bus_data_clean <- bus_data_clean |>
    filter(time != "canceled")
  
  # Convert columns to their correct type
  bus_data_clean$bus_num_people <- as.integer(bus_data_clean$bus_num_people)
  bus_data_clean$time <- parse_hm(bus_data_clean$time)
  bus_data_clean$day_of_week <- factor(bus_data_clean$day_of_week,
                                       levels = c("Monday", "Tuesday", "Wednesday", "Thursday", "Friday"))
  
  # Add two essential columns for analysis and rename to Canadian "cancelled"
  bus_data_clean <- bus_data_clean |>
    mutate(semester = factor(if_else(is.na(day_of_week),
                                     "first",
                                     "second"),
                             levels = c("first", "second")),
           delay_minutes = as.numeric(time - as_hms("6:12:00")) / 60,
           previous_bus = factor(if_else(previous_bus == "canceled",
                                         "cancelled",
                                         previous_bus),
                                 levels = c("early", "on time", "late", "cancelled"))) |>
    relocate(delay_minutes, .after = time)
  
  # Rename 2 columns to be more clear and concise
  bus_data_clean <- bus_data_clean |>
    rename("arrival_time" = "time",
           "num_people" = "bus_num_people")
  
  # lapply(bus_data_clean, unique)
  write_csv_arrow(bus_data_clean, "data/bus_data_clean.csv")
  return(bus_data_clean)
}