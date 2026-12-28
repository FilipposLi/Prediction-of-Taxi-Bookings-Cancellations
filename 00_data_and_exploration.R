library(tidyverse)
library(car)
library(lubridate)
library(ggplot2)
library(splines)
library(pROC)
library(PRROC)
library(dplyr)
library(ggplot2)


data <- read.csv("advanced.csv")
# to see: utils::View(data)
str(data)
summary(data)

# Prepare variables
data <- data %>%
  mutate(
    zone = as.factor(zone),
    vehicle = as.factor(vehicle),
    rain = as.factor(rain),
    hour = hour(booked_at),
    booked_at = ymd_hms(booked_at),
    weekday = wday(booked_at, label = TRUE)
  )

#####     EXPLORE PATERNS TO BETTER UNDRSTAND DATASET     #####
data %>%
  group_by(rain) %>%
  summarise(
    bookings = n(),
    cancellations = sum(cancelled),
    cancellation_rate = mean(cancelled) * 100
  )
data %>%
  group_by(vehicle) %>%
  summarise(
    bookings = n(),
    cancellations = sum(cancelled),
    cancellation_rate = mean(cancelled) * 100
  )
data %>%
  group_by(zone) %>%
  summarise(
    bookings = n(),
    cancellations = sum(cancelled),
    cancellation_rate = mean(cancelled) * 100
  )
data %>%
  group_by(cancelled) %>%
  summarise(
    avg_pickup_eta = mean(pickup_eta_min),
    avg_trip_km = mean(trip_km),
    avg_prior_cancellations = mean(prior_cancellations),
    avg_surge = mean(surge)
  )

# Split datasets
train_data <- data %>%
  filter(split == "train")
