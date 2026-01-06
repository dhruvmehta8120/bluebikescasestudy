# Load libraries
library(dplyr)
library(tidyverse)
library(readr)
library(lubridate)
library(cluster)
library(factoextra)
library(fastDummies)

# Set working directory and load data
setwd("C:/Users/Sarra/Documents/A Sarra Personal/spring 2025/data analytics")
bluebike_data_cleaned <- read.csv("group_project/bluebike_data_cleaned.csv")

# Step 1: Parse datetime and filter bad values
bluebike_data_cleaned <- bluebike_data_cleaned %>%
  mutate(
    starttime = ymd_hms(starttime),
    stoptime = ymd_hms(stoptime)
  ) %>%
  filter(!is.na(starttime), !is.na(stoptime))

# Step 2: Clean and engineer features
cleaned_data <- bluebike_data_cleaned %>%
  filter(!is.na(gender), gender != 0) %>%
  filter(tripduration >= 60, tripduration <= 10800) %>%
  filter(birthyear >= 1939, birthyear <= 2004) %>%
  mutate(
    hour_of_day_trip_start = hour(starttime),
    route = paste(startstationname, endstationname, sep = "_to_"),
    route_id = as.integer(as.factor(route)),
    day_of_week = wday(starttime, label = TRUE, week_start = 1),
    day_type = if_else(day_of_week %in% c("Sat", "Sun"), "Weekend", "Weekday"),
    day_type = as.factor(day_type),
    month = factor(month(starttime, label = TRUE, abbr = TRUE), levels = month.abb),
    time_category = case_when(
      hour_of_day_trip_start >= 5 & hour_of_day_trip_start <= 9 ~ "Morning",
      hour_of_day_trip_start >= 10 & hour_of_day_trip_start <= 15 ~ "Midday",
      hour_of_day_trip_start >= 16 & hour_of_day_trip_start <= 19 ~ "Evening",
      hour_of_day_trip_start <= 4 | hour_of_day_trip_start >= 20 ~ "Night",
      TRUE ~ "Other"
    )
  ) %>%
  drop_na(usertype_binary, birthyear, hour_of_day_trip_start, day_type, route, month, starttime, stoptime)

# Step 3: Prepare clustering dataset
current_year <- 2025
clustering_data <- cleaned_data %>%
  mutate(
    age = current_year - birthyear,
    gender = as.numeric(gender),
    usertype_binary = as.numeric(usertype_binary)
  ) %>%
  select(tripduration, usertype_binary, gender, age, hour_of_day_trip_start, day_type, route, route_id, month)

# Step 4: One-hot encode categorical variable
dummy_encoded_data <- dummy_cols(clustering_data, select_columns = "day_type", remove_first_dummy = TRUE, remove_selected_columns = TRUE)

# Step 5: Sample and scale
set.seed(123)
clustering_sample <- dummy_encoded_data %>% sample_n(min(nrow(.), 10000))

scaled_data <- clustering_sample %>%
  mutate(across(where(is.numeric), as.numeric)) %>%
  select(where(is.numeric)) %>%
  scale() %>%
  as_tibble()

# Step 6: Elbow method to find optimal k
wss <- numeric(10)
for (i in 1:10) {
  km_result <- kmeans(scaled_data, centers = i, nstart = 25)
  wss[i] <- km_result$tot.withinss
}

tibble(k = 1:10, wss = wss) %>%
  ggplot(aes(x = k, y = wss)) +
  geom_line() +
  geom_point() +
  labs(title = "Elbow Method for Optimal k",
       x = "Number of Clusters (k)",
       y = "Within-group Sum of Squares") +
  theme_minimal()

# Step 7: Run k-means
set.seed(123)
k <- 3
km_result <- kmeans(scaled_data, centers = k, nstart = 25)
clustering_sample$cluster <- factor(km_result$cluster)

# Step 8: Assign descriptive labels to clusters
cluster_names <- c(
  "1" = "Casual Recreational Explorers",
  "2" = "Female Leisure Riders",
  "3" = "Male Daily Commuters"
)

clustering_sample <- clustering_sample %>%
  mutate(cluster_label = recode(as.character(cluster), !!!cluster_names))

# Step 9: Cluster profiling
cluster_profile <- clustering_sample %>%
  group_by(cluster) %>%
  summarize(
    count = n(),
    pct = count / nrow(clustering_sample) * 100,
    avg_trip_duration = mean(tripduration),
    pct_subscribers = mean(usertype_binary == 2) * 100,
    pct_male = mean(gender == 1) * 100,
    avg_age = mean(age),
    avg_hour = mean(hour_of_day_trip_start),
    .groups = "drop"
  ) %>%
  mutate(cluster_label = recode(as.character(cluster), !!!cluster_names)) %>%
  arrange(cluster)

# Step 10: PCA visualization
fviz_cluster(list(data = scaled_data, cluster = as.factor(clustering_sample$cluster_label)),
             geom = "point",
             ellipse.type = "norm",
             main = "Demographic Clusters (Labeled)",
             palette = "jco")

# Step 9: Visualizations
#####################################################################

# Trip Duration by Cluster

ggplot(clustering_sample, aes(x = tripduration, fill = cluster_label)) +
  geom_histogram(bins = 30, alpha = 0.7) +
  facet_wrap(~cluster_label, scales = "free_y") +
  labs(title = "Trip Duration by Cluster", x = "Trip Duration (minutes)", y = "Count") +
  scale_x_continuous(labels = function(x) x/60) +
  coord_cartesian(ylim = c(0, 10000)) +
  theme_minimal()

# Hour of Day by Cluster
ggplot(clustering_sample, aes(x = hour_of_day_trip_start, fill = cluster_label)) +
  geom_histogram(binwidth = 1, boundary = 0, alpha = 0.7) +
  facet_wrap(~cluster_label, scales = "free_y") +
  labs(title = "Hour of Day Trip Start by Cluster", x = "Hour of Day", y = "Count") +
  coord_cartesian(ylim = c(0, 8000)) +
  theme_minimal()

# Cluster share pie chart
ggplot(cluster_profile, aes(x = "", y = pct, fill = cluster_label)) +
  geom_col(width = 1) +
  coord_polar("y") +
  labs(
    title = "Proportion of Riders by Cluster",
    fill = "Cluster Label"
  ) +
  theme_void()


# Top 10 Routes per Cluster
top_routes <- clustering_sample %>%
  group_by(cluster_label, route_id) %>%
  summarise(route_count = n(), .groups = "drop") %>%
  arrange(cluster_label, desc(route_count)) %>%
  group_by(cluster_label) %>%
  slice_head(n = 10)

ggplot(top_routes, aes(x = reorder(route_id, route_count), y = route_count, fill = cluster_label)) +
  geom_col(show.legend = FALSE) +
  facet_wrap(~cluster_label, scales = "free_y") +
  coord_flip() +
  labs(
    title = "Top 10 Routes by Cluster",
    x = "Route (Start to End Station)",
    y = "Trip Count"
  ) +
  theme_minimal()

# Top Routes for Male Daily Commuters
male_daily_commuter <- clustering_sample %>%
  filter(cluster_label == "Male Daily Commuters")

top_male_routes <- male_daily_commuter %>%
  group_by(route) %>%
  summarise(route_count = n(), .groups = "drop") %>%
  arrange(desc(route_count)) %>%
  slice_head(n = 10)

ggplot(top_male_routes, aes(x = reorder(route, route_count), y = route_count)) +
  geom_col(fill = "#1f77b4") +
  coord_flip() +
  labs(
    title = "Top 10 Routes Used by Male Daily Commuters",
    x = "Route (Start to End)",
    y = "Trip Count"
  ) +
  theme_minimal()

# Monthly Usage by Male Daily Commuters
monthly_usage_male <- male_daily_commuter %>%
  group_by(month) %>%
  summarise(trip_count = n(), .groups = "drop") %>%
  arrange(month)

ggplot(monthly_usage_male, aes(x = month, y = trip_count)) +
  geom_col(fill = "#1f77b4") +
  labs(
    title = "Monthly Trip Activity – Male Daily Commuters",
    x = "Month",
    y = "Trip Count"
  ) +
  theme_minimal()

# Monthly Usage by Female Leisure Riders
female_leisure_riders <- clustering_sample %>%
  filter(cluster_label == "Female Leisure Riders")

monthly_usage_female <- female_leisure_riders %>%
  group_by(month) %>%
  summarise(trip_count = n(), .groups = "drop") %>%
  arrange(month)

ggplot(monthly_usage_female, aes(x = month, y = trip_count)) +
  geom_col(fill = "pink") +
  labs(
    title = "Monthly Trip Activity – Female Leisure Riders ",
    x = "Month",
    y = "Trip Count"
  ) +
  theme_minimal()




