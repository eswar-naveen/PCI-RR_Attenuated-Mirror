
library(dplyr)
library(zoo) 
library(tidyr)
library(ez)   
library(tidyverse) 

data <- read.csv("Rawdata.csv")

data <- data %>%
  mutate(across(-Participant, as.numeric))

data <- data %>%
  group_by(Participant) %>%
  slice_head(n = 1400) %>%
  ungroup()


print("--- Structure of Raw Data (after converting to numeric) ---")
print(str(data))

remove_outliers <- function(df) {
  df_cleaned <- df %>%
    mutate(across(where(is.numeric), ~ {
      mean_val <- mean(.x, na.rm = TRUE)
      sd_val <- sd(.x, na.rm = TRUE)
      ifelse(.x < (mean_val - 3 * sd_val) | .x > (mean_val + 3 * sd_val), NA, .x)
    }))
  return(df_cleaned)
}

data_cleaned <- remove_outliers(data)

data_interpolated <- data_cleaned %>%
  mutate(across(where(is.numeric), ~na.approx(.x, na.rm = FALSE, rule = 2))) 

write.csv(data_interpolated, "Cleaned_Interpolated_Data.csv", row.names = FALSE)

print("Data cleaned, interpolated, and saved to Cleaned_Interpolated_Data.csv.")


data <- read.csv("Cleaned_Interpolated_Data.csv")

print("--- Structure of Cleaned Data ---")
print(str(data))

result <- data %>%
  group_by(Participant) %>%  
  summarise(across(where(is.numeric), list(mean = ~mean(.x, na.rm = TRUE), 
                                           median = ~median(.x, na.rm = TRUE)), 
                   .names = "{col}_{fn}")) 

write.csv(result, "Participant_Mean_Median.csv", row.names = FALSE)

print("Mean and Median for each Participant calculated and saved to Participant_Mean_Median.csv.")

data <- read.csv("Cleaned_Interpolated_Data.csv")

colnames(data) <- trimws(colnames(data))  
colnames(data) <- make.names(colnames(data)) 

if (ncol(data) >= 2) {
  colnames(data)[1:2] <- c("Participant", "Timestamp")
}

result <- data %>%
  
  arrange(Participant, Timestamp) %>%
 
  group_by(Participant) %>%
 
  mutate(chunk_id = (row_number() - 1) %/% 100) %>%
  
  group_by(Participant, chunk_id) %>%
 
  summarise(
  
    Timestamp = first(Timestamp),
    across(where(is.numeric), ~mean(.x, na.rm = TRUE))
  ) %>%
  
  select(-chunk_id) %>%
  
  ungroup()



write.csv(result, "Downsized_Averages_with_Timestamps.csv", row.names = FALSE)

print("Averages calculated and saved to Downsized_Averages_with_Timestamps.csv.")

data <- read.csv("Downsized_Averages_with_Timestamps.csv")

print("--- Structure of Downsized Data ---")
print(str(data))

averaged_by_timestamp <- data %>%
  group_by(Timestamp) %>%  
  summarise(across(where(is.numeric) & !Participant, mean, na.rm = TRUE))  

write.csv(averaged_by_timestamp, "Averages_By_Timestamp.csv", row.names = FALSE)

print("Averages by timestamp calculated and saved to Averages_By_Timestamp.csv.")

data <- read.csv("Cleaned_Interpolated_Data.csv", stringsAsFactors = FALSE)

start_time_s <- 300 / 1000
end_time_s <- 1000 / 1000
bin_size_s <- 50 / 1000
bins <- seq(from = start_time_s, to = end_time_s, by = bin_size_s)
bin_labels <- paste0(seq(from = 300, to = 950, by = 50), "-", seq(from = 350, to = 1000, by = 50), "ms")

binned_data_all <- data %>%
  pivot_longer(
    cols = -c(Participant, Timestamp),
    names_to = "Condition",
    values_to = "Value"
  ) %>%
  mutate(
    Timestamp = as.numeric(Timestamp),
    Bin = cut(Timestamp, breaks = bins, labels = bin_labels, include.lowest = TRUE, right = FALSE)
  ) %>%
  filter(!is.na(Bin), !is.na(Value)) %>%
  
  group_by(Participant, Condition, Bin) %>%
 
  summarise(Mean_Value = mean(Value, na.rm = TRUE), .groups = 'drop') %>%
 
  pivot_wider(
    names_from = Bin,
    values_from = Mean_Value
  )

conditions_list <- split(binned_data_all, binned_data_all$Condition)

for (condition_name in names(conditions_list)) {

  condition_df <- conditions_list[[condition_name]]
  
  condition_df <- condition_df %>% select(-Condition)
  
  output_file <- paste0("Binned_", condition_name, ".csv")
  
  write.csv(condition_df, output_file, row.names = FALSE)
  print(paste("File created for condition:", condition_name))
}

file1 <- read.csv("Binned_Happy_Low_M1.csv", stringsAsFactors = FALSE)
file2 <- read.csv("Binned_Happy_High_M1.csv", stringsAsFactors = FALSE)

common_Participants <- intersect(file1$Participant, file2$Participant)
file1 <- file1[file1$Participant %in% common_Participants, ]
file2 <- file2[file2$Participant %in% common_Participants, ]
file1 <- file1[order(file1$Participant), -1] 
file2 <- file2[order(file2$Participant), -1] 

time_bins <- colnames(file1) 

t_test_results_happy <- data.frame(
  "Time Bins" = character(),
  t_statistic = numeric(),
  p_value = numeric(),
  cohen_d = numeric(),
  degrees_of_freedom = numeric(),
  stringsAsFactors = FALSE,
  check.names = FALSE
)

cohen_d <- function(x, y) {
 
  diffs <- x - y
  d <- mean(diffs, na.rm = TRUE) / sd(diffs, na.rm = TRUE)
  return(d)
}

for (i in 1:ncol(file1)) {
  data1 <- file1[[i]]
  data2 <- file2[[i]]
  
  valid_pairs <- na.omit(data.frame(d1 = data1, d2 = data2))
  
  if (nrow(valid_pairs) > 1) {
    t_test <- t.test(valid_pairs$d1, valid_pairs$d2, paired = TRUE)
    cohen_d_value <- cohen_d(valid_pairs$d1, valid_pairs$d2)
    
    t_test_results_happy <- rbind(
      t_test_results_happy,
      data.frame(
        "Time Bins" = time_bins[i],
        t_statistic = round(t_test$statistic, 4),
        p_value = round(t_test$p.value, 4),
        cohen_d = round(cohen_d_value, 4),
        degrees_of_freedom = t_test$parameter,
        stringsAsFactors = FALSE,
        check.names = FALSE
      )
    )
  }
}

print("--- T-Test Results for Happy Condition ---")
print(t_test_results_happy)
write.csv(t_test_results_happy, "t_test_results_Happy_HighLoad_vs_LowLoad.csv", row.names = FALSE)

file1_Angry <- read.csv("Binned_Angry_Low_M2.csv", stringsAsFactors = FALSE)
file2_Angry <- read.csv("Binned_Angry_High_M2.csv", stringsAsFactors = FALSE)

common_Participants_Angry <- intersect(file1_Angry$Participant, file2_Angry$Participant)
file1_Angry <- file1_Angry[file1_Angry$Participant %in% common_Participants_Angry, ]
file2_Angry <- file2_Angry[file2_Angry$Participant %in% common_Participants_Angry, ]
file1_Angry <- file1_Angry[order(file1_Angry$Participant), -1]
file2_Angry <- file2_Angry[order(file2_Angry$Participant), -1]


time_bins_Angry <- colnames(file1_Angry)

t_test_results_Angry <- data.frame(
  "Time Bins" = character(),
  t_statistic = numeric(),
  p_value = numeric(),
  cohen_d = numeric(),
  degrees_of_freedom = numeric(),
  stringsAsFactors = FALSE,
  check.names = FALSE
)

for (i in 1:ncol(file1_Angry)) {
  data1 <- file1_Angry[[i]]
  data2 <- file2_Angry[[i]]
  
  valid_pairs <- na.omit(data.frame(d1 = data1, d2 = data2))
  
  if (nrow(valid_pairs) > 1) {
    t_test <- t.test(valid_pairs$d1, valid_pairs$d2, paired = TRUE)
    cohen_d_value <- cohen_d(valid_pairs$d1, valid_pairs$d2)
    
    t_test_results_Angry <- rbind(
      t_test_results_Angry,
      data.frame(
        "Time Bins" = time_bins_Angry[i],
        t_statistic = round(t_test$statistic, 4),
        p_value = round(t_test$p.value, 4),
        cohen_d = round(cohen_d_value, 4),
        degrees_of_freedom = t_test$parameter,
        stringsAsFactors = FALSE,
        check.names = FALSE
      )
    )
  }
}
print("--- T-Test Results for Angry Condition ---")
print(t_test_results_Angry)
write.csv(t_test_results_Angry, "t_test_results_Angry_HighLoad_vs_LowLoad.csv", row.names = FALSE)

library(dplyr)
library(zoo)  
library(tidyr) 
library(ez)    
library(tidyverse) 

data <- read.csv("Rawdata.csv")

data <- data %>%
  mutate(across(-Participant, as.numeric))

data <- data %>%
  group_by(Participant) %>%
  slice_head(n = 1400) %>%
  ungroup()

print("--- Structure of Raw Data (after converting to numeric) ---")
print(str(data))

remove_outliers <- function(df) {
  df_cleaned <- df %>%
    mutate(across(where(is.numeric), ~ {
      mean_val <- mean(.x, na.rm = TRUE)
      sd_val <- sd(.x, na.rm = TRUE)
      ifelse(.x < (mean_val - 3 * sd_val) | .x > (mean_val + 3 * sd_val), NA, .x)
    }))
  return(df_cleaned)
}

data_cleaned <- remove_outliers(data)

data_interpolated <- data_cleaned %>%
  mutate(across(where(is.numeric), ~na.approx(.x, na.rm = FALSE, rule = 2)))

write.csv(data_interpolated, "Cleaned_Interpolated_Data.csv", row.names = FALSE)

print("Data cleaned, interpolated, and saved to Cleaned_Interpolated_Data.csv.")

data <- read.csv("Cleaned_Interpolated_Data.csv")

print("--- Structure of Cleaned Data ---")
print(str(data))

result <- data %>%
  group_by(Participant) %>%  
  summarise(across(where(is.numeric), list(mean = ~mean(.x, na.rm = TRUE), 
                                           median = ~median(.x, na.rm = TRUE)), 
                   .names = "{col}_{fn}"))

write.csv(result, "Participant_Mean_Median.csv", row.names = FALSE)

print("Mean and Median for each Participant calculated and saved to Participant_Mean_Median.csv.")

data <- read.csv("Cleaned_Interpolated_Data.csv")

colnames(data) <- trimws(colnames(data))
colnames(data) <- make.names(colnames(data))
if (ncol(data) >= 2) {
  colnames(data)[1:2] <- c("Participant", "Timestamp")
}

result <- data %>%
  arrange(Participant, Timestamp) %>%
  group_by(Participant) %>%
  mutate(chunk_id = (row_number() - 1) %/% 100) %>%
  group_by(Participant, chunk_id) %>%
  summarise(
    Timestamp = first(Timestamp),
    across(where(is.numeric), ~mean(.x, na.rm = TRUE))
  ) %>%
  select(-chunk_id) %>%
  ungroup()

write.csv(result, "Downsized_Averages_with_Timestamps.csv", row.names = FALSE)

print("Averages calculated and saved to Downsized_Averages_with_Timestamps.csv.")

data <- read.csv("Downsized_Averages_with_Timestamps.csv")

print("--- Structure of Downsized Data ---")
print(str(data))

averaged_by_timestamp <- data %>%
  group_by(Timestamp) %>%  
  summarise(across(where(is.numeric) & !Participant, mean, na.rm = TRUE)) 

write.csv(averaged_by_timestamp, "Averages_By_Timestamp.csv", row.names = FALSE)

print("Averages by timestamp calculated and saved to Averages_By_Timestamp.csv.")

data <- read.csv("Cleaned_Interpolated_Data.csv", stringsAsFactors = FALSE)

start_time_s <- 300 / 1000
end_time_s <- 1000 / 1000
bin_size_s <- 50 / 1000
bins <- seq(from = start_time_s, to = end_time_s, by = bin_size_s)
bin_labels <- paste0(seq(from = 300, to = 950, by = 50), "-", seq(from = 350, to = 1000, by = 50), "ms")

binned_data_all <- data %>%
  pivot_longer(
    cols = -c(Participant, Timestamp),
    names_to = "Condition",
    values_to = "Value"
  ) %>%
  mutate(
    Timestamp = as.numeric(Timestamp),
    Bin = cut(Timestamp, breaks = bins, labels = bin_labels, include.lowest = TRUE, right = FALSE)
  ) %>%
  filter(!is.na(Bin), !is.na(Value)) %>%
  group_by(Participant, Condition, Bin) %>%
  summarise(Mean_Value = mean(Value, na.rm = TRUE), .groups = 'drop') %>%
  pivot_wider(
    names_from = Bin,
    values_from = Mean_Value
  )

conditions_list <- split(binned_data_all, binned_data_all$Condition)

for (condition_name in names(conditions_list)) {
  condition_df <- conditions_list[[condition_name]]
  
  condition_df <- condition_df %>% select(-Condition)
  
  output_file <- paste0("Binned_", condition_name, ".csv")
  
  write.csv(condition_df, output_file, row.names = FALSE)
  print(paste("File created for condition:", condition_name))
}


file1 <- read.csv("Binned_Happy_Low_M1.csv", stringsAsFactors = FALSE)
file2 <- read.csv("Binned_Happy_High_M1.csv", stringsAsFactors = FALSE)

common_Participants <- intersect(file1$Participant, file2$Participant)
file1 <- file1[file1$Participant %in% common_Participants, ]
file2 <- file2[file2$Participant %in% common_Participants, ]
file1 <- file1[order(file1$Participant), -1] 
file2 <- file2[order(file2$Participant), -1] 

time_bins <- colnames(file1) 

t_test_results_happy <- data.frame(
  "Time Bins" = character(),
  t_statistic = numeric(),
  p_value = numeric(),
  cohen_d = numeric(),
  degrees_of_freedom = numeric(),
  stringsAsFactors = FALSE,
  check.names = FALSE
)

cohen_d <- function(x, y) {
  diffs <- x - y
  d <- mean(diffs, na.rm = TRUE) / sd(diffs, na.rm = TRUE)
  return(d)
}

for (i in 1:ncol(file1)) {
  data1 <- file1[[i]]
  data2 <- file2[[i]]
  
  valid_pairs <- na.omit(data.frame(d1 = data1, d2 = data2))
  
  if (nrow(valid_pairs) > 1) {
    t_test <- t.test(valid_pairs$d1, valid_pairs$d2, paired = TRUE) 
    cohen_d_value <- cohen_d(valid_pairs$d1, valid_pairs$d2)
    
    t_test_results_happy <- rbind(
      t_test_results_happy,
      data.frame(
        "Time Bins" = time_bins[i],
        t_statistic = round(t_test$statistic, 4),
        p_value = round(t_test$p.value, 4),
        cohen_d = round(cohen_d_value, 4),
        degrees_of_freedom = t_test$parameter,
        stringsAsFactors = FALSE,
        check.names = FALSE
      )
    )
  }
}

print("--- T-Test Results for Happy Condition ---")
print(t_test_results_happy)
write.csv(t_test_results_happy, "t_test_results_Happy_HighLoad_vs_LowLoad.csv", row.names = FALSE)

file1_Angry <- read.csv("Binned_Angry_Low_M2.csv", stringsAsFactors = FALSE)
file2_Angry <- read.csv("Binned_Angry_High_M2.csv", stringsAsFactors = FALSE)

common_Participants_Angry <- intersect(file1_Angry$Participant, file2_Angry$Participant)
file1_Angry <- file1_Angry[file1_Angry$Participant %in% common_Participants_Angry, ]
file2_Angry <- file2_Angry[file2_Angry$Participant %in% common_Participants_Angry, ]
file1_Angry <- file1_Angry[order(file1_Angry$Participant), -1]
file2_Angry <- file2_Angry[order(file2_Angry$Participant), -1]


time_bins_Angry <- colnames(file1_Angry)

t_test_results_Angry <- data.frame(
  "Time Bins" = character(),
  t_statistic = numeric(),
  p_value = numeric(),
  cohen_d = numeric(),
  degrees_of_freedom = numeric(),
  stringsAsFactors = FALSE,
  check.names = FALSE
)

for (i in 1:ncol(file1_Angry)) {
  data1 <- file1_Angry[[i]]
  data2 <- file2_Angry[[i]]
  
  valid_pairs <- na.omit(data.frame(d1 = data1, d2 = data2))
  
  if (nrow(valid_pairs) > 1) {
    t_test <- t.test(valid_pairs$d1, valid_pairs$d2, paired = TRUE)
    cohen_d_value <- cohen_d(valid_pairs$d1, valid_pairs$d2)
    
    t_test_results_Angry <- rbind(
      t_test_results_Angry,
      data.frame(
        "Time Bins" = time_bins_Angry[i],
        t_statistic = round(t_test$statistic, 4),
        p_value = round(t_test$p.value, 4),
        cohen_d = round(cohen_d_value, 4),
        degrees_of_freedom = t_test$parameter,
        stringsAsFactors = FALSE,
        check.names = FALSE
      )
    )
  }
}
print("--- T-Test Results for Angry Condition ---")
print(t_test_results_Angry)
write.csv(t_test_results_Angry, "t_test_results_Angry_HighLoad_vs_LowLoad.csv", row.names = FALSE)

library(tidyverse)
library(ez)

data <- read.csv("Participant_Mean_Median.csv", stringsAsFactors = FALSE)

long_data <- data %>%
  pivot_longer(cols = c("Happy_High_M1_median", "Happy_Low_M1_median", 
                        "Angry_High_M2_median", "Angry_Low_M2_median"),
               names_to = "Condition", 
               values_to = "Value") %>%
  mutate(Load = ifelse(str_detect(Condition, "High"), "High", "Low"),
         Emotion = ifelse(str_detect(Condition, "Happy"), "Happy", "Angry"))

long_data$Participant <- as.factor(long_data$Participant)
long_data$Load <- as.factor(long_data$Load)
long_data$Emotion <- as.factor(long_data$Emotion)

anova_result <- ezANOVA(
  data = long_data,
  dv = Value, 
  wid = Participant,
  within = .(Load, Emotion),
  detailed = TRUE
)

anova_results_df <- as.data.frame(anova_result$ANOVA)

anova_results_df <- anova_results_df %>%
  mutate(
    partial_eta_squared = SSn / (SSn + SSd),
    partial_eta_squared = round(partial_eta_squared, 4) 
  )

print(anova_results_df)

write.csv(anova_results_df, "ANOVA_Result_with_Partial_Eta_Squared.csv", row.names = FALSE)

