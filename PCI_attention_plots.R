library(dplyr)
library(zoo)  

data <- read.csv("RawData.csv")

print(head(data))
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
  mutate(across(where(is.numeric), ~na.approx(.x, na.rm = FALSE)))

write.csv(data_interpolated, "Cleaned_Interpolated_Data.csv", row.names = FALSE)

print("Data cleaned, interpolated, and saved to Cleaned_Interpolated_Data.csv.")

data <- read.csv("Cleaned_Interpolated_Data.csv")

print(head(data))
print(str(data))

result <- data %>%
  group_by(Participant) %>% 
  summarise(across(where(is.numeric), list(mean = ~mean(.x, na.rm = TRUE), 
                                           median = ~median(.x, na.rm = TRUE)), 
                   .names = "{col}_{fn}"))  

write.csv(result, "Participant_Mean_Median.csv", row.names = FALSE)

print("Mean and Median for each participant calculated and saved to Participant_Mean_Median.csv.")

data <- read.csv("Cleaned_Interpolated_Data.csv")

colnames(data) <- trimws(colnames(data))
colnames(data) <- make.names(colnames(data))  
colnames(data)[1:2] <- c("Participant", "Timestamp")

print(colnames(data))

calculate_averages <- function(column) {
  tapply(column, (seq_along(column) - 1) %/% 100, mean, na.rm = TRUE)
}

select_timestamp <- function(timestamps) {
  tapply(timestamps, (seq_along(timestamps) - 1) %/% 100, function(x) x[1])
}

result <- data.frame()

unique_participants <- unique(data$Participant)
for (participant in unique_participants) {
  subset_data <- data %>% filter(Participant == participant)
  
  representative_timestamps <- select_timestamp(subset_data$Timestamp)
  
  numeric_cols <- subset_data %>%
    select(-c(Participant, Timestamp)) %>%
    select_if(is.numeric)
  
  averaged_data <- as.data.frame(lapply(numeric_cols, calculate_averages))
  
  averaged_data$Participant <- participant
  averaged_data$Timestamp <- representative_timestamps
  
  result <- bind_rows(result, averaged_data)
}

result <- result %>% select(Participant, Timestamp, everything())

write.csv(result, "Downsized_Averages_with_Timestamps.csv", row.names = FALSE)

print("Averages calculated and saved to Downsized_Averages_with_Timestamps.csv.")

data <- read.csv("Downsized_Averages_with_Timestamps.csv")

print(head(data))
print(str(data))

averaged_by_timestamp <- data %>%
  group_by(Timestamp) %>%  
  summarise(across(where(is.numeric), mean, na.rm = TRUE)) 

write.csv(averaged_by_timestamp, "Averages_By_Timestamp.csv", row.names = FALSE)

print("Averages by timestamp calculated and saved to Averages_By_Timestamp.csv.")

library(dplyr)
library(tidyr)

data <- read.csv("Cleaned_Interpolated_Data.csv", stringsAsFactors = FALSE)

split_into_bins <- function(df, condition, bin_size = 50, start_time = 300, end_time = 1000) {
  start_time <- start_time / 1000
  end_time <- end_time / 1000
  bin_size <- bin_size / 1000
  
  bins <- seq(from = start_time, to = end_time, by = bin_size)
  

  df <- df %>%
    mutate(Bin = cut(Timestamp, breaks = bins, include.lowest = TRUE, labels = FALSE)) %>%
    filter(!is.na(Bin))  
  
  df_condition <- df %>%
    select(Participant, Timestamp, Bin, Value = !!sym(condition))
  
  binned_data <- df_condition %>%
    group_by(Participant) %>%
    pivot_wider(names_from = Bin, values_from = Value, names_prefix = "Bin_")
  
  bin_labels <- paste0(seq(from = start_time, to = end_time - bin_size, by = bin_size), 
                       "-", 
                       seq(from = start_time + bin_size, to = end_time, by = bin_size), "ms")
  
  colnames(binned_data)[grepl("Bin_", colnames(binned_data))] <- bin_labels
  
  binned_data <- binned_data %>%
    select(-Timestamp)
  
  binned_data <- binned_data %>%
    filter(if_any(starts_with("Bin_"), ~ !is.na(.)))
  
  binned_data <- binned_data %>%
    mutate(across(starts_with("Bin_"), ~ tidyr::replace_na(., NA))) %>%
    mutate(across(starts_with("Bin_"), ~ zoo::na.omit(.) %>% as.vector()))  
  
  return(binned_data)
}

conditions <- c("Happy_Low_M1", "Happy_Low_M2", "Happy_High_M1", "Happy_High_M2",
                "Angry_Low_M1", "Angry_Low_M2", "Angry_High_M1", "Angry_High_M2")

for (condition in conditions) {
  tryCatch({
    binned_data <- split_into_bins(data, condition)
    
    output_file <- paste0("Binned_", condition, ".csv")
    write.csv(binned_data, output_file, row.names = FALSE)
    print(paste("File created for condition:", condition))
  }, error = function(e) {
    print(paste("Error processing condition:", condition, ":", e$message))
  })
}

library(dplyr)
library(ggplot2)
library(jtools)  
file1 <- read.csv("Binned_Happy_Low_M1.csv", stringsAsFactors = FALSE)
file2 <- read.csv("Binned_Happy_High_M1.csv", stringsAsFactors = FALSE)

file1 <- file1[, -1]
file2 <- file2[, -1]

long_data <- bind_rows(
  lapply(1:ncol(file1), function(i) {
    data_frame(
      Condition = paste0(seq(from = 300, by = 50, length.out = ncol(file1))[i], "-", seq(from = 350, by = 50, length.out = ncol(file1))[i], "ms"),  
      Value = c(file1[[i]], file2[[i]]),
      Source = rep(c("Low-load", "High-load"), each = length(file1[[i]]))
    )
  })
)

long_data <- long_data %>%
  filter(!is.na(Value))

long_data$Condition <- factor(long_data$Condition, levels = paste0(seq(from = 300, by = 50, length.out = ncol(file1)), "-", seq(from = 350, by = 50, length.out = ncol(file1)), "ms"))

raincloud_plot <- ggplot(long_data, aes(x = Condition, y = Value, fill = Source)) +
  geom_violin(position = position_nudge(x = 0.2), adjust = 1.5, alpha = 0.5) +  
  geom_jitter(aes(color = Source), position = position_jitter(width = 0.15), size = 1, alpha = 0.7) +  
  geom_boxplot(width = 0.1, alpha = 0.3, outlier.shape = NA) +  
  scale_fill_manual(values = c("blue", "orange")) +  
  scale_color_manual(values = c("blue", "orange")) +  
  theme_bw() +  
  labs(title = "Raincloud Plot for Happy Low-load vs Happy High-load", y = "Value", x = "Condition") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

print(raincloud_plot)

ggsave("raincloud_plot_happy.png", plot = raincloud_plot, width = 10, height = 6)

library(dplyr)
library(ggplot2)
library(jtools)  

file1 <- read.csv("Binned_Angry_Low_M2.csv", stringsAsFactors = FALSE)
file2 <- read.csv("Binned_Angry_High_M2.csv", stringsAsFactors = FALSE)

file1 <- file1[, -1]
file2 <- file2[, -1]

long_data <- bind_rows(
  lapply(1:ncol(file1), function(i) {
    data_frame(
      Condition = paste0(seq(from = 300, by = 50, length.out = ncol(file1))[i], "-", seq(from = 350, by = 50, length.out = ncol(file1))[i], "ms"),  
      Value = c(file1[[i]], file2[[i]]),
      Source = rep(c("Low-load", "High-load"), each = length(file1[[i]]))
    )
  })
)

long_data <- long_data %>%
  filter(!is.na(Value))

long_data$Condition <- factor(long_data$Condition, levels = paste0(seq(from = 300, by = 50, length.out = ncol(file1)), "-", seq(from = 350, by = 50, length.out = ncol(file1)), "ms"))

raincloud_plot <- ggplot(long_data, aes(x = Condition, y = Value, fill = Source)) +
  geom_violin(position = position_nudge(x = 0.2), adjust = 1.5, alpha = 0.5) +  
  geom_jitter(aes(color = Source), position = position_jitter(width = 0.15), size = 1, alpha = 0.7) +  
  geom_boxplot(width = 0.1, alpha = 0.3, outlier.shape = NA) +  
  scale_fill_manual(values = c("blue", "orange")) +  
  scale_color_manual(values = c("blue", "orange")) +  
  theme_bw() +  
  labs(title = "Raincloud Plot for Angry Low-load vs Angry High-load", y = "Value", x = "Condition") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

print(raincloud_plot)

ggsave("raincloud_plot_angry.png", plot = raincloud_plot, width = 10, height = 6)

library(ggplot2)
library(tidyr)
library(dplyr)

data <- read.csv("Averages_By_Timestamp.csv", stringsAsFactors = FALSE)

print(colnames(data))

colnames(data)[1] <- "Timestamp"

selected_data <- data[, c("Timestamp", colnames(data)[2:5])]

long_data <- pivot_longer(selected_data, 
                          cols = -Timestamp,  
                          names_to = "Variable", 
                          values_to = "Value")

long_data <- long_data %>%
  mutate(Variable = recode(Variable, 
                           "Happy_Low_M1" = "Happy_Low_ZM",
                           "Happy_Low_M2" = "Happy_Low_CS",
                           "Happy_High_M1" = "Happy_High_ZM",
                           "Happy_High_M2" = "Happy_High_CS"))

long_data <- long_data %>%
  mutate(
    LineType = case_when(
      Variable == "Happy_Low_CS" ~ "dashed",
      Variable == "Happy_High_CS" ~ "dashed",
      TRUE ~ "solid"
    ),
    LineSize = case_when(
      Variable == "Happy_Low_ZM" ~ 1.2,
      Variable == "Happy_High_ZM" ~ 1.2,
      TRUE ~ 0.8
    )
  )

line_plot <- ggplot(long_data, aes(x = Timestamp, y = Value, color = Variable)) +
  geom_line(aes(linetype = LineType, linewidth = LineSize)) +  
  labs(
    title = "Line Plot for Happy Trials Over Time window (300ms - 1000ms)",
    x = "Timestamp",
    y = "Value",
    color = "Variables"
  ) +
  scale_x_continuous(breaks = seq(0.3, 1, by = 0.05)) +  
  scale_linetype_identity() +  
  scale_linewidth_identity() +  
  scale_color_manual(values = c(
    "Happy_Low_ZM" = "blue",
    "Happy_High_ZM" = "forestgreen",
    "Happy_Low_CS" = "red",
    "Happy_High_CS" = "orange"
  ), breaks = c("Happy_Low_ZM", "Happy_High_ZM", "Happy_Low_CS", "Happy_High_CS")) + 
  theme_minimal() +  
  theme(
    panel.background = element_rect(fill = "white", color = "black"),  
    panel.grid.major = element_line(color = "gray80"),  
    panel.grid.minor = element_line(color = "gray90"),  
    axis.text.x = element_text(angle = 45, hjust = 1),
    plot.background = element_rect(fill = "white", color = NA)  
  )

print(line_plot)

ggsave("line_plot_Happy.png", plot = line_plot, width = 10, height = 6)

library(ggplot2)
library(tidyr)
library(dplyr)

data <- read.csv("Averages_By_Timestamp.csv", stringsAsFactors = FALSE)

print(colnames(data))

colnames(data)[1] <- "Timestamp"

selected_data <- data[, c("Timestamp", colnames(data)[6:9])]

long_data <- pivot_longer(selected_data, 
                          cols = -Timestamp,  
                          names_to = "Variable", 
                          values_to = "Value")

long_data <- long_data %>%
  mutate(Variable = recode(Variable, 
                           "Angry_Low_M1" = "Angry_Low_ZM",
                           "Angry_Low_M2" = "Angry_Low_CS",
                           "Angry_High_M1" = "Angry_High_ZM",
                           "Angry_High_M2" = "Angry_High_CS"))

long_data <- long_data %>%
  mutate(
    LineType = case_when(
      Variable == "Angry_Low_ZM" ~ "dashed",
      Variable == "Angry_High_ZM" ~ "dashed",
      TRUE ~ "solid"
    ),
    LineSize = case_when(
      Variable == "Angry_Low_CS" ~ 1.2,
      Variable == "Angry_High_CS" ~ 1.2,
      TRUE ~ 0.8
    )
  )

line_plot <- ggplot(long_data, aes(x = Timestamp, y = Value, color = Variable)) +
  geom_line(aes(linetype = LineType, linewidth = LineSize)) +  
  labs(
    title = "Line Plot for Angry Trials Over Time window (300ms - 1000ms)",
    x = "Timestamp",
    y = "Value",
    color = "Variables"
  ) +
  scale_x_continuous(breaks = seq(0.3, 1, by = 0.05)) +  
  scale_linetype_identity() +  
  scale_linewidth_identity() +  
  scale_color_manual(values = c(
    "Angry_Low_ZM" = "blue",
    "Angry_High_ZM" = "forestgreen",
    "Angry_Low_CS" = "red",
    "Angry_High_CS" = "orange"
  ), breaks = c("Angry_Low_CS", "Angry_High_CS", "Angry_Low_ZM", "Angry_High_ZM")) +  
  theme_minimal() +  
  theme(
    panel.background = element_rect(fill = "white", color = "black"),  
    panel.grid.major = element_line(color = "gray80"),  
    panel.grid.minor = element_line(color = "gray90"), 
    axis.text.x = element_text(angle = 45, hjust = 1),
    plot.background = element_rect(fill = "white", color = NA)  
  )

print(line_plot)

ggsave("line_plot_Angry.png", plot = line_plot, width = 10, height = 6)

