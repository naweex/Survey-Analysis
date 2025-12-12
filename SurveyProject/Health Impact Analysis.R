grouped_by_mental_health <- data %>%
  group_by(Mental_Health_Status) %>%
  summarise(
    avg_hours_per_week = mean(Hours_Per_Week, na.rm = TRUE),
    avg_work_life_balance = mean(Work_Life_Balance_Score, na.rm = TRUE),
    avg_burnout_level = mean(as.numeric(Burnout_Level), na.rm = TRUE),  # Convert Burnout_Level to numeric
    avg_social_isolation = mean(Social_Isolation_Score, na.rm = TRUE)
  )

# Display the grouped summary statistics
print(grouped_by_mental_health)


#Visualizing the Relationship Between Mental Health Status and Work Factors

# Boxplot of Hours Worked per Week by Mental Health Status
ggplot(data, aes(x = Mental_Health_Status, y = Hours_Per_Week, fill = Mental_Health_Status)) +
  geom_boxplot() +
  labs(title = "Comparison of Hours Worked per Week by Mental Health Status",
       x = "Mental Health Status", y = "Hours Worked per Week") +
  theme_minimal()

# Boxplot of Work-Life Balance Score by Mental Health Status
ggplot(data, aes(x = Mental_Health_Status, y = Work_Life_Balance_Score, fill = Mental_Health_Status)) +
  geom_boxplot() +
  labs(title = "Comparison of Work-Life Balance by Mental Health Status",
       x = "Mental Health Status", y = "Work-Life Balance Score") +
  theme_minimal()


# Summary statistics by Burnout Level
grouped_by_burnout <- data %>%
  group_by(Burnout_Level) %>%
  summarise(
    avg_hours_per_week = mean(Hours_Per_Week, na.rm = TRUE),
    avg_work_life_balance = mean(Work_Life_Balance_Score, na.rm = TRUE),
    avg_mental_health_status = mean(as.numeric(Mental_Health_Status), na.rm = TRUE),  # Convert Mental Health Status to numeric
    avg_social_isolation = mean(Social_Isolation_Score, na.rm = TRUE)
  )

print(grouped_by_burnout)

# Boxplot of Hours Worked per Week by Burnout Level
ggplot(data, aes(x = Burnout_Level, y = Hours_Per_Week, fill = Burnout_Level)) +
  geom_boxplot() +
  labs(title = "Comparison of Hours Worked per Week by Burnout Level",
       x = "Burnout Level", y = "Hours Worked per Week") +
  theme_minimal()

# Boxplot of Work-Life Balance Score by Burnout Level
ggplot(data, aes(x = Burnout_Level, y = Work_Life_Balance_Score, fill = Burnout_Level)) +
  geom_boxplot() +
  labs(title = "Comparison of Work-Life Balance by Burnout Level",
       x = "Burnout Level", y = "Work-Life Balance Score") +
  theme_minimal()

# Create a binary variable for whether the individual has physical health issues
data$Has_Physical_Health_Issues <- ifelse(data$Physical_Health_Issues != "None", 1, 0)

# Grouped summary statistics by Physical Health Issues (Yes/No)
grouped_by_physical_health <- data %>%
  group_by(Has_Physical_Health_Issues) %>%
  summarise(
    avg_hours_per_week = mean(Hours_Per_Week, na.rm = TRUE),
    avg_work_life_balance = mean(Work_Life_Balance_Score, na.rm = TRUE),
    avg_burnout_level = mean(as.numeric(Burnout_Level), na.rm = TRUE),
    avg_mental_health_status = mean(as.numeric(Mental_Health_Status), na.rm = TRUE)
  )


print(grouped_by_physical_health)

# Boxplot of Hours Worked per Week by Physical Health Issues
ggplot(data, aes(x = factor(Has_Physical_Health_Issues), y = Hours_Per_Week, fill = factor(Has_Physical_Health_Issues))) +
  geom_boxplot() +
  labs(title = "Comparison of Hours Worked per Week by Physical Health Issues",
       x = "Has Physical Health Issues", y = "Hours Worked per Week") +
  theme_minimal()

# Boxplot of Work-Life Balance Score by Physical Health Issues
ggplot(data, aes(x = factor(Has_Physical_Health_Issues), y = Work_Life_Balance_Score, fill = factor(Has_Physical_Health_Issues))) +
  geom_boxplot() +
  labs(title = "Comparison of Work-Life Balance by Physical Health Issues",
       x = "Has Physical Health Issues", y = "Work-Life Balance Score") +
  theme_minimal()



