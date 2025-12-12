# Calculate summary statistics by Work Arrangement
#we don't have na values but just in case we use na.rm for ignor any NA values
grouped_by_work_arrangement <- data %>%
  group_by(Work_Arrangement) %>%
  summarise(
    avg_hours_per_week = mean(Hours_Per_Week, na.rm = TRUE),
    median_hours_per_week = median(Hours_Per_Week, na.rm = TRUE),
    sd_hours_per_week = sd(Hours_Per_Week, na.rm = TRUE),
    avg_work_life_balance = mean(Work_Life_Balance_Score, na.rm = TRUE),
    median_work_life_balance = median(Work_Life_Balance_Score, na.rm = TRUE),
    sd_work_life_balance = sd(Work_Life_Balance_Score, na.rm = TRUE),
    avg_social_isolation = mean(Social_Isolation_Score, na.rm = TRUE),
    median_social_isolation = median(Social_Isolation_Score, na.rm = TRUE),
    sd_social_isolation = sd(Social_Isolation_Score, na.rm = TRUE)
  )


print(grouped_by_work_arrangement)

# Boxplot of Hours Worked per Week by Work Arrangement
ggplot(data, aes(x = Work_Arrangement, y = Hours_Per_Week, fill = Work_Arrangement)) +
  geom_boxplot() +
  labs(title = "Comparison of Hours Worked per Week by Work Arrangement",
       x = "Work Arrangement", y = "Hours Worked per Week") +
  theme_minimal()

# Boxplot of Work-Life Balance by Work Arrangement
ggplot(data, aes(x = Work_Arrangement, y = Work_Life_Balance_Score, fill = Work_Arrangement)) +
  geom_boxplot() +
  labs(title = "Comparison of Work-Life Balance by Work Arrangement",
       x = "Work Arrangement", y = "Work-Life Balance Score") +
  theme_minimal()

# Summary statistics by Industry
grouped_by_industry <- data %>%
  group_by(Industry) %>%
  summarise(
    avg_hours_per_week = mean(Hours_Per_Week, na.rm = TRUE),
    avg_work_life_balance = mean(Work_Life_Balance_Score, na.rm = TRUE),
    avg_social_isolation = mean(Social_Isolation_Score, na.rm = TRUE)
  )

# Display the grouped summary statistics by Industry
print(grouped_by_industry)


# Boxplot of Hours Worked per Week by Burnout Level
ggplot(data, aes(x = Burnout_Level, y = Hours_Per_Week, fill = Burnout_Level)) +
  geom_boxplot() +
  labs(title = "Comparison of Hours Worked per Week by Burnout Level",
       x = "Burnout Level", y = "Hours Worked per Week") +
  theme_minimal()

# Perform ANOVA to test if Hours Worked differ by Work Arrangement
anova_result <- aov(Hours_Per_Week ~ Work_Arrangement, data = data)


summary(anova_result)



