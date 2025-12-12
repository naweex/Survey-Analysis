grouped_by_gender <- data %>%
  group_by(Gender) %>%
  summarise(
    avg_hours_per_week = mean(Hours_Per_Week, na.rm = TRUE),
    median_hours_per_week = median(Hours_Per_Week, na.rm = TRUE),
    avg_work_life_balance = mean(Work_Life_Balance_Score, na.rm = TRUE),
    avg_burnout_level = mean(as.numeric(Burnout_Level), na.rm = TRUE),  # Convert Burnout_Level to numeric
    avg_social_isolation = mean(Social_Isolation_Score, na.rm = TRUE)
  )

print(grouped_by_gender)

# Violin plot of Work-Life Balance by Gender
ggplot(data, aes(x = Gender, y = Work_Life_Balance_Score, fill = Gender)) +
  geom_violin(trim = FALSE) +
  labs(title = "Work-Life Balance by Gender",
       x = "Gender", y = "Work-Life Balance Score") +
  theme_minimal()

# Bar plot of average Hours Worked by Gender
ggplot(grouped_by_gender, aes(x = Gender, y = avg_hours_per_week, fill = Gender)) +
  geom_bar(stat = "identity") +
  labs(title = "Average Hours Worked by Gender",
       x = "Gender", y = "Average Hours Worked per Week") +
  theme_minimal()

# Stacked bar plot of Burnout Level by Gender
ggplot(data, aes(x = Gender, fill = Burnout_Level)) +
  geom_bar(position = "fill") +
  labs(title = "Burnout Level Distribution by Gender",
       x = "Gender", y = "Proportion") +
  scale_y_continuous(labels = scales::percent) +
  theme_minimal()
