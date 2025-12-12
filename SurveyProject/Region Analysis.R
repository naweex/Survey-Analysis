grouped_by_region <- data %>%
  group_by(Region) %>%
  summarise(
    avg_hours_per_week = mean(Hours_Per_Week, na.rm = TRUE),
    median_hours_per_week = median(Hours_Per_Week, na.rm = TRUE),
    avg_work_life_balance = mean(Work_Life_Balance_Score, na.rm = TRUE),
    avg_burnout_level = mean(as.numeric(Burnout_Level), na.rm = TRUE),  # Convert Burnout_Level to numeric
    avg_social_isolation = mean(Social_Isolation_Score, na.rm = TRUE)
  )

print(grouped_by_region)

# Bar plot of average Work-Life Balance by Region
ggplot(grouped_by_region, aes(x = Region, y = avg_work_life_balance, fill = Region)) +
  geom_bar(stat = "identity") +
  labs(title = "Average Work-Life Balance by Region",
       x = "Region", y = "Average Work-Life Balance Score") +
  theme_minimal()

# Violin plot of Hours Worked by Region
ggplot(data, aes(x = Region, y = Hours_Per_Week, fill = Region)) +
  geom_violin(trim = FALSE) +
  labs(title = "Hours Worked per Week by Region",
       x = "Region", y = "Hours Worked per Week") +
  theme_minimal()


# Stacked bar plot of Burnout Level by Region
ggplot(data, aes(x = Region, fill = Burnout_Level)) +
  geom_bar(position = "fill") +
  labs(title = "Burnout Level Distribution by Region",
       x = "Region", y = "Proportion") +
  scale_y_continuous(labels = scales::percent) +
  theme_minimal()


# Perform ANOVA to test if Work-Life Balance differs by Region
anova_result_region_wlb <- aov(Work_Life_Balance_Score ~ Region, data = data)


summary(anova_result_region_wlb)

# Perform ANOVA to test if Hours Worked differs by Region
anova_result_region_hours <- aov(Hours_Per_Week ~ Region, data = data)


summary(anova_result_region_hours)


# Perform Tukey's HSD test if ANOVA is significant for Work-Life Balance
tukey_result_region_wlb <- TukeyHSD(anova_result_region_wlb)


print(tukey_result_region_wlb)

