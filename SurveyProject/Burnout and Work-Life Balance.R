grouped_by_burnout <- data %>%
  group_by(Burnout_Level) %>%
  summarise(
    avg_work_life_balance = mean(Work_Life_Balance_Score, na.rm = TRUE),
    median_work_life_balance = median(Work_Life_Balance_Score, na.rm = TRUE),
    sd_work_life_balance = sd(Work_Life_Balance_Score, na.rm = TRUE)
  )

print(grouped_by_burnout)

# Boxplot of Work-Life Balance by Burnout Level
ggplot(data, aes(x = Burnout_Level, y = Work_Life_Balance_Score, fill = Burnout_Level)) +
  geom_boxplot() +
  labs(title = "Comparison of Work-Life Balance by Burnout Level",
       x = "Burnout Level", y = "Work-Life Balance Score") +
  theme_minimal()

# Perform ANOVA to test if Work-Life Balance differs by Burnout Level
anova_result <- aov(Work_Life_Balance_Score ~ Burnout_Level, data = data)


summary(anova_result)

#TukeyHSD:This function performs a post-hoc test to compare the means of all pairs of Burnout_Level categories
#It will show which specific levels of burnout have significantly different work-life balance scores
tukey_result <- TukeyHSD(anova_result)


print(tukey_result)
