grouped_by_salary <- data %>%
  group_by(Salary_Range) %>%
  summarise(
    avg_work_life_balance = mean(Work_Life_Balance_Score, na.rm = TRUE),
    median_work_life_balance = median(Work_Life_Balance_Score, na.rm = TRUE),
    sd_work_life_balance = sd(Work_Life_Balance_Score, na.rm = TRUE)
  )

print(grouped_by_salary)

# Boxplot of Work-Life Balance by Salary Range
ggplot(data, aes(x = Salary_Range, y = Work_Life_Balance_Score, fill = Salary_Range)) +
  geom_boxplot() +
  labs(title = "Comparison of Work-Life Balance by Salary Range",
       x = "Salary Range", y = "Work-Life Balance Score") +
  theme_minimal()

# Perform ANOVA to test if Work-Life Balance differs by Salary Range
anova_result_salary <- aov(Work_Life_Balance_Score ~ Salary_Range, data = data)

summary(anova_result_salary)

tukey_result_salary <- TukeyHSD(anova_result_salary)

print(tukey_result_salary)
