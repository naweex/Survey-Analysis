#A value closer to 1 means a strong positive relationship
#A value closer to -1 means a strong negative relationship
#A value near 0 indicates little to no linear relationship
numeric_data <- data %>%
  select(Age, Hours_Per_Week, Work_Life_Balance_Score, Social_Isolation_Score)

correlation_matrix <- cor(numeric_data, use = "complete.obs")

print(correlation_matrix)

# Plot the correlation matrix as a heatmap
corrplot(correlation_matrix, method = "circle", type = "upper", 
         tl.col = "black", tl.srt = 45, addCoef.col = "black")


