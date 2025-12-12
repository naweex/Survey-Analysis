ListOfPackages <- c("readxl", "writexl", "openxlsx", "dplyr","tidyr","tidyverse","sqldf","readr","zoo",
                    "lubridate","DescTools","data.table","modeest","bizdays","RQuantLib",
                    "ggplot2","ggcorrplot", "tigerstats", "tm" , "syuzhet" , "wordcloud" , "corrplot" , "effects" , "performance" , "broom" , "ordinal" , "nnet" , "stringr" ,"ggmosaic")


NewPackages <- ListOfPackages[!(ListOfPackages %in% installed.packages()[,"Package"])]
if(length(NewPackages)) install.packages(NewPackages)


library(readxl)
library(writexl)
library(openxlsx)
library(dplyr)
library(tidyr)
library(tidyverse)
library(sqldf)
library(readr)
library(zoo)
library(lubridate)
library(DescTools)
library(data.table)
library(modeest)
library(bizdays)
library(RQuantLib)
library(ggplot2)
library(ggcorrplot)
library(tigerstats)
library(ggmosaic)
library(readr)
library(tm)
library(syuzhet)
library(wordcloud)
library(stringr)
library(ordinal)
library(broom)
library(performance)
library(effects)
library(nnet)
library(corrplot)

rm(ListOfPackages,NewPackages)


InputPath = "X:/R/survey-project/data"

OutputPath <- "X:/R/survey-project/working"

setwd(InputPath)

getwd()

data <- read.csv("post_pandemic_remote_work_health_impact_2025.csv")

head(data)
summary(data)
summary.default(data)

summary_statistics <- data %>%
  select(Age, Hours_Per_Week, Work_Life_Balance_Score, Social_Isolation_Score) %>%
  summary()

print(summary_statistics)

#compute the frequency distribution of each categorical variable
categorical_summary <- data %>%
  select(Gender, Region, Industry, Job_Role, Work_Arrangement, Mental_Health_Status, Burnout_Level, Physical_Health_Issues, Salary_Range) %>%
  summarise_all(~paste(table(.), collapse = "; "))

print(categorical_summary)



# Histogram for Age
ggplot(data, aes(x = Age)) +
  geom_histogram(bins = 20, fill = "skyblue", color = "black") +
  labs(title = "Age Distribution", x = "Age", y = "Frequency")

# Histogram for Hours Worked per Week
ggplot(data, aes(x = Hours_Per_Week)) +
  geom_histogram(bins = 20, fill = "lightgreen", color = "black") +
  labs(title = "Hours Worked per Week", x = "Hours per Week", y = "Frequency")

# Histogram for Work-Life Balance Score
ggplot(data, aes(x = Work_Life_Balance_Score)) +
  geom_histogram(bins = 5, fill = "lightcoral", color = "black") +
  labs(title = "Work-Life Balance Score Distribution", x = "Work-Life Balance Score", y = "Frequency")

# Bar plot for Gender
ggplot(data, aes(x = Gender)) +
  geom_bar(fill = "lightblue", color = "black") +
  labs(title = "Gender Distribution", x = "Gender", y = "Count")

# Bar plot for Region
ggplot(data, aes(x = Region)) +
  geom_bar(fill = "lightgreen", color = "black") +
  labs(title = "Region Distribution", x = "Region", y = "Count")

# Bar plot for Work Arrangement
ggplot(data, aes(x = Work_Arrangement)) +
  geom_bar(fill = "lightcoral", color = "black") +
  labs(title = "Work Arrangement Distribution", x = "Work Arrangement", y = "Count")


