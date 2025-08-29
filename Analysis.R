install.packages("dplyr")
library(dplyr)
data=read.csv("heart_disease.csv")
#view column names
names(data)
#structure of data
str(data)
#preview first few rows
head(data)

#check null values
sum(is.na(data))
#Count missing values per column
colSums(is.na(data))
#check duplicates
sum(duplicated(data))
#summary of data
summary(data)
#rows of null values
sum(!complete.cases(data))
#replace all missing value with mean
data$Age[is.na(data$Age)] <- median(data$Age, na.rm = TRUE)
data$Blood.Pressure[is.na(data$Blood.Pressure)] <- median(data$Blood.Pressure, na.rm = TRUE)
data$Cholesterol.Level[is.na(data$Cholesterol.Level)] <- median(data$Cholesterol.Level, na.rm = TRUE)
data$BMI[is.na(data$BMI)] <- median(data$BMI, na.rm = TRUE)
data$Sleep.Hours[is.na(data$Sleep.Hours)] <- median(data$Sleep.Hours, na.rm = TRUE)
data$Fasting.Blood.Sugar[is.na(data$Fasting.Blood.Sugar)] <- median(data$Fasting.Blood.Sugar, na.rm = TRUE)
data$Triglyceride.Level[is.na(data$Triglyceride.Level)] <- median(data$Triglyceride.Level, na.rm = TRUE)
data$CRP.Level[is.na(data$CRP.Level)] <- median(data$CRP.Level, na.rm = TRUE)
data$Homocysteine.Level[is.na(data$Homocysteine.Level)] <- median(data$Homocysteine.Level, na.rm = TRUE)
colSums(is.na(data))

#1.count of patients by gender
data %>%
  group_by(Gender) %>%
  summarise(count = n())
#2.What is the distribution of patients across cholesterol levels?
data %>%
  group_by(Heart.Disease.Status) %>%
  summarise(
    min_chol = min(Cholesterol.Level),
    max_chol = max(Cholesterol.Level),
    mean_chol = mean(Cholesterol.Level))
#3.What is the average blood pressure for those with and without diabetes?
data %>%
  group_by(Heart.Disease.Status,Diabetes) %>%
  summarise(avg_bp = mean(Blood.Pressure))
#4.What is the average sleep hours by stress level?          
data %>%
  group_by(Heart.Disease.Status,Stress.Level) %>%
  summarise(avg_sleep = mean(Sleep.Hours))
#5.Show top 5 patients with highest CRP level?
data %>%
  filter(Heart.Disease.Status == "Yes") %>%
  arrange(desc(CRP.Level)) %>%
  select(Age, Gender, CRP.Level, Blood.Pressure, Cholesterol.Level, BMI, Smoking, Diabetes) %>%
  slice_head(n = 5)
#6.Proportion of heart disease (target) for each gender?
data %>%
  group_by(Gender, Heart.Disease.Status) %>%
  summarise(count = n()) %>%
  group_by(Gender) %>%
  mutate(proportion = count / sum(count))
#7.Top 3 youngest patients with heart disease 
data %>%
  filter(Heart.Disease.Status == "Yes") %>%
  arrange(Age) %>%
  select(Age, Gender, Blood.Pressure, Cholesterol.Level, BMI, Smoking, Diabetes, Stress.Level) %>%
  slice_head(n = 3)
#8.compare Average BMI Between Smokers and Non-Smokers
data %>%
  group_by(Heart.Disease.Status,Smoking) %>%
  summarise(
    avg_bmi = mean(BMI),
    count = n())

#9.Average sleep hour by Age group?
data$Age_Group <- cut(data$Age,
                      breaks = c(0, 30, 45, 60, Inf),
                      labels = c("18-30", "31-45", "46-60", "60+"),
                      right = FALSE)
data %>%
  group_by(Heart.Disease.Status,Age_Group) %>%
  summarise(avg_sleep = mean(Sleep.Hours))


#10.How many people have heart disease at each level of alcohol consumption?
install.packages('tidyr')
library(tidyr)

data %>%
  filter(Alcohol.Consumption!= "") %>%  
  group_by(Alcohol.Consumption, Heart.Disease.Status) %>%
  summarise(count = n(), .groups = "drop") %>%
  tidyr::pivot_wider(names_from = Heart.Disease.Status, values_from = count, values_fill = 0) %>%
  mutate(Total = Yes + No)

