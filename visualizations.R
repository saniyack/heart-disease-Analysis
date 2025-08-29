install.packages("ggplot2")
library(ggplot2)
#1.BMI vs Heart Disease
ggplot(data, aes(x = Heart.Disease.Status, y = BMI, fill = Heart.Disease.Status)) +
  geom_boxplot() +
  labs(title = "BMI Distribution by Heart Disease Status", x = "Heart Disease", y = "BMI") +
  theme_minimal()
#2.Sleep Hours vs heart desease
ggplot(data, aes(x = Sleep.Hours, fill = Heart.Disease.Status)) +
  geom_density(alpha = 0.5) +
  labs(title = "Sleep Hours by Heart Disease Status", x = "Sleep Hours") +
  theme_minimal()
#3.How does heart disease relate to alcohol consumption?
ggplot(data, aes(x = Alcohol.Consumption, fill = Heart.Disease.Status)) +
  geom_bar(position = "dodge") +
  scale_fill_manual(values = c("No" = "#FFDDC1", "Yes" = "#FF6F61")) +
  labs(title = "Heart Disease by Alcohol Consumption", x = "Alcohol Consumption", y = "Count")

#4.Heart desease by age group
data$Age_Group <- cut(data$Age,
                      breaks = c(0, 30, 45, 60, Inf),
                      labels = c("18-30", "31-45", "46-60", "60+"),
                      right = FALSE)
install.packages("scales")
library(scales)
data %>%
  count(Age_Group, Heart.Disease.Status) %>%
  group_by(Age_Group) %>%
  mutate(percentage = n / sum(n)) %>%
  ggplot(aes(x = Age_Group, y = percentage, color = Heart.Disease.Status, group = Heart.Disease.Status)) +
  geom_line(size = 1.2) +
  geom_point(size = 3) +
  scale_y_continuous(labels = percent_format()) +
  labs(
    title = "Proportion of Heart Disease Status Across Age Groups",
    x = "Age Group",
    y = "Percentage",
    color = "Heart Disease Status"
  ) +
  theme_minimal()

#5.Heart desease by stress level
heat_data <- data %>%
  count(Stress.Level, Heart.Disease.Status)
ggplot(heat_data, aes(x = Stress.Level, y = Heart.Disease.Status, fill = n)) +
  geom_tile(color = "white") +
  scale_fill_gradient(low = "#D6EAF8", high = "#21618C") +
  labs(title = "Heart Disease by Stress Level (Heatmap)",
       x = "Stress Level", y = "Heart Disease Status", fill = "Count") +
  theme_minimal()

