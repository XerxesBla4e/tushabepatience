lms_data <- data.frame(
  student_id = paste0("S", sprintf("%03d", 1:100)),
  login_frequency = sample(5:80, 100, replace = TRUE),
  assignment_scores = sample(30:100, 100, replace = TRUE),
  quiz_scores = sample(25:100, 100, replace = TRUE)
)
head(lms_data)
attendance_data <- data.frame(
  student_id = paste0("S", sprintf("%03d", 1:100)),
  attendance_percentage = sample(40:100, 100, replace = TRUE)
)
head(attendance_data)
exam_data <- data.frame(
  student_id = paste0("S", sprintf("%03d", 1:100)),
  midterm_score = sample(25:100, 100, replace = TRUE),
  final_exam_score = sample(20:100, 100, replace = TRUE)
)

head(exam_data)

library(dplyr)
student_data <- lms_data %>%
  left_join(attendance_data, by = "student_id") %>%
  left_join(exam_data, by = "student_id")
head(student_data)
student_data <- student_data %>%
  mutate(
    final_grade = 0.3 * assignment_scores +
      0.2 * quiz_scores +
      0.2 * midterm_score +
      0.3 * final_exam_score,
    at_risk = ifelse(final_grade < 50, "Yes", "No")
  )

View(student_data)

# Check missing values
colSums(is.na(student_data))

# Replace missing numeric values with median
student_data <- student_data %>%
  mutate(across(where(is.numeric), ~ ifelse(is.na(.), median(., na.rm = TRUE), .)))

# Predict on test data
test_data$predicted_prob <- predict(model, test_data, type = "response")


install.packages("ggplot2")
library(ggplot2)

# Distribution of final grades
ggplot(student_data, aes(x = final_grade)) +
  geom_histogram(bins = 10, fill = "steelblue") +
  labs(title = "Distribution of Student Final Grades")
ggplot(student_data, aes(x = attendance_percentage, y = final_grade)) +
  geom_point() +
  geom_smooth(method = "lm") +
  labs(title = "Attendance vs Academic Performance")

# Create engagement score
student_data <- student_data %>%
  mutate(engagement_score = login_frequency + assignment_scores + quiz_scores)
head(student_data)
set.seed(123)
train_index <- sample(1:nrow(student_data), 0.7 * nrow(student_data))
train_data <- student_data[train_index, ]
test_data <- student_data[-train_index, ]

# Convert outcome to binary (1 = At Risk, 0 = Not At Risk)
train_data$at_risk <- ifelse(train_data$final_grade < 50, 1, 0)
model <- glm(at_risk ~ attendance_percentage + engagement_score + midterm_score,
             data = train_data,
             family = "binomial")
summary(model)

# Predict on test data
test_data$predicted_prob <- predict(model, test_data, type = "response")
# Classify students
test_data$prediction <- ifelse(test_data$predicted_prob > 0.2, 1, 0)

# Confusion matrix
table(test_data$prediction, test_data$at_risk)

test_data$prediction <- ifelse(test_data$predicted_prob > 0.2, 1, 0)
table(test_data$prediction, test_data$at_risk)

# Risk distribution
ggplot(test_data, aes(x = factor(prediction))) +
  geom_bar(fill = "tomato") +
  labs(title = "Predicted At-Risk Students",
       x = "Risk Category", 
       y = "Number of Students")


