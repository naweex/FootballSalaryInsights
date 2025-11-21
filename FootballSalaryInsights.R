library(dplyr)

football_data <- read.csv("SalaryPrediction.csv")
head(football_data)
tail(football_data)


str(football_data)


summary(football_data)

# Convert the 'Wage' column to numeric after removing commas
football_data$Wage <- as.numeric(gsub(",", "", football_data$Wage))

str(football_data)
summary(football_data)

# Calculate the mean and median of wages, age, apps, and caps
mean_wage <- mean(football_data$Wage, na.rm = TRUE)
median_wage <- median(football_data$Wage, na.rm = TRUE)
mean_age <- mean(football_data$Age, na.rm = TRUE)
median_age <- median(football_data$Age, na.rm = TRUE)

cat("Mean Wage: ", mean_wage, "\n")
cat("Median Wage: ", median_wage, "\n")
cat("Mean Age: ", mean_age, "\n")
cat("Median Age: ", median_age, "\n")


library(ggplot2)

# Plot the distribution of wages
ggplot(football_data, aes(x = Wage)) +
  geom_histogram(binwidth = 1000000, fill = "blue", color = "black", alpha = 0.7) +
  labs(title = "Distribution of Football Player Wages", x = "Wage (in millions)", y = "Frequency")

# Plot the distribution of player ages
ggplot(football_data, aes(x = Age)) +
  geom_histogram(binwidth = 1, fill = "green", color = "black", alpha = 0.7) +
  labs(title = "Distribution of Player Ages", x = "Age", y = "Frequency")

# Plot the distribution of player positions
ggplot(football_data, aes(x = Position)) +
  geom_bar(fill = "red", color = "black") +
  labs(title = "Count of Players by Position", x = "Position", y = "Count") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Select numeric columns for correlation analysis
cor_data <- football_data %>% select(Wage, Age, Apps, Caps)

# Calculate the correlation matrix
cor_matrix <- cor(cor_data, use = "complete.obs")

# Display the correlation matrix
print(cor_matrix)

# Visualize the correlation matrix
install.packages("corrplot")
library(corrplot)
corrplot(cor_matrix, method = "circle", type = "upper", tl.col = "black", tl.srt = 45)

# Calculate the average wage by position
avg_wage_by_position <- football_data %>%
  group_by(Position) %>%
  summarise(Avg_Wage = mean(Wage, na.rm = TRUE))

# Plot the average wage by position
ggplot(avg_wage_by_position, aes(x = reorder(Position, Avg_Wage), y = Avg_Wage)) +
  geom_bar(stat = "identity", fill = "purple", color = "black") +
  labs(title = "Average Wage by Position", x = "Position", y = "Average Wage") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


# Calculate the average wage by club (only the top clubs for better visualization)
top_clubs <- football_data %>%
  group_by(Club) %>%
  summarise(Avg_Wage = mean(Wage, na.rm = TRUE)) %>%
  arrange(desc(Avg_Wage)) %>%
  head(10)

# Plot the average wage by top clubs
ggplot(top_clubs, aes(x = reorder(Club, Avg_Wage), y = Avg_Wage)) +
  geom_bar(stat = "identity", fill = "orange", color = "black") +
  labs(title = "Top 10 Clubs by Average Wage", x = "Club", y = "Average Wage") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


# Save the summary data to a new CSV file
write.csv(avg_wage_by_position, "FootballSalaryInsights.csv", row.names = FALSE)
