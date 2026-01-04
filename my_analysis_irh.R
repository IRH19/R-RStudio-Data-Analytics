# =============================
# Member: IFTIAK RUMMAN HOSSAIN (TP079294)
# Hypothesis: Customers who spend more per transaction tend to give higher product ratings.
# Objective: To investigate the impact of spending per transaction on customer satisfaction.
# =============================

library(ggplot2)
library(dplyr)
library(gridExtra)
library(rpart)
library(rpart.plot)
library(ggcorrplot)


irh_data <- read.csv("retail_data.csv")

irh_data <- irh_data %>%
  mutate(Spending_Per_Transaction = Total_Amount / Total_Purchases)

irh_data <- irh_data[, c("Spending_Per_Transaction", "Ratings", "Income", "Payment_Method", "City", "Customer_Segment")]

irh_data$Ratings <- factor(irh_data$Ratings,
                           levels = c("Bad", "Average", "Good", "Excellent", "High"),
                           labels = c(1, 2, 3, 4, 5))
irh_data$Ratings <- as.numeric(as.character(irh_data$Ratings))

irh_data <- na.omit(irh_data)

str(irh_data)
summary(irh_data)

summary(irh_data$Spending_Per_Transaction)
summary(irh_data$Ratings)

ggplot(irh_data, aes(x = Spending_Per_Transaction)) +
  geom_histogram(binwidth = 25, fill = "skyblue", color = "black") +
  ggtitle("Distribution of Spending Per Transaction") +
  xlab("Spending Per Transaction (RM)") +
  ylab("Number of Customers")

ggplot(irh_data, aes(y = Spending_Per_Transaction)) +
  geom_boxplot(fill = "orange", color = "darkred") +
  ggtitle("Boxplot of Spending Per Transaction") +
  ylab("Spending Per Transaction (RM)")

summary_rating_spending <- irh_data %>%
  group_by(Ratings) %>%
  summarise(
    Average_Spending = mean(Spending_Per_Transaction),
    Median_Spending = median(Spending_Per_Transaction),
    Customer_Count = n()
  )

print(summary_rating_spending)


ggplot(irh_data, aes(x = Spending_Per_Transaction, y = Ratings)) +
  geom_point(alpha = 0.3, color = "blue") +
  geom_smooth(method = "lm", se = FALSE, color = "red") +
  ggtitle("Scatterplot: Spending vs Ratings") +
  xlab("Spending Per Transaction (RM)") +
  ylab("Customer Rating (1 to 5)")


ggplot(irh_data, aes(x = as.factor(Ratings), y = Spending_Per_Transaction)) +
  geom_boxplot(fill = "lightgreen", color = "darkgreen") +
  ggtitle("Boxplot: Spending by Ratings") +
  xlab("Customer Rating (1 to 5)") +
  ylab("Spending Per Transaction (RM)")


irh_data$Spending_Bin <- cut(irh_data$Spending_Per_Transaction,
                             breaks = c(0, 100, 200, 300, 400, 500),
                             labels = c("0–100", "101–200", "201–300", "301–400", "401–500"))

heatmap_spending <- irh_data %>%
  group_by(Spending_Bin, Ratings) %>%
  summarise(Frequency = n())

ggplot(heatmap_spending, aes(x = Spending_Bin, y = as.factor(Ratings), fill = Frequency)) +
  geom_tile(color = "white") +
  scale_fill_gradient(low = "lightyellow", high = "red") +
  ggtitle("Heatmap: Frequency of Ratings by Spending Bin") +
  xlab("Spending Per Transaction (RM Range)") +
  ylab("Customer Rating")


linear_model <- lm(Ratings ~ Spending_Per_Transaction, data = irh_data)
summary(linear_model)


ggplot(irh_data, aes(x = Spending_Per_Transaction, y = Ratings)) +
  geom_point(alpha = 0.3, color = "blue") +
  geom_smooth(method = "lm", se = FALSE, color = "red") +
  ggtitle("Linear Regression: Spending vs Ratings") +
  xlab("Spending Per Transaction (RM)") +
  ylab("Customer Ratings (1 to 5)")

irh_data$Spending_Group <- cut(irh_data$Spending_Per_Transaction,
                               breaks = c(0, 100, 200, 300, 400, 500),
                               labels = c("0–100", "101–200", "201–300", "301–400", "401–500"))

anova_result <- aov(Ratings ~ Spending_Group, data = irh_data)
summary(anova_result)

tree_model <- rpart(Ratings ~ Spending_Per_Transaction, data = irh_data, method = "anova")
rpart.plot(tree_model, main = "Decision Tree: Predicting Ratings from Spending")
print(tree_model)
summary(tree_model)


cat("Prescriptive Insight:\n")

if (summary(irh_data$Ratings)[["Min."]] == 5 &&
    summary(irh_data$Ratings)[["Max."]] == 5) {
  cat("All customers gave the maximum rating (5 out of 5), regardless of how much they spent per transaction.\n")
  cat("This indicates high overall customer satisfaction, but also implies that the rating metric may lack discrimination or variation.\n")
  cat("No meaningful relationship exists between spending behavior and rating behavior in this dataset.\n")
} else {
  cat("Variation in customer ratings was observed. Proceed to identify spending thresholds correlated with higher or lower ratings.\n")
}


numeric_data <- irh_data %>%
  select_if(is.numeric)

cor_matrix <- round(cor(numeric_data), 2)
print(cor_matrix)

ggcorrplot::ggcorrplot(cor_matrix, lab = TRUE, title = "Correlation Matrix (Numeric Features)")


set.seed(42)
cluster_data <- irh_data %>% select(Spending_Per_Transaction)
kmeans_result <- kmeans(cluster_data, centers = 3)

irh_data$Spending_Cluster <- as.factor(kmeans_result$cluster)


ggplot(irh_data, aes(x = Spending_Per_Transaction, fill = Spending_Cluster)) +
  geom_histogram(binwidth = 25, color = "black") +
  ggtitle("Customer Segmentation Based on Spending") +
  xlab("Spending Per Transaction (RM)") +
  ylab("Number of Customers")


cluster_summary <- irh_data %>%
  group_by(Spending_Cluster) %>%
  summarise(
    Avg_Spending = mean(Spending_Per_Transaction),
    Count = n()
  )

print(cluster_summary)


write.csv(irh_data, "cleaned_data_irh.csv", row.names = FALSE)

write.csv(summary_rating_spending, "summary_by_rating.csv", row.names = FALSE)
write.csv(cluster_summary, "cluster_summary.csv", row.names = FALSE)
