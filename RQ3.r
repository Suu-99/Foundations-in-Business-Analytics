# 1.SETUP & DATA LOADING

# Load all required packages
library(tidyverse)
library(readxl)
library(cluster)
library(factoextra)
library(gridExtra)

# Load the data
bank_data <- read_excel("~/Downloads/Bank Full.xlsx")

# Initial exploration
cat("=== DATA OVERVIEW ===\n")
glimpse(bank_data)
cat("\nDataset Dimensions:", dim(bank_data))
cat("\nMissing values:", sum(is.na(bank_data)))

# 2.DATA PREPROCESSING

# Data cleaning and feature engineering
bank_clean <- bank_data %>%
  mutate(
# Convert data types
across(c(age, balance, day, duration, campaign, pdays, previous), as.numeric),
across(c(job, marital, education, default, housing, loan, contact, month, poutcome, y), as.factor),
    
# Create target variable
subscribed = ifelse(y == "yes", 1, 0),
    
# Create engagement features
contacted_before = ifelse(pdays == -1, 0, 1),
high_balance = ifelse(balance > median(balance, na.rm = TRUE), 1, 0)
) %>%
filter(complete.cases(.))

cat("=== CLEANED DATA SUMMARY ===\n")
summary(bank_clean)
cat("\nSubscription rate:", mean(bank_clean$subscribed))

# 3.CLUSTERING ANALYSIS

# Prepare clustering variables
clustering_vars <- bank_clean %>%
  select(balance, previous, pdays, housing, loan, poutcome) %>%
  mutate(
    housing_binary = ifelse(housing == "yes", 1, 0),
    loan_binary = ifelse(loan == "yes", 1, 0),
    poutcome_success = ifelse(poutcome == "success", 1, 0),
    poutcome_failure = ifelse(poutcome == "failure", 1, 0)
  ) %>%
  select(-housing, -loan, -poutcome)

# Standardize the data
clustering_scaled <- clustering_vars %>%
  mutate(across(where(is.numeric), scale)) %>%
  na.omit()

# Determine optimal clusters
set.seed(123)
cat("=== CLUSTER OPTIMIZATION ===\n")

# Elbow method
p1 <- fviz_nbclust(clustering_scaled, kmeans, method = "wss") + 
  ggtitle("Elbow Method")

# Silhouette method  
p2 <- fviz_nbclust(clustering_scaled, kmeans, method = "silhouette") + 
  ggtitle("Silhouette Method")

grid.arrange(p1, p2, ncol = 2)

# Perform clustering (assuming k=4 based on plots)
k <- 4
kmeans_result <- kmeans(clustering_scaled, centers = k, nstart = 25)
bank_clean$cluster <- as.factor(kmeans_result$cluster)

cat("Cluster sizes:\n")
print(table(bank_clean$cluster))

# 4.CLUSTER PROFILING & ANALYSIS

# Comprehensive cluster profiles
cluster_profiles <- bank_clean %>%
  group_by(cluster) %>%
  summarise(
    n_customers = n(),
    proportion = round(n() / nrow(bank_clean), 3),
    
    # Subscription metrics
    subscription_rate = round(mean(subscribed), 3),
    total_subscribers = sum(subscribed),
    
    # Financial metrics
    avg_balance = round(mean(balance), 2),
    median_balance = round(median(balance), 2),
    pct_high_balance = round(mean(high_balance), 3),
    
    # Engagement metrics
    avg_previous_contacts = round(mean(previous), 2),
    avg_campaign_contacts = round(mean(campaign), 2),
    pct_contacted_before = round(mean(contacted_before), 3),
    
    # Loan metrics
    pct_housing_loan = round(mean(ifelse(housing == "yes", 1, 0)), 3),
    pct_personal_loan = round(mean(ifelse(loan == "yes", 1, 0)), 3),
    
    # Previous campaign success
    pct_previous_success = round(mean(ifelse(poutcome == "success", 1, 0)), 3)
  ) %>%
  arrange(desc(subscription_rate))

print("=== CLUSTER PROFILES ===")
print(cluster_profiles, n = Inf)

# 5. ADVANCED VISUALIZATIONS

# Cluster visualization
p_cluster <- fviz_cluster(kmeans_result, data = clustering_scaled,
                          palette = "Set2", geom = "point",
                          ggtheme = theme_minimal()) +
  ggtitle("Customer Cluster Visualization")

# Subscription analysis by cluster
p_subscription <- ggplot(cluster_profiles, 
                         aes(x = reorder(cluster, -subscription_rate), 
                             y = subscription_rate, 
                             fill = subscription_rate)) +
  geom_col(alpha = 0.8) +
  geom_text(aes(label = scales::percent(subscription_rate)), 
            vjust = -0.5, size = 4) +
  scale_fill_gradient(low = "red", high = "darkgreen") +
  labs(title = "Subscription Rate by Cluster",
       x = "Cluster", y = "Subscription Rate") +
  theme_minimal() +
  theme(legend.position = "none")

# Financial profile by cluster
p_balance <- ggplot(bank_clean, 
                    aes(x = cluster, y = balance, fill = cluster)) +
  geom_boxplot(alpha = 0.7) +
  labs(title = "Balance Distribution by Cluster",
       x = "Cluster", y = "Average Balance (€)") +
  theme_minimal() +
  theme(legend.position = "none")

# Campaign engagement by cluster
p_engagement <- ggplot(bank_clean, 
                       aes(x = cluster, y = previous, fill = cluster)) +
  geom_boxplot(alpha = 0.7) +
  labs(title = "Previous Campaign Engagement by Cluster",
       x = "Cluster", y = "Number of Previous Contacts") +
  theme_minimal() +
  theme(legend.position = "none")

# Arrange all plots
grid.arrange(p_cluster, p_subscription, p_balance, p_engagement, 
             ncol = 2, nrow = 2)

# 6. BUSINESS INTELLIGENCE & RECOMMENDATIONS

# Generate strategic insights
cat("=== BUSINESS INTELLIGENCE REPORT ===\n\n")

for(i in 1:nrow(cluster_profiles)) {
  cluster_info <- cluster_profiles[i,]
  
  cat(sprintf("CLUSTER %s: %s customers (%.1f%% of total)\n",
              cluster_info$cluster, cluster_info$n_customers, 
              cluster_info$proportion * 100))
  
  cat(sprintf("  • Subscription Rate: %.1f%%\n", 
              cluster_info$subscription_rate * 100))
  cat(sprintf("  • Average Balance: €%.0f\n", 
              cluster_info$avg_balance))
  cat(sprintf("  • Housing Loan: %.1f%%\n", 
              cluster_info$pct_housing_loan * 100))
  cat(sprintf("  • Previous Campaign Success: %.1f%%\n\n", 
              cluster_info$pct_previous_success * 100))
}

# Strategic recommendations
cat("=== STRATEGIC RECOMMENDATIONS ===\n\n")

high_value_clusters <- cluster_profiles %>% 
  filter(subscription_rate > mean(subscription_rate))

cat(sprintf("Focus on Cluster(s) %s for maximum ROI\n",
            paste(high_value_clusters$cluster, collapse = ", ")))

cat("\nTargeted Strategies:\n")
cat("• High-Value Clusters: Premium offers, relationship management\n")
cat("• Medium-Value: Educational content, trust-building campaigns\n")  
cat("• Low-Value: Cost-reduction, reactivation campaigns\n")

# 7. EXPORT RESULTS

# Save all results
write.csv(bank_clean, "bank_data_analyzed.csv", row.names = FALSE)
write.csv(cluster_profiles, "cluster_analysis_results.csv", row.names = FALSE)

# Save visualizations
ggsave("cluster_visualization.png", p_cluster, width = 10, height = 8)
ggsave("subscription_analysis.png", p_subscription, width = 10, height = 6)

# Save workspace
save.image("business_analytics_project.RData")

cat("=== ANALYSIS COMPLETE ===\n")
cat("✓ Data analyzed and clustered\n")  
cat("✓ Customer profiles generated\n")
cat("✓ Strategic recommendations prepared\n")
cat("✓ Files exported for reporting\n")
