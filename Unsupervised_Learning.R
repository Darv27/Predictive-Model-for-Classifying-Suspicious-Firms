#PCA

# install.packages("FactoMineR")
# install.packages("dplyr")
# install.packages("caret")
# install.packages("cluster")
# install.packages("factoextra")
# install.packages("tidyverse")

library(FactoMineR)
library(dplyr)
library(caret)
library(cluster)
library(factoextra)
library(tidyverse)

# 1. Load Data
setwd("YourPath")  #Adjust as needed
x = read.csv("Final_Audit_Dataset.csv")

# View the structure and first few rows
str(x)
head(x)
summary(x)

# Count unique values per column
sapply(x, function(col) length(unique(col)))

# 2. Prepare Data
# Save target variable
risk.label <- as.factor(x$risk)

# Remove the target variable and any non-numeric / identifier columns
# 'location_id' is a geographic ID (not a meaningful numeric feature)
x_clean <- x %>% select(-c("risk", "location_id"))

# Check for missing values
print(colSums(is.na(x_clean)))

# 3. Run PCA
pca <- prcomp(x_clean, scale. = TRUE)

# Summary: standard deviations and proportion of variance explained
summary(pca)

# Cumulative variance explained
cumulative_variance <- cumsum(pca$sdev^2 / sum(pca$sdev^2))

print(round(cumulative_variance, 4))

# 4. Feature Loadings (PC1 and PC2)
x_pca <- pca$rotation[, 1:2]
print(round(x_pca, 4))

# Top contributing features for PC1
print(sort(abs(x_pca[, "PC1"]), decreasing = TRUE)[1:5])

# Top contributing features for PC2
print(sort(abs(x_pca[, "PC2"]), decreasing = TRUE)[1:5])

# 5. Scree Plot
pr.var <- pca$sdev^2
pve     <- pr.var / sum(pr.var)

par(mfrow = c(1, 2))

# Scree graph — eigenvalues
plot(pr.var,
     xlab = "Principal Component",
     ylab = expression(paste(lambda, "_i", sep = "")),
     main = "Scree Graph (Eigenvalues)",
     type = "b", pch = 19, col = "steelblue")
abline(h = 1, col = "red", lty = 2)   # Kaiser criterion: keep PCs with eigenvalue > 1

# Proportion of variance explained + cumulative
plot(pve,
     ylim  = c(0, 1),
     type  = "b",
     pch   = 19,
     col   = "steelblue",
     xlab  = "Principal Component",
     ylab  = "Proportion of Variance Explained",
     main  = "PVE and Cumulative PVE")
lines(cumsum(pve), type = "b", pch = 17, col = "darkorange", lty = 2)
legend("right",
       legend = c("PVE", "Cumulative PVE"),
       col    = c("steelblue", "darkorange"),
       pch    = c(19, 17), lty = c(1, 2))

par(mfrow = c(1, 1))

# 6. Project Data onto Top 2 PCs
pc_scores <- as.data.frame(pca$x[, 1:2])   # each row = one firm in PC space

# 7. Elbow Method
total.wss <- numeric(10)
for (k in 1:10) {
  set.seed(42)
  total.wss[k] <- kmeans(pc_scores, centers = k, nstart = 25)$tot.withinss
}

plot(1:10, total.wss,
     type  = "b",
     pch   = 19,
     col   = "steelblue",
     xlab  = "Number of Clusters (k)",
     ylab  = "Total Within-Cluster SS",
     main  = "Elbow Method — Optimal k")
# Observe where the curve elbows that k is optimal

# 8. K-Means Clustering
k_optimal <- 3
set.seed(42)
km <- kmeans(pc_scores, centers = k_optimal, nstart = 25)

print(table(km$cluster))

# Cluster vs actual risk label cross-tabulation
print(table(Cluster = km$cluster, Risk = risk.label))

# Plot clusters
plot(pc_scores,
     col  = km$cluster,
     main = "K-Means Clustering (k=3) on PC1 & PC2",
     xlab = "PC1",
     ylab = "PC2",
     pch  = 20,
     cex  = 1.5)
points(km$centers, col = 1:3, pch = 8, cex = 3, lwd = 2)   # mark centroids
legend("topright",
       legend = paste("Cluster", 1:3),
       col    = 1:3,
       pch    = 20)

# 9. Hierarchical Clustering
dist_matrix <- dist(pc_scores, method = "euclidean")

# Complete linkage
hc.c <- hclust(dist_matrix, method = "complete")
plot(hc.c,
     main   = "Hierarchical Clustering Dendrogram (Complete Linkage)",
     xlab   = "Observations",
     ylab   = "Distance")

# Single linkage
hc.s <- hclust(dist_matrix, method = "single")
plot(hc.s,
     main   = "Hierarchical Clustering Dendrogram (Single Linkage)",
     xlab   = "Observations",
     ylab   = "Distance")

# Average linkage
hc.a <- hclust(dist_matrix, method = "average")
plot(hc.a,
     main   = "Hierarchical Clustering Dendrogram (Average Linkage)",
     xlab   = "Observations",
     ylab   = "Distance")

# 10. K-Means Without PCA (for comparison)
# Note that: Running K-Means on the full 29 features (no PCA)
set.seed(42)
km.noPCA <- kmeans(scale(x_clean), centers = k_optimal, nstart = 25)

print(table(km.noPCA$cluster)) #K-Means(no PCA) cluster sizes

cat("\nCluster vs Actual Risk Label (no PCA):\n")
print(table(Cluster = km.noPCA$cluster, Risk = risk.label))


#MCA
str(x)
head(x)
summary(x)
sapply(x, function(col) length(unique(col)))

# 2. Save Target Variable
risk.label <- as.factor(x$risk)


# 3. Factorize Naturally Categorical Columns
# These columns have only 2–7 discrete levels, so we treat them as categorical

x$score_a    <- as.factor(x$score_a)
x$score_b    <- as.factor(x$score_b)
x$score_b.1  <- as.factor(x$score_b.1)
x$score_mv   <- as.factor(x$score_mv)
x$prob       <- as.factor(x$prob)
x$prob.1     <- as.factor(x$prob.1)
x$marks         <- as.factor(x$marks)
x$money_marks   <- as.factor(x$money_marks)
x$loss_score    <- as.factor(x$loss_score)
x$history_score <- as.factor(x$history_score)
x$district_loss <- as.factor(x$district_loss)
x$loss    <- as.factor(x$loss)      
x$history <- as.factor(x$history)  
x$numbers  <- as.factor(x$numbers)  
x$risk_c   <- as.factor(x$risk_c)    
x$risk_e   <- as.factor(x$risk_e)    
x$risk_f   <- as.factor(x$risk_f)    

# sector_score: 13 unique industry-level weights, so treat as categorical
x$sector_score <- as.factor(x$sector_score)

x$location_id  <- as.factor(x$location_id) #identifier

# 4. Bin Continuous Variables
# Continuous columns are highly right-skewed, so we use quantile-based
# (equal-frequency) binning into 4 groups: Low / Medium / High / Very_High

bin_quantile <- function(col, col_name) {
  breaks <- unique(quantile(col, probs = seq(0, 1, 0.25), na.rm = TRUE))
  if (length(breaks) < 3) {
    breaks <- c(-Inf, mean(col) - sd(col), mean(col) + sd(col), Inf)
    labels <- c("Low", "Medium", "High")
  } else {
    n_bins <- length(breaks) - 1
    labels <- c("Low", "Medium", "High", "Very_High")[1:n_bins]
  }
  cut(col, breaks = breaks, labels = labels, include.lowest = TRUE)
}

x$para_a_bin       <- bin_quantile(x$para_a,       "para_a")
x$para_b_bin       <- bin_quantile(x$para_b,       "para_b")
x$money_value_bin  <- bin_quantile(x$money_value,  "money_value")
x$total_bin        <- bin_quantile(x$total,        "total")
x$inherent_risk_bin <- bin_quantile(x$inherent_risk, "inherent_risk")
x$audit_risk_bin   <- bin_quantile(x$audit_risk,   "audit_risk")

# risk_a, risk_b, risk_d: derived continuous risk scores, also bin
x$risk_a_bin <- bin_quantile(x$risk_a, "risk_a")
x$risk_b_bin <- bin_quantile(x$risk_b, "risk_b")
x$risk_d_bin <- bin_quantile(x$risk_d, "risk_d")

x$score_bin <- cut(x$score,
                   breaks = c(1.9, 2.6, 3.6, 5.3),
                   labels = c("Low", "Medium", "High"))

x$control_risk_bin <- cut(x$control_risk,
                          breaks = c(0, 1.0, 3.0, 6.0),
                          labels = c("Low", "Medium", "High"))

# 5. Build Final MCA Dataset

x_mca_full <- x %>%
  select(
    # Naturally categorical
    sector_score, location_id,
    score_a, score_b, score_b.1, score_mv,
    prob, prob.1,
    marks, money_marks, loss_score, history_score, district_loss,
    loss, history,
    numbers, risk_c, risk_e, risk_f,
    # Binned continuous
    para_a_bin, para_b_bin, money_value_bin, total_bin,
    inherent_risk_bin, audit_risk_bin,
    risk_a_bin, risk_b_bin, risk_d_bin,
    score_bin, control_risk_bin
  )

cat("MCA input shape:", nrow(x_mca_full), "rows x", ncol(x_mca_full), "columns\n")
str(x_mca_full)

# 6. Initial MCA
mca_result <- MCA(x_mca_full, graph = FALSE)

# Factor map
plot.MCA(mca_result,
         invisible = "ind",
         cex       = 0.6,
         col.var   = "blue",
         title     = "MCA Factor Map — All Variables")

# Summary of MCA
summary(mca_result)

# Scree plot
fviz_screeplot(mca_result,
               addlabels = TRUE,
               ylim      = c(0, 20),
               main      = "MCA Scree Plot — All Variables")

# 7. Adjuested MCA

x_mca_adj <- x_mca_full %>% select(-location_id)

mca_result_adj <- MCA(x_mca_adj, graph = FALSE)

plot.MCA(mca_result_adj,
         invisible = "ind",
         cex       = 0.6,
         col.var   = "darkblue",
         title     = "MCA Factor Map — Adjusted (no location_id)")

summary(mca_result_adj)

fviz_screeplot(mca_result_adj,
               addlabels = TRUE,
               ylim      = c(0, 20),
               main      = "MCA Scree Plot — Adjusted")

# 8. Extract Coordinates For Dim 1 & 2
x_mca_coords <- mca_result_adj$var$coord[, 1:2]
cat("\nVariable category coordinates on Dim 1 & 2:\n")
print(round(x_mca_coords, 4))

# Top contributing categories per dimension
contrib1 <- mca_result_adj$var$contrib[, 1] #Top 10 categories contributing to Dim 1
print(sort(contrib1, decreasing = TRUE)[1:10])

contrib2 <- mca_result_adj$var$contrib[, 2] ##Top 10 categories contributing to Dim 2
print(sort(contrib2, decreasing = TRUE)[1:10])

# 9. Elbow Method
total.wss <- numeric(15)
for (k in 1:15) {
  set.seed(42)
  total.wss[k] <- kmeans(x_mca_coords, centers = k, nstart = 20)$tot.withinss
}

plot(1:15, total.wss,
     type = "b", pch = 19, col = "steelblue",
     xlab = "Number of Clusters (k)",
     ylab = "Within Groups Sum of Squares",
     main = "Elbow Method — Optimal k for MCA Coordinates")

# 10. K-Means on MCA Coordinate
# Adjust k below based on the elbow plot observation
k_optimal <- 3   # change after inspecting elbow plot

set.seed(42)
km_mca <- kmeans(x_mca_coords, centers = k_optimal, nstart = 20)

print(table(km_mca$cluster)) #K-Means cluster sizes

# Plot
plot(x_mca_coords,
     col  = km_mca$cluster,
     main = paste0("K-Means on MCA Coordinates (k=", k_optimal, ")"),
     xlab = "Dimension 1",
     ylab = "Dimension 2",
     pch  = 20, cex = 1.8)
points(km_mca$centers, col = 1:k_optimal, pch = 8, cex = 3, lwd = 2)
legend("topright",
       legend = paste("Cluster", 1:k_optimal),
       col    = 1:k_optimal, pch = 20)

# 11. Hierarchical Clustering on MCA Coordinate
dist_mca <- dist(x_mca_coords, method = "euclidean")

# Complete linkage
hc_mca.c <- hclust(dist_mca, method = "complete")
plot(hc_mca.c,
     main   = "Hierarchical Clustering Dendrogram (Complete Linkage) — MCA",
     xlab   = "Variable Categories",
     ylab   = "Distance",)

# Single linkage
hc_mca.s <- hclust(dist_mca, method = "single")
plot(hc_mca.s,
     main   = "Hierarchical Clustering Dendrogram (Single Linkage) — MCA",
     xlab   = "Variable Categories",
     ylab   = "Distance")

# Average linkage
hc_mca.a <- hclust(dist_mca, method = "average")
plot(hc_mca.a,
     main   = "Hierarchical Clustering Dendrogram (Average Linkage) — MCA",
     xlab   = "Variable Categories",
     ylab   = "Distance")

# 13. K-Means on AUDIT_RISK

# Save full x with original continuous columns for this part
x_orig <- read.csv("Final_Audit_Dataset.csv")

# Use audit_risk as the single continuous clustering variable
X_audit <- data.frame(audit_risk = x_orig$audit_risk)

# Elbow method
set.seed(123)
total.wss2 <- numeric(15)
for (k in 1:15) {
  total.wss2[k] <- kmeans(X_audit, centers = k, nstart = 25)$tot.withinss
}
plot(1:15, total.wss2,
     type = "b", pch = 19, col = "steelblue",
     xlab = "Number of Clusters",
     ylab = "Within Groups Sum of Squares",
     main = "Elbow Method — audit_risk Clustering")

# K-means with k=4 on audit_risk alone
set.seed(123)
km_audit <- kmeans(X_audit, centers = 4, nstart = 25)
x_orig$cluster <- as.factor(km_audit$cluster)

ggplot(x_orig, aes(x = audit_risk, y = cluster, colour = cluster)) +
  geom_jitter(width = 0.2, height = 0.15, alpha = 0.5) +
  scale_colour_manual(values = rainbow(4)) +
  labs(title  = "K-Means Clustering of Audit Risk (k=4)",
       x      = "Audit Risk Score",
       y      = "Cluster Assignment",
       colour = "Cluster") +
  theme_minimal() +
  theme(legend.position = "bottom")

# K-means with k=2, compare against binary risk label
set.seed(123)
km_audit2 <- kmeans(X_audit, centers = 2, nstart = 25)
x_orig$cluster2 <- as.factor(km_audit2$cluster)

# Cross-tab: does audit_risk magnitude align with suspicious/not-suspicious?
print(table(Cluster = x_orig$cluster2, Risk = x_orig$risk)) #cluster vs actual risk label

ggplot(x_orig, aes(x = audit_risk, y = cluster2, colour = cluster2)) +
  geom_jitter(width = 0.2, height = 0.15, alpha = 0.5) +
  scale_colour_manual(values = c("#00AFBB", "#FC4E07"),
                      labels = c("Cluster 1", "Cluster 2")) +
  labs(title  = "K-Means Clustering of Audit Risk (k=2) vs Risk Label",
       x      = "Audit Risk Score",
       y      = "Cluster Assignment",
       colour = "Cluster") +
  theme_minimal() +
  theme(legend.position = "bottom")