### --- Data Downloading ---

# Define data set URL (zip folder)
zip_url <- "https://archive.ics.uci.edu/static/public/475/audit+data.zip"

# Define local file name (save to current R project folder)
loc_file <- "audit_data.zip"

# Check if file already exists locally
if(!file.exists(loc_file)){
  
  message("File not found. Downloading now")
  
  # Download the ZIP file 
  download.file(zip_url, destfile = loc_file, mode = "wb")
}else{
  
  message("File already exists. Skipping download.")
}

# List files inside the ZIP to confirm paths
files_in_zip <- unzip(loc_file, list = TRUE)$Name
print(files_in_zip)



### --- Installing and loading essential libraries ---
packages <- c("dplyr", "ggplot2", "caret", "pheatmap")

for (pkg in packages) {
  if (!(pkg %in% rownames(installed.packages()))) {
    
    message(pkg, " is NOT installed. Installing now...")
    install.packages(pkg)
    
  } else {
    
    message(pkg, " is already installed. Skipping installation.")
    
  }
  
  library(pkg, character.only = TRUE)
  message(pkg, " loaded successfully.\n")
}



### --- Data Understanding ---

## -- Data Cleaning --

# Read the specific file from the saved zip
risk_data <- read.csv(unz(loc_file, "audit_data/audit_risk.csv"))
trial_data <- read.csv(unz(loc_file, "audit_data/trial.csv"))

#OR, if the UCI Machine Learning Repository website is down use this read.csv method

# risk_data <- read.csv(r"(Your Directory)")
# trial_data <- read.csv(r"(Your Directory)")

# Display the number of Rows and Columns
dim(risk_data)
dim(trial_data)

# Show the names of each Features/Columns 
names(risk_data)

# Renaming Features/Columns in 'risk_data'
names(risk_data)[18] <- "Risk_E"
names(risk_data)[20] <- "PROB.1"

# Double confirm the changes for names of each Features/Columns in 'risk_data' 
names(risk_data)

# Show the names of each Features/Columns in 'trial_data'
names(trial_data)

# Presents the first 6 Rows the data sets
head(risk_data)
head(trial_data)

# Indicates the data type for each Features/Columns
sapply(risk_data, class)
sapply(trial_data, class)

# More elaborate preview
glimpse(risk_data)
glimpse(trial_data)
# -> AND do NOTE that Location_ID has character


## -- Data Understanding on audit_risk.csv --

# Checking the relation (how to obtain) of Risk(A-F)
all.equal(risk_data$PARA_A*risk_data$Score_A, risk_data$Risk_A)
all.equal(risk_data$PARA_B*risk_data$Score_B, risk_data$Risk_B)
all.equal(risk_data$numbers*risk_data$Score_B.1, risk_data$Risk_C)

# Do note that there exist a missing value in Money Value, hence the output
all.equal(risk_data$Money_Value*risk_data$Score_MV, risk_data$Risk_D)

all.equal(risk_data$District_Loss*risk_data$PROB, risk_data$Risk_E)
all.equal(risk_data$History*risk_data$PROB.1, risk_data$Risk_F)

# Inherent Risk
# Checking the percentage of correct Inherent Risk values
total_components <- risk_data$Risk_A + risk_data$Risk_B + risk_data$Risk_C + risk_data$Risk_D + risk_data$Risk_E + risk_data$Risk_F
bool_tolerant = abs(total_components - risk_data$Inherent_Risk) < 0.00001
percentage_of_true = (sum(bool_tolerant, na.rm = TRUE) / nrow(risk_data)) * 100
print(percentage_of_true)

# The row where sum of risk not equivalent to inherent risk 
mismatched_rows <- risk_data[!bool_tolerant, ]
mismatched_rows$Calculated_Sum <- total_components[!bool_tolerant]
print(mismatched_rows[, c("Risk_A", "Risk_B", "Risk_C", "Risk_D", "Risk_E", "Risk_F", "Inherent_Risk", "Calculated_Sum")])

# Control Risk 
all.equal(risk_data$Risk_E+risk_data$Risk_F, risk_data$CONTROL_RISK)

# Detection Risk 
unique(risk_data$Detection_Risk)

# Checking whether Audit Risk is equivalent to the equation below
all.equal(risk_data$Inherent_Risk*risk_data$CONTROL_RISK*risk_data$Detection_Risk,risk_data$Audit_Risk)

# Check condition for "Risk" column
high_risk_rows <- risk_data[risk_data$Risk == 1,]
risk_data_sorted <- risk_data[order(risk_data$Audit_Risk),]

# Highest value that is still 0
tail(risk_data_sorted[risk_data_sorted$Risk == 0, ], 1) 

# Lowest value that becomes 1
head(risk_data_sorted[risk_data_sorted$Risk == 1, ], 1) 

# Highest Audit_Risk value that is still 0
tail(risk_data_sorted$Audit_Risk[risk_data_sorted$Risk == 0], 1)

# Lowest Audit_Risk value that is 1
head(risk_data_sorted$Audit_Risk[risk_data_sorted$Risk == 1], 1)


## -- Data sets ('risk_data' & 'trial_data') comparison checking -- 

# Convert headers of both data into lower case
colnames(risk_data) <- tolower(colnames(risk_data)) 
colnames(trial_data) <- tolower(colnames(trial_data))

# Find intersect columns
similar_columns <- intersect(colnames(risk_data), colnames(trial_data))
# -> obtain similar header
print(similar_columns)


# Check Intersect
# Check the data and see whether is there any difference

# Remove "risk" as it is our predicting Feature 
similar_columns <- setdiff(similar_columns, "risk")
for(col in similar_columns){
  
  ## compare the data in that column across both data sets
  comparison <- all.equal(risk_data[[col]], trial_data[[col]])
  
  ## check result
  if (isTRUE(comparison)) {
    cat("Column '", col, "' is identical (TRUE).\n", sep = "")
  } else {
    cat("Column '", col, "' has differences:\n", comparison, "\n\n", sep = "")
  }
}

# -> Features/Columns score.a and score.b values in both data sets differ by x10
# Compare the first 10 rows of score_a
data.frame(
  Risk_Data_score_a  = head(risk_data$score_a, 10),
  Trial_Data_score_a = head(trial_data$score_a, 10),
  Risk_Data_score_b  = head(risk_data$score_b, 10),
  Trial_Data_score_b = head(trial_data$score_b, 10)
)

# Scale score_a and score_b at trial_data by 1/10  
trial_data$score_a = trial_data$score_a/10
trial_data$score_b = trial_data$score_b/10

all.equal(risk_data$score_a, trial_data$score_a)
all.equal(risk_data$score_b, trial_data$score_b)

# Compare the first 10 rows of score_a AGAIN to double-check the changes made 
data.frame(
  Risk_Data_score_a  = head(risk_data$score_a, 10),
  Trial_Data_score_a = head(trial_data$score_a, 10),
  Risk_Data_score_b  = head(risk_data$score_b, 10),
  Trial_Data_score_b = head(trial_data$score_b, 10)
)

# Check the unique column (the disjoint columns)
# These are in 'risk' but missing from 'trial'
only_in_risk <- setdiff(colnames(risk_data), colnames(trial_data))
print(only_in_risk)

# These are in 'trial' but missing from 'risk'
only_in_trial <- setdiff(colnames(trial_data), colnames(risk_data))
print(only_in_trial)

# Check "district_loss" and "district"
unique(risk_data$district_loss)
unique(trial_data$district)
all.equal(risk_data$district_loss, trial_data$district)


## -- Data Cleaning --

# - Data Binding (risk_data + trial_data) -

# Drop columns that are in the similar_columns list
trial_data_reduced <- trial_data[, !(colnames(trial_data) %in% similar_columns)]
trial_data_reduced <- subset(trial_data_reduced, select = -c(district, risk))

# Construct new data frame
audit_data<- cbind(risk_data, trial_data_reduced)

# Check data
summary(audit_data)

# - Missing Value Imputation -

# -> money_value has one missing value 
sum(is.na(audit_data$money_value))

# Visualize money_value 

# Histogram: Shows the shape of the data
hist(audit_data$money_value, main="Distribution of Money Value", col="steelblue", breaks=50)

# Boxplot: Clearly highlights outliers as dots
boxplot(audit_data$money_value, main="Check for Outliers in Money Value", horizontal=TRUE)

# -> Because the data is too skew (A long tail histogram)
# Impute using median 
audit_data$money_value[is.na(audit_data$money_value)] <- median(audit_data$money_value, na.rm = TRUE)

# Check again for the sum of missing values
sum(is.na(audit_data$money_value))

# Remove detection risk as it do not have any predictive power (zero info, constant variable)
audit_data <- subset(audit_data, select = -detection_risk)

# - Removing unnecessary AND duplicated rows -

# Check location_id 
# Check unique values and its count in location_id column
unique(audit_data$location_id)
n_distinct(audit_data$location_id)

# Remove character values 
audit_data <- audit_data[!(audit_data$location_id == 'LOHARU' | audit_data$location_id == 'NUH' | audit_data$location_id == 'SAFIDON'),]

# Check AGAIN the unique values and its count in location_id column
unique(audit_data$location_id)
n_distinct(audit_data$location_id)

# Change the 'location_id' Feature/Column from Character to Factor 
audit_data$location_id = as.factor(audit_data$location_id)

# Change the 'risk' Feature/Column from Numerical to Factor
audit_data$risk = as.factor(audit_data$risk)

# Check and Visualize duplicated rows 
sum(duplicated(audit_data))
row_duplicates <- audit_data[duplicated(audit_data),]
print(row_duplicates)

# Remove row duplicates
audit_data <- unique(audit_data)

# Check AGAIN the sum of duplicated rows 
sum(duplicated(audit_data))

# Realize that the 'risk' column is not the last column of the bind data set
# Rearrange the 'risk' column to be the last column as it is our predicting Feature
other_cols <- setdiff(names(audit_data), "risk")
audit_data <- audit_data[, c(other_cols, "risk")]
tail(names(audit_data), 1)

# Check the changes made to the bind data sets
# Show the names of each Features/Columns
names(audit_data)
# Presents the first 6 Rows the data sets
head(audit_data)
# Realize that the 'risk' column is ALREADY the last column of the bind data set

# Indicates the data type for each Features/Columns
sapply(audit_data, class)

# More elaborate preview
glimpse(audit_data)
# -> AND do NOTE that Location_ID has character

# Check the structure of the audit_data 
str(audit_data)



### --- Export the bind data set ---

output_file <- "Final_Audit_Dataset.csv"

if(!file.exists(output_file)){
  
  # Export if the file not exist
  write.csv(audit_data, file = output_file, row.names = FALSE)
  message("Success: '", output_file, "' has been exported.")
}else{
  
  #otherwise do nothing 
  
  message("Skipped: '", output_file, "' already exists in your folder.")
}



### --- Exploratory Data Analysis (EDA) ---

## -- Data imbalance checking --

# - Graphical checking using 'ggplot2' -
ggplot(audit_data, aes(x = as.factor(risk))) +
  geom_bar(aes(fill = as.factor(risk))) +
  geom_text(
    stat = "count",
    aes(
      label = paste0(
        after_stat(count), " (",
        round(after_stat(count) / sum(after_stat(count)) * 100, 1), "%)"
      )
    ),
    vjust = -0.5,
    size = 5
  ) +
  scale_x_discrete(labels = c("0" = "0 (Low Risk)", "1" = "1 (High Risk)")) +
  scale_fill_manual(
    name = "Risk Level",
    values = c("0" = "darkorchid", "1" = "limegreen"),
    labels = c("0" = "0 (Low Risk)", "1" = "1 (High Risk)")
  ) +
  labs(x = "Risk Level", y = "Count") +
  coord_cartesian(ylim = c(0, max(table(audit_data$risk)) * 1.15))

# - Non-graphical checking -
counts <- table(audit_data$risk)
percentages <- prop.table(counts) * 100
cbind(Count = counts, Percentage = percentages)


# Univariate Analysis

# - Graphical Univariate Analysis (Histogram, Box Plot & Density Plot) -

# Select only numeric columns
numeric_cols <- sapply(audit_data, is.numeric)

# Loop through each numeric column
for (col_name in names(audit_data)[numeric_cols]) {
  
  # Set layout for 3 plots
  par(mfrow = c(1, 3), mar = c(4, 4, 2, 1))
  
  # Extract column
  x <- audit_data[[col_name]]
  
  # - Histogram -
  hist(x,
       main = paste("Histogram of", col_name),
       xlab = col_name,
       col = "lightcoral")
  
  # - Boxplot -
  boxplot(x,
          horizontal = TRUE,
          main = paste("Boxplot of", col_name),
          col = "lightgreen")
  
  # - Density plot -
  plot(density(x, na.rm = TRUE),
       main = paste("Density of", col_name),
       xlab = col_name,
       col = "blue",
       lwd = 2)
  
  polygon(density(x, na.rm = TRUE),
          col = "lightblue",
          border = "NA")
  
  # Pause before next variable (press Enter to continue)
  readline(prompt = paste("Press [Enter] to see for the next Feature:", col_name))
}

# Reset layout after loop
par(mfrow = c(1, 1))


## -- Bar Plot for 'location_id' and 'risk' as it is a Factor data

# Note: Run each blocks separately to view wholly as the layout has been reset

# - 'location_id' (Bar Plot ONLY) -

# Creates a frequency table of ALL 'location_id' Factors and its respective count
counts_loc <- table(audit_data$location_id)
# Converts Factor to Numeric and sorts them in a numeric order
counts_loc <- counts_loc[order(as.numeric(names(counts_loc)))]

barplot(counts_loc,
        main = "Frequency of location_id",
        xlab = "location_id",
        ylab = "Frequency",
        col = rainbow(length(counts_loc)),
        ylim = c(0, max(counts_loc) * 1.2),
        las = 2,
        cex.names = 0.7)

# - 'risk' (Bar Plot ONLY) - [Same as in Data Imbalance Checking]
counts_risk <- table(audit_data$risk)

barplot(counts_risk,
        main = "Frequency of risk",
        xlab = "risk",
        col = c("darkorchid", "limegreen"),
        ylim = c(0, max(counts_risk) * 1.2))


## -- Non-graphical Univariate Analysis --

# - For Numerical Features/Columns (Summary Statistics) -

# Separating numerical data from categorical (factor) data for summary statistics
num_data <- audit_data[sapply(audit_data, is.numeric)]

# Custom summary statistics
num_summary <- sapply(num_data, function(x) {
  c(
    Min = min(x, na.rm = TRUE),
    `1st Qu` = quantile(x, 0.25, na.rm = TRUE),
    Median = median(x, na.rm = TRUE),
    Mean = mean(x, na.rm = TRUE),
    `3rd Qu` = quantile(x, 0.75, na.rm = TRUE),
    Max = max(x, na.rm = TRUE),
    S.D = sd(x, na.rm = TRUE),
    NA_count = sum(is.na(x))
  )
})

# Display Features/Columns as Rows, custom summary statistics as Column
# Note that there exist NO MORE missing value in the data set
t(num_summary)

# - For Categorical Features/Columns ('location_id' & 'risk') -

# For 'location_id' 
# Frequency table
counts_loc <- table(audit_data$location_id)
# Sort by location_id (NOT by count)
counts_loc <- counts_loc[order(as.numeric(names(counts_loc)))]
# Percentages
percentages <- round(prop.table(counts_loc) * 100, 2)
# Combine
cbind(Count = counts_loc, Percentage = percentages)

# For 'risk' (same as in Data Imbalance Checking)
counts <- table(audit_data$risk)
percentages <- prop.table(counts) * 100
cbind(Count = counts, Percentage = percentages)


## -- Graphical Bivariate Analysis  --

# - Numerical VS Numerical (Features/Columns) -

# Define groups of variables
groups <- list(
  c("para_a", "score_a", "risk_a"),
  c("para_b", "score_b", "risk_b"),
  c("numbers", "score_b.1", "risk_c"),
  c("money_value", "score_mv", "risk_d"),
  c("district_loss", "prob", "risk_e"),
  c("history", "prob.1", "risk_f")
)

# Loop through each group
for (grp in groups) {
  
  var1 <- grp[1]
  var2 <- grp[2]
  var3 <- grp[3]
  
  # Layout: 3 plots side-by-side
  par(mfrow = c(1, 3), mar = c(4, 4, 2, 1))
  
  # var1 vs var2
  plot(audit_data[[var1]], audit_data[[var2]],
       main = paste(var1, "vs", var2),
       xlab = var1,
       ylab = var2,
       col = "blue")
  
  abline(lm(audit_data[[var2]] ~ audit_data[[var1]]),
         col = "red", lwd = 2)
  
  # var1 vs var3
  plot(audit_data[[var1]], audit_data[[var3]],
       main = paste(var1, "vs", var3),
       xlab = var1,
       ylab = var3,
       col = "blue")
  
  abline(lm(audit_data[[var3]] ~ audit_data[[var1]]),
         col = "red", lwd = 2)
  
  # var2 vs var3
  plot(audit_data[[var2]], audit_data[[var3]],
       main = paste(var2, "vs", var3),
       xlab = var2,
       ylab = var3,
       col = "blue")
  
  abline(lm(audit_data[[var3]] ~ audit_data[[var2]]),
         col = "red", lwd = 2)
  
  # Pause before next group
  readline(prompt = paste("Press [Enter] for next group:", paste(grp, collapse = ", ")))
}

# Reset layout
par(mfrow = c(1, 1))

#-------------------------------------------------------------------------------

# - Numerical (Features/Columns) VS Categorical (risk) -

# Selecting only Numeric Features/Columns
numeric_cols <- names(audit_data)[sapply(audit_data, is.numeric)]
cat_cols <- names(audit_data)[sapply(audit_data, function(x) is.factor(x) || is.character(x))]

target_cat <- "risk"

for (col_name in numeric_cols) {
  
  if (col_name == target_cat) next
  
  boxplot(audit_data[[col_name]] ~ audit_data[[target_cat]],
          main = paste(col_name, "vs", target_cat),
          xlab = target_cat,
          ylab = col_name,
          col = c("lightblue", "lightgreen"))
  
  readline(prompt = paste("Press [Enter] for next numeric vs categorical:", col_name))
}

#-------------------------------------------------------------------------------

# - Categorical (location_id) vs Categorical (risk) -

tbl <- table(audit_data$risk, audit_data$location_id)

# Reorder columns numerically
tbl <- tbl[, order(as.numeric(colnames(tbl)))]

barplot(tbl,
        main = "location_id vs risk",
        xlab = "'location_id' with porpotions of each 'risk' category (0 and 1)",
        ylab = "Frequency",
        ylim = c(0, max(tbl) * 1.2),
        col = c("lightblue", "lightgreen"),
        beside = TRUE,
        las = 2,
        cex.names = 0.7)

# Adding a custom legend
legend("topright",
       legend = c("Low Risk (0)", "High Risk (1)"),
       fill = c("lightblue", "lightgreen"))


## -- Non-Graphical Bivariate Analysis --

# Numeric Vs Numeric

for (grp in groups) {
  
  var1 <- grp[1]
  var2 <- grp[2]
  var3 <- grp[3]
  
  cat("\n============================\n")
  cat("Group:", paste(grp, collapse = ", "), "\n")
  cat("============================\n")
  
  # -------------------------------
  # Correlation
  # -------------------------------
  cat("\nPairwise Correlation:\n")
  cat("\n")
  cor_12 <- cor(audit_data[[var1]], audit_data[[var2]], use = "complete.obs")
  cor_13 <- cor(audit_data[[var1]], audit_data[[var3]], use = "complete.obs")
  cor_23 <- cor(audit_data[[var2]], audit_data[[var3]], use = "complete.obs")
  
  cat(var1, "vs", var2, "Correlation:", round(cor_12, 3), "\n")
  cat(var1, "vs", var3, "Correlation:", round(cor_13, 3), "\n")
  cat(var2, "vs", var3, "Correlation:", round(cor_23, 3), "\n")
  
  # -------------------------------
  # Regression Analysis
  # -------------------------------
  cat("\nRegression Analysis:\n")
  
  # var2 ~ var1
  model1 <- lm(audit_data[[var2]] ~ audit_data[[var1]])
  cat("\nModel:", var2, "~", var1, "\n")
  cat("Coefficient:", round(coef(model1)[2], 3), "\n")
  cat("R-squared:", round(summary(model1)$r.squared, 3), "\n")
  cat("p-value:", round(summary(model1)$coefficients[2,4], 5), "\n")
  
  # var3 ~ var1
  model2 <- lm(audit_data[[var3]] ~ audit_data[[var1]])
  cat("\nModel:", var3, "~", var1, "\n")
  cat("Coefficient:", round(coef(model2)[2], 3), "\n")
  cat("R-squared:", round(summary(model2)$r.squared, 3), "\n")
  cat("p-value:", round(summary(model2)$coefficients[2,4], 5), "\n")
  
  # var3 ~ var2
  model3 <- lm(audit_data[[var3]] ~ audit_data[[var2]])
  cat("\nModel:", var3, "~", var2, "\n")
  cat("Coefficient:", round(coef(model3)[2], 3), "\n")
  cat("R-squared:", round(summary(model3)$r.squared, 3), "\n")
  cat("p-value:", round(summary(model3)$coefficients[2,4], 5), "\n")
  
  readline(prompt = "Press [Enter] for next group...")
}

#-------------------------------------------------------------------------------

# - Numeric vs Categorical (Risk) -

target_cat <- "risk"

for (col_name in numeric_cols) {
  
  if (col_name == target_cat) next
  
  cat("\n============================\n")
  cat(col_name, "vs", target_cat, "\n")
  cat("============================\n")
  
  # Group means
  result <- aggregate(audit_data[[col_name]],
                      by = list(Risk = audit_data[[target_cat]]),
                      FUN = mean, na.rm = TRUE)
  
  colnames(result)[2] <- paste0("Mean_", col_name)
  
  print(result)
  
  # t-test
  test <- t.test(audit_data[[col_name]] ~ audit_data[[target_cat]])
  
  cat("\nT-test results:\n")
  cat("p-value:", test$p.value, "\n")
  cat("Mean difference:", diff(test$estimate), "\n")
  
  readline(prompt = "Press [Enter] for next variable...")
}

#-------------------------------------------------------------------------------

# - Categorical (location_id) vs Categorical (risk)

# Create grouped 'location_id' for simplicity when calculating Chi-Squared
audit_data$location_group <- cut(as.numeric(audit_data$location_id),
                                 breaks = c(0, 10, 20, 30, Inf),
                                 labels = c("1–10", "11–20", "21–30", "30+"))

# Building the table for Contingency 
tbl <- table(audit_data$location_group, audit_data$risk)

# Labels
rownames(tbl) <- paste("Location", rownames(tbl))
colnames(tbl) <- c("Low Risk (0)", "High Risk (1)")

# Contingency Table
cat("Contingency Table\n")
print(tbl)

# Shows percentage distribution per Feature/Column for Contingency Table
cat("\nRow Proportions for Contingency Table (%):\n")
print(round(prop.table(tbl, 1) * 100, 2))

# Chi-Squared test
cat("\nChi-square Test:\n")
test <- chisq.test(tbl)
print(test)

# Interpretation for Chi-Squared result
cat("\nInterpretation:\n")
if(test$p.value < 0.05){
  cat("There is a significant association between location_id and risk.\n")
} else {
  cat("No significant association between location_id and risk.\n")
}


# -- Graphical Multivariate Analysis (Heatmap only) --

# Convert 'risk' from "Factor" to "Numerical" value to be included in the Heatmap
# 'risk' will be now viewed as 'risk_num' as it has been converted to Numeric
audit_data$risk_num <- as.numeric(as.factor(audit_data$risk))

# Selecting Numeric Values (Excluding location_id as it is "Factor" type)
numeric_data <- audit_data[, sapply(audit_data, is.numeric)]
#Safety step: Remove original risk if it sneaks in
numeric_data$risk <- NULL

# Generate the Heatmap
cor_matrix <- cor(numeric_data, use = "complete.obs")

pheatmap(cor_matrix,
         cluster_rows = FALSE,
         cluster_cols = FALSE,
         main = "Correlation Heatmap (Ordered)")


## -- Non-Graphical Multivariate Analysis (Heatmap only) --

round(cor_matrix, 3)

# Strong correlations
# which(...arr.ind = TRUE) converts matrix positions into Row/Column indices
# Exp: Matrix positions [3,5] --> Row index = 3, Column index = 5

# for arr.ind = TRUE
# Return the result as matrix Row/Column indices, not a single flattened vector.
strong_corr <- which(abs(cor_matrix) > 0.5 & abs(cor_matrix) < 1, arr.ind = TRUE)

# The Row/Column output in hich() represents Var1/Var2 in data.frame() respectively
data.frame(
  # Converts Row index --> Feature name
  Var1 = rownames(cor_matrix)[strong_corr[,1]], 
  # Converts Column index --> Feature name
  Var2 = colnames(cor_matrix)[strong_corr[,2]],
  Correlation = cor_matrix[strong_corr]
)

# Correlation with target
cor_with_target <- cor_matrix["risk_num", ]
sort(cor_with_target, decreasing = TRUE)