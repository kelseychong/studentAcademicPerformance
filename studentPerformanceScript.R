# Info 432: Application Project 
# Alcohol Effects On Study
# Name: Kelsey Chong (kc3742)

# Load necessary libraries
library(ggplot2)
library(dplyr)
library(tidyverse)
library(factoextra)
library(cluster) 

#~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~
# 1. Problem 1: Selecting a Dataset (20 points)
# 
# Link to dataset: https://www.kaggle.com/datasets/whenamancodes/alcohol-effects-on-study
# The dataset chosen focuses on student achievement in secondary education at two Portuguese schools, capturing over 20 variables related to students’ demographics, social background, and academic performance in Mathematics and Portuguese. This dataset offers a valuable opportunity to explore the factors influencing student performance.
# Summary of Variables
# school: Student's school (binary)
# sex: Student's sex (binary)
# age: Student's age (numeric)
# address: Home address type (binary)
# famsize: Family size (binary)
# Pstatus: Parent's cohabitation status (binary)
# Medu, Fedu: Parents' education levels (numeric)
# Mjob, Fjob: Parents' occupations (nominal)
# guardian: Student's guardian (nominal)
# traveltime, studytime, failures: Time-related and academic history variables (numeric) schoolsup, famsup: Educational support (binary)
# paid, activities, nursery, higher, internet, romantic: Various binary academic and extracurricular indicators.
# famrel, freetime, goout: Social and family interaction (numeric)
# Dalc, Walc: Alcohol consumption levels (numeric)
# health, absences: Health and attendance (numeric)
# G1, G2, G3: Grades across three periods (numeric), with G3 as the target variable.
# Initial Hypotheses:
# - Parental Influence: Higher parental education correlates with better student performance
# (G3), suggesting academic support at home as a key factor.
# - Study Habits: More study time and fewer past failures will likely result in higher final
# grades (G3).
# - Social Behavior: Positive family relationships and moderate social activities are expected
# to enhance academic outcomes.
# - School and Extracurricular Support: Educational support and extracurricular involvement
# may improve student engagement and performance.
# - This analysis will test these hypotheses through exploratory data analysis (EDA) to
# identify the most significant predictors of academic success.

#~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~
# EDA Component:

# Load the datasets
maths_data <- read.csv("Maths.csv")
portuguese_data <- read.csv("Portuguese.csv")

# Check the structure and summary for both datasets
str(maths_data)
summary(maths_data)

str(portuguese_data)
summary(portuguese_data)

# Check for missing values in both datasets
colSums(is.na(maths_data))
colSums(is.na(portuguese_data))

# If there are missing values, handle them (e.g., using median imputation)
maths_data <- maths_data %>% mutate_all(~ ifelse(is.na(.), median(., na.rm = TRUE), .))
portuguese_data <- portuguese_data %>% mutate_all(~ ifelse(is.na(.), median(., na.rm = TRUE), .))

# Summary statistics for numeric variables in both datasets
summary(maths_data[, sapply(maths_data, is.numeric)])
summary(portuguese_data[, sapply(portuguese_data, is.numeric)])

# Histograms of grades for Maths
ggplot(maths_data, aes(x = G1)) + geom_histogram(binwidth = 1, fill = "blue", alpha = 0.7) + labs(title = "Distribution of G1 Grades in Maths")
ggplot(maths_data, aes(x = G2)) + geom_histogram(binwidth = 1, fill = "green", alpha = 0.7) + labs(title = "Distribution of G2 Grades in Maths")
ggplot(maths_data, aes(x = G3)) + geom_histogram(binwidth = 1, fill = "red", alpha = 0.7) + labs(title = "Distribution of G3 Grades in Maths")

# Histograms of grades for Portuguese
ggplot(portuguese_data, aes(x = G1)) + geom_histogram(binwidth = 1, fill = "blue", alpha = 0.7) + labs(title = "Distribution of G1 Grades in Portuguese")
ggplot(portuguese_data, aes(x = G2)) + geom_histogram(binwidth = 1, fill = "green", alpha = 0.7) + labs(title = "Distribution of G2 Grades in Portuguese")
ggplot(portuguese_data, aes(x = G3)) + geom_histogram(binwidth = 1, fill = "red", alpha = 0.7) + labs(title = "Distribution of G3 Grades in Portuguese")

# Correlation matrix for numeric variables in both datasets
cor_matrix_maths <- cor(maths_data[, sapply(maths_data, is.numeric)])
cor_matrix_portuguese <- cor(portuguese_data[, sapply(portuguese_data, is.numeric)])

# Visualize the correlation matrices
corrplot::corrplot(cor_matrix_maths, method = "color", tl.cex = 0.7, title = "Correlation Matrix for Maths")
corrplot::corrplot(cor_matrix_portuguese, method = "color", tl.cex = 0.7, title = "Correlation Matrix for Portuguese")

# Boxplot of G3 by sex for both datasets
ggplot(maths_data, aes(x = sex, y = G3)) + geom_boxplot(fill = "orange", alpha = 0.7) + labs(title = "G3 by Sex in Maths")
ggplot(portuguese_data, aes(x = sex, y = G3)) + geom_boxplot(fill = "orange", alpha = 0.7) + labs(title = "G3 by Sex in Portuguese")

# Boxplot of G3 by school for both datasets
ggplot(maths_data, aes(x = school, y = G3)) + geom_boxplot(fill = "purple", alpha = 0.7) + labs(title = "G3 by School in Maths")
ggplot(portuguese_data, aes(x = school, y = G3)) + geom_boxplot(fill = "purple", alpha = 0.7) + labs(title = "G3 by School in Portuguese")

# Scatter plot of G3 vs. studytime for both datasets
ggplot(maths_data, aes(x = studytime, y = G3)) + geom_point(color = "darkblue") + geom_smooth(method = "lm", se = FALSE, color = "red") + labs(title = "G3 vs. Study Time in Maths")
ggplot(portuguese_data, aes(x = studytime, y = G3)) + geom_point(color = "darkblue") + geom_smooth(method = "lm", se = FALSE, color = "red") + labs(title = "G3 vs. Study Time in Portuguese")

# Scatter plot of G3 vs. absences for both datasets
ggplot(maths_data, aes(x = absences, y = G3)) + geom_point(color = "darkgreen") + geom_smooth(method = "lm", se = FALSE, color = "red") + labs(title = "G3 vs. Absences in Maths")
ggplot(portuguese_data, aes(x = absences, y = G3)) + geom_point(color = "darkgreen") + geom_smooth(method = "lm", se = FALSE, color = "red") + labs(title = "G3 vs. Absences in Portuguese")

# T-test for G3 by sex for both datasets
t.test(G3 ~ sex, data = maths_data)
t.test(G3 ~ sex, data = portuguese_data)

#  ANOVA for G3 by school for both datasets
anova_model_maths <- aov(G3 ~ school, data = maths_data)
summary(anova_model_maths)

anova_model_portuguese <- aov(G3 ~ school, data = portuguese_data)
summary(anova_model_portuguese)

#~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~
# 2. Problem 2: Dimensional Reduction (40 points)

# Filter numeric columns only
maths_data_numeric <- maths_data[sapply(maths_data, is.numeric)]

# Standardize the data
maths_data_scaled <- scale(maths_data_numeric)

# Apply PCA
pca_maths <- prcomp(maths_data_scaled, center = TRUE, scale. = TRUE)

# Summary of PCA for Maths
summary(pca_maths)

# Visualize the explained variance for Maths
fviz_eig(pca_maths)

# Biplot of the first two principal components for Maths
fviz_pca_biplot(pca_maths, repel = TRUE)

# Filter numeric columns only
portuguese_data_numeric <- portuguese_data[sapply(portuguese_data, is.numeric)]

# Standardize the data
portuguese_data_scaled <- scale(portuguese_data_numeric)

# Apply PCA
pca_portuguese <- prcomp(portuguese_data_scaled, center = TRUE, scale. = TRUE)

# Summary of PCA for Portuguese
summary(pca_portuguese)

# Visualize the explained variance for Portuguese
fviz_eig(pca_portuguese)

# Biplot of the first two principal components for Portuguese
fviz_pca_biplot(pca_portuguese, repel = TRUE)




#~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~*~
# 3. Problem 3: Dimensional Reduction (40 points)

# K-Means Clustering
set.seed(123)

# K-Means on Original Data
kmeans_maths <- kmeans(maths_data, centers = 3, nstart = 25)
kmeans_portuguese <- kmeans(portuguese_data, centers = 3, nstart = 25)

# K-Means on Low-Dimensional Data
kmeans_maths_low_dim <- kmeans(maths_low_dim, centers = 3, nstart = 25)
kmeans_portuguese_low_dim <- kmeans(portuguese_low_dim, centers = 3, nstart = 25)

# Visualize K-Means Clustering
fviz_cluster(kmeans_maths, data = maths_data, geom = "point", ellipse.type = "convex") + ggtitle("K-Means Clustering - Maths Data")
fviz_cluster(kmeans_maths_low_dim, data = maths_low_dim, geom = "point", ellipse.type = "convex") + ggtitle("K-Means Clustering - Maths Low-Dimensional Data")

fviz_cluster(kmeans_portuguese, data = portuguese_data, geom = "point", ellipse.type = "convex") + ggtitle("K-Means Clustering - Portuguese Data")
fviz_cluster(kmeans_portuguese_low_dim, data = portuguese_low_dim, geom = "point", ellipse.type = "convex") + ggtitle("K-Means Clustering - Portuguese Low-Dimensional Data")




