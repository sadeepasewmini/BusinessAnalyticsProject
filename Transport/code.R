#Install and Load Necessary Libraries
# Uncomment and run these lines in your R console if you haven#t installed these packages yet:
# install.packages("ggplot2")
# install.packages("GGally")
# install.packages("corrplot")

# Load the required libraries for data manipulation and visualization
library(ggplot2)
library(GGally)
library(corrplot)

# --- Load the Dataset ---
# Ensure 'auto_info.csv' is in your R working directory
auto_data <- read.csv("auto_info.csv")


#Task 3: Central Tendency Analysis and Graphical Representation


cat("--- Central Tendency Analysis ---\n\n")

# Engine Size Analysis
engine_size_mean <- mean(auto_data$engine_size, na.rm = TRUE)
engine_size_median <- median(auto_data$engine_size, na.rm = TRUE)
# Calculate mode for engine_size (handling potential multiple modes)
engine_size_mode <- as.numeric(names(sort(table(auto_data$engine_size), decreasing = TRUE)))[1]

cat("Engine Size:\n")
cat("  Mean:", engine_size_mean, "\n")
cat("  Median:", engine_size_median, "\n")
cat("  Mode:", engine_size_mode, "\n\n")

# Horsepower Analysis
horsepower_mean <- mean(auto_data$horsepower, na.rm = TRUE)
horsepower_median <- median(auto_data$horsepower, na.rm = TRUE)
# Calculate mode for horsepower
horsepower_mode <- as.numeric(names(sort(table(auto_data$horsepower), decreasing = TRUE)))[1]

cat("Horsepower:\n")
cat("  Mean:", horsepower_mean, "\n")
cat("  Median:", horsepower_median, "\n")
cat("  Mode:", horsepower_mode, "\n\n")

# Curb Weight Analysis
curb_weight_mean <- mean(auto_data$curb_weight, na.rm = TRUE)
curb_weight_median <- median(auto_data$curb_weight, na.rm = TRUE)
# Calculate mode for curb_weight
curb_weight_mode <- as.numeric(names(sort(table(auto_data$curb_weight), decreasing = TRUE)))[1]

cat("Curb Weight:\n")
cat("  Mean:", curb_weight_mean, "\n")
cat("  Median:", curb_weight_median, "\n")
cat("  Mode:", curb_weight_mode, "\n\n")

# Price Analysis
price_mean <- mean(auto_data$price, na.rm = TRUE)
price_median <- median(auto_data$price, na.rm = TRUE)
# Calculate mode for price
price_mode <- as.numeric(names(sort(table(auto_data$price), decreasing = TRUE)))[1]

cat("Price:\n")
cat("  Mean:", price_mean, "\n")
cat("  Median:", price_median, "\n")
cat("  Mode:", price_mode, "\n\n")

cat("--- Graphical Representation (Bell Curves / Histograms with Density Plots) ---\n\n")

# Engine Size Distribution Plot
ggplot(auto_data, aes(x = engine_size)) +
  geom_histogram(aes(y = after_stat(density)), binwidth = 0.2, fill = "skyblue", color = "black") +
  geom_density(color = "red", linewidth = 1) +
  ggtitle("Distribution of Engine Size") +
  xlab("Engine Size (L)") +
  ylab("Density") +
  theme_minimal()

# Horsepower Distribution Plot (with custom y-axis breaks)
ggplot(auto_data, aes(x = horsepower)) +
  geom_histogram(aes(y = after_stat(density)), binwidth = 10, fill = "lightgreen", color = "black") +
  geom_density(color = "blue", linewidth = 1) +
  ggtitle("Distribution of Horsepower") +
  xlab("Horsepower (hp)") +
  ylab("Density") +
  scale_y_continuous(breaks = c(0.0000, 0.0025, 0.0050)) + # Custom y-axis breaks
  theme_minimal()

# Curb Weight Distribution Plot
ggplot(auto_data, aes(x = curb_weight)) +
  geom_histogram(aes(y = after_stat(density)), binwidth = 200, fill = "salmon", color = "black") +
  geom_density(color = "purple", linewidth = 1) +
  ggtitle("Distribution of Curb Weight") +
  xlab("Curb Weight (lbs)") +
  ylab("Density") +
  theme_minimal()

# Price Distribution Plot
ggplot(auto_data, aes(x = price)) +
  geom_histogram(aes(y = after_stat(density)), binwidth = 5000, fill = "gold", color = "black") +
  geom_density(color = "darkgreen", linewidth = 1) +
  ggtitle("Distribution of Price") +
  xlab("Price (USD)") +
  ylab("Density") +
  theme_minimal()


#Task 4: Statistical Hypothesis Analysis (Price vs. Vehicle Type) 


cat("\n\n--- Task 4: Statistical Hypothesis Analysis (Price vs. Vehicle Type) ---\n\n")

# 1. State the Hypotheses for ANOVA
# Null Hypothesis (H0): There is no significant difference in the mean price across different vehicle types.
# H0: µ_Sedan = µ_SUV = µ_Hatchback = µ_Truck = µ_Coupe = µ_Convertible
# Alternative Hypothesis (Ha): There is a significant difference in the mean price for at least one vehicle type.
# Ha: Not all means are equal.

# 2. Perform a suitable statistical test (One-Way ANOVA)
# ANOVA is used to compare means of more than two groups.
anova_result <- aov(price ~ vehicle_type, data = auto_data)

# 3. View the summary of the ANOVA test
cat("ANOVA Summary (Price vs. Vehicle Type):\n")
print(summary(anova_result))

# 4. Perform a post-hoc test (Tukey's HSD) to identify which specific groups differ
cat("\nTukey's HSD Post-Hoc Test Results:\n")
tukey_result <- TukeyHSD(anova_result)
print(tukey_result)

# Graphical Analysis for Task 4: Boxplot
ggplot(auto_data, aes(x = vehicle_type, y = price, fill = vehicle_type)) +
  geom_boxplot() +
  labs(
    title = "Vehicle Price Distribution by Vehicle Type",
    x = "Vehicle Type",
    y = "Price (USD)"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


#Task 5: Statistical Hypothesis Testing for Relationships (Price vs. Numeric Features)


cat("\n\n--- Task 5: Statistical Hypothesis Testing for Relationships ---\n\n")

# 1. Normality Testing (Shapiro-Wilk Test for Price)
# Checks if 'Price' (dependent variable) is normally distributed.
cat("Shapiro-Wilk Normality Test for Price:\n")
print(shapiro.test(auto_data$price))

# 2. Correlation Analysis
# Hypotheses for each variable pair:
# Null Hypothesis (H0): There is no linear relationship between 'Price' and the feature (ρ = 0).
# Alternative Hypothesis (Ha): There is a linear relationship between 'Price' and the feature (ρ ≠ 0).

# Select the numeric variables for correlation and regression
numeric_vars <- auto_data[, c("price", "engine_size", "horsepower", "curb_weight", "age")]

# Calculate and print the correlation matrix
cat("\nCorrelation Matrix:\n")
correlation_matrix <- cor(numeric_vars)
print(correlation_matrix)

# Visualize the correlation matrix using a heatmap
corrplot(correlation_matrix,
         method = "color",
         type = "lower",
         tl.col = "black",
         tl.srt = 90,
         addCoef.col = "purple",
         number.cex = 0.7,
         title = "Correlation Matrix of Numeric Variables")

# Create a pairwise plot to visualize correlations and distributions for all numeric variables
ggpairs(numeric_vars, title = "Pairwise Relationships of Numeric Vehicle Features")

# Perform individual correlation tests and print results
cat("\nIndividual Correlation Tests (Price vs. Features):\n")
cat("\nPrice vs. Engine_size:\n")
print(cor.test(auto_data$price, auto_data$engine_size))
cat("\nPrice vs. Horsepower:\n")
print(cor.test(auto_data$price, auto_data$horsepower))
cat("\nPrice vs. Curb_weight:\n")
print(cor.test(auto_data$price, auto_data$curb_weight))
cat("\nPrice vs. Age:\n")
print(cor.test(auto_data$price, auto_data$age))


# 3. Regression Analysis
# Build a multiple linear regression model to predict 'price' based on other numeric features
regression_model <- lm(price ~ engine_size + horsepower + curb_weight + age, data = auto_data)

# View the summary of the regression model
cat("\nMultiple Linear Regression Model Summary (Price ~ Engine_size + Horsepower + Curb_weight + Age):\n")
print(summary(regression_model))

# Plot diagnostic plots for the regression model (e.g., Normal Q-Q plot for residuals)
# This helps assess if the residuals are normally distributed, an assumption for linear regression
plot(regression_model, which = 2, main = "Normal Q-Q Plot of Residuals")


# 4. Graphical Analysis (Scatter Plots with Regression Lines)

# Price vs. Engine_size Scatter Plot
ggplot(auto_data, aes(x = engine_size, y = price)) +
  geom_point(alpha = 0.6, color = "blue") +
  geom_smooth(method = "lm", col = "red") +
  labs(title = "Price vs. Engine Size",
       x = "Engine Size (Liters)",
       y = "Price (USD)") +
  theme_minimal()

# Price vs. Horsepower Scatter Plot
ggplot(auto_data, aes(x = horsepower, y = price)) +
  geom_point(alpha = 0.6, color = "darkgreen") +
  geom_smooth(method = "lm", col = "red") +
  labs(title = "Price vs. Horsepower",
       x = "Horsepower (hp)",
       y = "Price (USD)") +
  theme_minimal()

# Price vs. Curb_weight Scatter Plot
ggplot(auto_data, aes(x = curb_weight, y = price)) +
  geom_point(alpha = 0.6, color = "purple") +
  geom_smooth(method = "lm", col = "red") +
  labs(title = "Price vs. Curb Weight",
       x = "Curb Weight (lbs)",
       y = "Price (USD)") +
  theme_minimal()

# Price vs. Age Scatter Plot
ggplot(auto_data, aes(x = age, y = price)) +
  geom_point(alpha = 0.6, color = "orange") +
  geom_smooth(method = "lm", col = "red") +
  labs(title = "Price vs. Age",
       x = "Age of the Car (Years)",
       y = "Price (USD)") +
  theme_minimal()
