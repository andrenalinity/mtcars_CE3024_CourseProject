############################################
# Simple R Project: Exploring the mtcars Dataset
# Author: [Andrea Newell]
# Date: 2/2/2022
############################################

# 1. Setup & Load Libraries ---------------------------------------------

# Install packages if not already installed
packages <- c("ggplot2", "dplyr", "corrplot")
installed_packages <- rownames(installed.packages())

for (pkg in packages) {
  if (!(pkg %in% installed_packages)) {
    install.packages(pkg)
  }
}

# Load libraries
library(ggplot2)
library(dplyr)
library(corrplot)

# 2. Load Dataset and Explore --------------------------------------------

# Load the built-in dataset
data("mtcars")

# Preview the dataset
head(mtcars)

# Check structure and summary
str(mtcars)
summary(mtcars)

# 3. Data Manipulation: Add a New Variable -------------------------------

# Add a new categorical variable based on mpg
mtcars$efficiency <- ifelse(mtcars$mpg > 20, "High", "Low")

# Check updated data
head(mtcars)

# Count of high vs low efficiency cars
table(mtcars$efficiency)

# 4. Correlation Analysis ------------------------------------------------

# Create correlation matrix (exclude non-numeric variable)
cor_matrix <- cor(mtcars[, -which(names(mtcars) == "efficiency")])

# Plot correlation matrix
corrplot(cor_matrix, method = "circle", type = "upper", 
         tl.col = "black", tl.srt = 45,
         title = "Correlation Matrix of mtcars Variables",
         mar = c(0,0,1,0))

# 5. Data Visualization --------------------------------------------------

# Scatter plot: Horsepower vs MPG
ggplot(mtcars, aes(x = hp, y = mpg)) +
  geom_point(aes(color = efficiency), size = 4) +
  labs(title = "Horsepower vs MPG",
       x = "Horsepower",
       y = "Miles Per Gallon (MPG)") +
  theme_minimal()

# Boxplot: MPG by Efficiency Category
ggplot(mtcars, aes(x = efficiency, y = mpg, fill = efficiency)) +
  geom_boxplot() +
  labs(title = "MPG by Efficiency Category",
       x = "Efficiency",
       y = "Miles Per Gallon (MPG)") +
  theme_minimal()

# 6. Linear Regression Model --------------------------------------------

# Fit linear regression model
model <- lm(mpg ~ hp, data = mtcars)

# Show model summary
summary(model)

# Plot regression line
ggplot(mtcars, aes(x = hp, y = mpg)) +
  geom_point(aes(color = efficiency), size = 4) +
  geom_smooth(method = "lm", se = FALSE, color = "blue") +
  labs(title = "Linear Regression: MPG vs Horsepower",
       x = "Horsepower",
       y = "Miles Per Gallon (MPG)") +
  theme_minimal()

# 7. Conclusion & Insights ----------------------------------------------

cat("\n### PROJECT SUMMARY ###\n")
cat("1. The mtcars dataset contains specifications of different car models.\n")
cat("2. Higher horsepower is generally associated with lower fuel efficiency (mpg).\n")
cat("3. The linear regression model shows a strong negative correlation between hp and mpg.\n")
cat("4. Cars with mpg > 20 were categorized as 'High' efficiency.\n")
cat("5. Further analysis could include multi-variable regression or clustering.\n")

############################################
# End of Script
############################################
