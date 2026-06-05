library(dplyr)
library(ggplot2)

# Load dataset
data <- read.csv("cleaned_data.csv")

# Log transform financial loss
data$log_loss <- log(data$loss)

# Convert webserver to factor
data$webserver <- as.factor(data$webserver)

# Conduct One-way ANOVA
anova_model <- aov(log_loss ~ webserver, data = data)
summary(anova_model)

# Check ANOVA Assumption
qqnorm(residuals(anova_model))
qqline(residuals(anova_model), col = "red")

# Homogeneity of Variance
bartlett.test(log_loss ~ webserver, data = data)
