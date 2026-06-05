install.packages("Hmisc")

library(ggplot2)
library(dplyr)
library(Hmisc)

asm_dataset <- read.csv("C:/Users/liew huo/OneDrive - Asia Pacific University/Documents/APU/DEGREE/Y2S1/DATA ANALYSIS/Assignment Datasets/cleaned_data.csv")

summary(asm_dataset)
describe(asm_dataset)

#check dataset structure
str(asm_dataset)

#Change country to factors
asm_dataset$country <- as.factor(asm_dataset$country)


#Select top countries
top_countries <- asm_dataset %>%
  group_by(country) %>%
  summarise(avg_loss = mean(loss, na.rm = TRUE)) %>%
  arrange(desc(avg_loss)) %>%
  slice(1:10) %>%
  pull(country)

# Create new grouped country variable
asm_dataset$country_grouped <- ifelse(
  asm_dataset$country %in% top_countries,
  as.character(asm_dataset$country),
  "Others"
)

asm_dataset$country_grouped <- as.factor(asm_dataset$country_grouped)

#DATA ANALYSIS

# Objective 1 - 
# To analyse the relationship between hosting country and the impact of cyber-attacks

#Question 1
#How does the different levels of cyber-attack affect different hosting countries?

asm_dataset$impact_level <- cut(
  asm_dataset$loss,
  breaks = quantile(asm_dataset$loss, probs = c(0, 0.33, 0.66, 1), na.rm = TRUE),
  labels = c("Low Impact", "Medium Impact", "High Impact"),
  include.lowest = TRUE
)

# Convert impact level to numeric score
asm_dataset$impact_score <- as.numeric(asm_dataset$impact_level)

# Calculate average impact level for each country
country_impact_score <- asm_dataset %>%
  group_by(country_grouped) %>%
  summarise(avg_impact = mean(impact_score, na.rm = TRUE))

print(country_impact_score)

# Plot true impact level comparison
ggplot(country_impact_score,
       aes(x = reorder(country_grouped, avg_impact),
           y = avg_impact)) +
  geom_bar(stat = "identity") +
  coord_flip() +
  labs(
    title = "Average Cyber-Attack Impact Level by Country",
    x = "Country",
    y = "Impact Level (1 = Low, 3 = High)"
  ) +
  theme_minimal()

#Question 2
#Are the differences in cyber-attack impact across different countries statistically significant?

anova_result <- aov(loss ~ country_grouped, data = asm_dataset)
summary(anova_result)

# Boxplot of financial loss by country with mean line
ggplot(asm_dataset, aes(x = country_grouped, y = loss)) +
  geom_boxplot() +
  stat_summary(fun = mean, geom = "point", shape = 18, color = "red", size = 3) +
  coord_flip() +
  scale_y_log10() +  # log scale for clarity
  labs(
    title = "Financial Loss by Country",
    x = "Country",
    y = "Financial Loss (log scale)",
    caption = "Red dot indicates mean loss"
  ) +
  theme_minimal()


# QUESTION 3 # To what extent can hosting countries predict the severity of cyber-attack impact?
regression_model <- lm(loss ~ country_grouped, data = asm_dataset) 

# Add predicted values to the dataset
asm_dataset$predicted_loss <- predict(regression_model)

ggplot(asm_dataset, aes(x = reorder(country_grouped, predicted_loss),
                        y = predicted_loss)) + 
  geom_bar(stat = "identity", fill = "pink", alpha = 0.7) +
  coord_flip() + 
  labs(title = "Predicted Financial Loss by Hosting Country",
       x = "Country", 
       y = "Predicted Financial Loss"
      ) + 
    theme_minimal()

# QUESTION 4
# Which country should be prioritized for stronger cybersecurity protections based on the cyber-attack impact?

country_summary <- asm_dataset %>%
  group_by(country_grouped) %>%
  summarise(avg_loss = mean(loss, na.rm = TRUE))
priority_country <- country_summary %>%
  arrange(desc(avg_loss)) %>%
  slice(1:10)

# Bar chart showing average financial loss for top priority countries
ggplot(priority_country,
       aes(x = reorder(country_grouped, avg_loss), y = avg_loss)) +
  geom_bar(stat = "identity", fill = "lightblue", alpha = 0.8) +
  coord_flip() +
  labs(
    title = "Average Financial Loss of Priority Countries",
    x = "Country",
    y = "Average Financial Loss"
  ) +
  theme_minimal()


#Hypothesis Formulation and Testing
anova_result <- aov(loss ~ country_grouped, data = asm_dataset)

# Display ANOVA table
summary(anova_result)
