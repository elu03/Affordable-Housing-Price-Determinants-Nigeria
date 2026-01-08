# Load necessary libraries
library(openxlsx)
library(dplyr)
library(ggplot2)
library(psych)      # For descriptive stats
library(corrplot)   # For correlation plot
library(car)        # For regression diagnostics

# Load the data
housing_data <- read.xlsx("data/Housing data.xlsx")

# 1. DESCRIPTIVE STATISTICS
summary(housing_data)

# More detailed stats
describe(housing_data)
# Bar chart: Average Price by State
ggplot(housing_data, aes(x = reorder(State, `Price.(in.Naira)`, FUN = mean), 
                         y = `Price.(in.Naira)`)) +
  stat_summary(fun = mean, geom = "bar", fill = "steelblue") +
  labs(title = "Average Housing Price by State", x = "State", y = "Average Price (₦)") +
  theme_minimal() +
  coord_flip()

# Bar chart: Average Price by Type of House
ggplot(housing_data, aes(x = reorder(`Type.of.house`, `Price.(in.Naira)`, FUN = mean), 
                         y = `Price.(in.Naira)`)) +
  stat_summary(fun = mean, geom = "bar", fill = "darkgreen") +
  labs(title = "Average Housing Price by Type", x = "Type of House", y = "Average Price (₦)") +
  theme_minimal() +
  coord_flip()


# 2. CORRELATION ANALYSIS
# Select only numeric columns
numeric_data <- housing_data %>% select(where(is.numeric))

# Compute correlation matrix
cor_matrix <- cor(numeric_data, use = "complete.obs")

# Print correlation matrix
print(cor_matrix)

# Plot correlation matrix
corrplot(cor_matrix, method = "color", addCoef.col = "black", tl.cex = 0.8, number.cex = 0.7)

# 3. REGRESSION ANALYSIS
# Assuming you're predicting 'House_Price' (change this to your actual dependent variable)
# Check column names
colnames(housing_data)

# Fit linear regression model (example: House_Price ~ all other numeric variables)
model <- lm(log10(`Price.(in.Naira)`) ~ ., data = numeric_data)  # Replace 'House_Price' if different

# Summary of the model
summary(model)

# Diagnostic plots
par(mfrow = c(2, 2))
plot(model)
vif(model)
