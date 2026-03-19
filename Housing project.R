library(tidyverse)
library(ggplot2)
library(car)
library(lmtest)
library(sandwich)
library(olsrr)
library(psych)
library(ggcorrplot)

df <- read.csv("housing_cleaned.csv")
str(df)
summary(df)

df$furnishingstatus <- as.factor(df$furnishingstatus)
df$mainroad <- as.factor(df$mainroad)
df$guestroom <- as.factor(df$guestroom)
df$basement <- as.factor(df$basement)
df$hotwaterheating <- as.factor(df$hotwaterheating)
df$airconditioning <- as.factor(df$airconditioning)
df$prefarea <- as.factor(df$prefarea)

# -------------------------------
# A/B TESTING
# -------------------------------
df_subset <- df %>% filter(furnishingstatus %in% c("furnished", "unfurnished"))
df_subset$furnishingstatus <- droplevels(df_subset$furnishingstatus)
t.test(price ~ furnishingstatus, data = df_subset)
table_mainroad_basement <- table(df$mainroad, df$basement)
chisq.test(table_mainroad_basement)
anova_model <- aov(price ~ furnishingstatus, data = df)
summary(anova_model)


# -------------------------------
# REGRESSION MODEL BUILDING
# -------------------------------
model <- lm(price ~ area + bedrooms + bathrooms + stories + parking + 
              mainroad + guestroom + basement + hotwaterheating + 
              airconditioning + prefarea + furnishingstatus, data = df)
summary(model)

# -------------------------------
# REGRESSION DIAGNOSTICS
# -------------------------------
resettest(model)

bptest(model)
shapiro.test(residuals(model))
vif(model)

# -------------------------------
# DATA VISUALIZATION
# -------------------------------
ggplot(df, aes(x = price)) + 
  geom_histogram(fill = "steelblue", bins = 30) + 
  theme_minimal() + ggtitle("Distribution of Price")

ggplot(df, aes(x = furnishingstatus)) + 
  geom_bar(fill = "tomato") + theme_minimal()

ggplot(df, aes(x = area, y = price)) + 
  geom_point(color = "darkgreen") + 
  geom_smooth(method = "lm", se = FALSE) + theme_minimal()

ggplot(df, aes(x = airconditioning, y = price)) + 
  geom_boxplot(fill = "orange") + theme_minimal()

cor_data <- df %>% select_if(is.numeric)
corr_matrix <- cor(cor_data, use = "complete.obs")
ggcorrplot(corr_matrix, lab = TRUE)

