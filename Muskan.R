# Load Libraries
library(tidyverse)   
library(car)         
library(effectsize)  

# Load Data
insurance <- read.csv("D:/New Downloads/Muskan_Ger/insurance.csv")

# Initial Inspection
str(insurance)
summary(insurance)
head(insurance)

# Missing Values Check
colSums(is.na(insurance))

# Duplicate Rows Check and Removal
sum(duplicated(insurance))
insurance <- insurance[!duplicated(insurance), ]

# Outlier Check (BMI and Charges via IQR)
boxplot(insurance$bmi, main = "BMI Boxplot")
boxplot(insurance$charges, main = "Charges Boxplot")

bmi_outliers <- boxplot.stats(insurance$bmi)$out
charges_outliers <- boxplot.stats(insurance$charges)$out
length(bmi_outliers)
length(charges_outliers)

# Descriptive Statistics
summary(insurance[, c("age", "bmi", "children", "charges")])
sapply(insurance[, c("age", "bmi", "charges")], sd)
table(insurance$sex)
table(insurance$smoker)
table(insurance$region)

# Skewness of Charges
library(moments)
skewness(insurance$charges)
skewness(insurance$bmi)

# Q-Q Plot to visually check normality of Charges
qqnorm(insurance$charges, main = "Q-Q Plot: Charges")
qqline(insurance$charges, col = "red")

# EDA Visualizations
ggplot(insurance, aes(x = charges)) +
  geom_histogram(bins = 40, fill = "steelblue") +
  labs(title = "Distribution of Medical Charges")

ggplot(insurance, aes(x = smoker, y = charges, fill = smoker)) +
  geom_boxplot() +
  labs(title = "Charges by Smoking Status")

ggplot(insurance, aes(x = region, y = charges, fill = region)) +
  geom_boxplot() +
  labs(title = "Charges by Region")

ggplot(insurance, aes(x = bmi, y = charges)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", se = FALSE) +
  labs(title = "BMI vs Charges")

ggplot(insurance, aes(x = age, y = charges, color = smoker)) +
  geom_point(alpha = 0.5) +
  labs(title = "Age vs Charges by Smoking Status")

# Correlation Matrix (Numeric Variables)
numeric_vars <- insurance[, c("age", "bmi", "children", "charges")]
cor(numeric_vars)

# Train/Sampling Split
set.seed(123)
sample_index <- sample(1:nrow(insurance), size = 0.8 * nrow(insurance))
train_data <- insurance[sample_index, ]
test_data <- insurance[-sample_index, ]

# Hypothesis 1: Smokers vs Non-Smokers have different mean charges

# Assumption Checks for H1
shapiro.test(insurance$charges[insurance$smoker == "yes"])
shapiro.test(insurance$charges[insurance$smoker == "no"])
leveneTest(charges ~ smoker, data = insurance)

# Test Selection: Non-normal + unequal variances 
insurance$log_charges <- log(insurance$charges)
shapiro.test(insurance$log_charges[insurance$smoker == "yes"])
shapiro.test(insurance$log_charges[insurance$smoker == "no"])

# Welch Two-Sample t-test
t_test_result <- t.test(log_charges ~ smoker, data = insurance, var.equal = FALSE)
t_test_result

# Effect Size (Cohen's d)
cohens_d(log_charges ~ smoker, data = insurance)

# Non-Parametric Robustness Check (Mann-Whitney U)
wilcox.test(charges ~ smoker, data = insurance)

# Hypothesis 2: Mean charges differ across regions


# Assumption Checks for H2 
leveneTest(charges ~ region, data = insurance)
by(insurance$charges, insurance$region, shapiro.test)

# One-Way ANOVA
anova_model <- aov(charges ~ region, data = insurance)
summary(anova_model)

# Effect Size (Eta Squared) 
eta_squared(anova_model)

# Post-Hoc Tukey Test
TukeyHSD(anova_model)

# Non-Parametric Robustness Check (Kruskal-Wallis) 
kruskal.test(charges ~ region, data = insurance)

# Hypothesis 3: BMI is significantly correlated with charges

# Correlation Test
cor.test(insurance$bmi, insurance$charges, method = "spearman")

# Correlation Test (Age vs Charges, secondary check)
cor.test(insurance$age, insurance$charges, method = "spearman")


# Hypothesis 4: Number of children affects charges


# Assumption Checks for H4 
leveneTest(charges ~ as.factor(children), data = insurance)

# Kruskal-Wallis Test
kruskal.test(charges ~ as.factor(children), data = insurance)

# Secondary Check: Sex vs Charges

# Welch t-test for Sex
t.test(log_charges ~ sex, data = insurance, var.equal = FALSE)

# Chi-Square Test: Smoker vs Sex Association
chisq.test(table(insurance$sex, insurance$smoker))

# Interaction Effect: Smoking and BMI on Charges

# Interaction Regression Model
interaction_model <- lm(charges ~ bmi * smoker + age + children + region, data = insurance)
summary(interaction_model)

# Model Diagnostics
par(mfrow = c(2, 2))
plot(interaction_model)
par(mfrow = c(1, 1))

# Save Cleaned Dataset for Reproducibility
write.csv(insurance, "insurance_cleaned.csv", row.names = FALSE)
