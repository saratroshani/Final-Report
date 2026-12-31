library(haven)
library(ggplot2)
scf_extract <- read_dta("rscfp2025.dta")
dim(scf_extract)

# Select the variables for the final project

project_data <- scf_extract[, c(
  "yy1",
  "y1",
  "wgt",
  "ccbal",
  "hccbal",
  "edn_inst",
  "veh_inst",
  "mrthel",
  "debt",
  "income",
  "age",
  "educ",
  "edcl",
  "married",
  "kids",
  "lf",
  "hhouses",
  "networth",
  "debt2inc",
  "racecl5",
  "hhsex",
  "liq",
  "norminc"
)]
dim(project_data)
summary(project_data)
colSums(is.na(project_data))

# The dataset contains 21,800 records and 23 variables.
# No missing values coded as NA.
# Average credit card debt is $3,243, and 39.1% have debt.
# Mean income and liquid assets are much higher than their medians 
# due to very wealthy families.

# Check education categories
table(project_data$edcl)
# Check race and ethnicity categories
table(project_data$racecl5)
# Check gender categories
table(project_data$hhsex)
# Check marital status
table(project_data$married)
# Check labor force participation
table(project_data$lf)
# Check homeownership
table(project_data$hhouses)
# Check credit card debt
table(project_data$hccbal)
# Check zero income
sum(project_data$income == 0)
# Check zero usual income
sum(project_data$norminc == 0)
# Check number of unique families
length(unique(project_data$yy1))
# Check number of records per family
table(table(project_data$yy1))
# Check imputation numbers
table(project_data$y1 %% 10)

# 39.1% of records have credit card debt.
# 67% indicate homeownership and 74.4% labor force participation.
# 117 records have zero income and 30 have zero usual income.
# There are 4,360 families with five imputations each.

# Create education dummies
project_data$educ_hs <- as.numeric(project_data$edcl == 2)
project_data$educ_somecoll <- as.numeric(project_data$edcl == 3)
project_data$educ_college <- as.numeric(project_data$edcl == 4)

# Create marital status dummy
project_data$married_dummy <- as.numeric(project_data$married == 1)

# Create student and vehicle loan dummies
project_data$has_student_debt <- as.numeric(project_data$edn_inst > 0)
project_data$has_vehicle_debt <- as.numeric(project_data$veh_inst > 0)

# Create age squared
project_data$age2 <- project_data$age^2
head(project_data[, c("age", "age2")])

# Create race and ethnicity dummies
project_data$black <- as.numeric(project_data$racecl5 == 2)
project_data$hispanic <- as.numeric(project_data$racecl5 == 3)
project_data$asian <- as.numeric(project_data$racecl5 == 4)
project_data$other_race <- as.numeric(project_data$racecl5 == 5)

# Create gender dummy
project_data$female <- as.numeric(project_data$hhsex == 2)

# Check new variables
table(project_data$black)
table(project_data$hispanic)
table(project_data$asian)
table(project_data$other_race)
table(project_data$female)

# White non-Hispanic is the reference group for race.
# Male is the reference group for gender.

# Log transformation of liquid assets
project_data$log_liq <- log(1 + project_data$liq)

# Identify families with less than three months of usual income
# in liquid assets
project_data$low_liquidity <- ifelse(
  project_data$norminc > 0,
  as.numeric(project_data$liq < project_data$norminc / 4),
  NA
)

# Check new variables
summary(project_data$log_liq)
table(project_data$low_liquidity, useNA = "ifany")

dim(project_data)

# About 70.1% of records with positive usual income
# have less than three months of income in liquid assets.
# 30 records have zero usual income.

# Select variables for descriptive statistics
desc_data <- project_data[, c(
  "ccbal",
  "hccbal",
  "edn_inst",
  "veh_inst",
  "debt",
  "income",
  "norminc",
  "liq",
  "log_liq",
  "age",
  "age2",
  "educ_hs",
  "educ_somecoll",
  "educ_college",
  "black",
  "hispanic",
  "asian",
  "other_race",
  "female",
  "married_dummy",
  "kids",
  "lf",
  "hhouses",
  "has_student_debt",
  "has_vehicle_debt",
  "low_liquidity"
)]

# Calculate mean, standard deviation and median
sapply(desc_data, mean, na.rm = TRUE)
sapply(desc_data, sd, na.rm = TRUE)
sapply(desc_data, median, na.rm = TRUE)

# Average age is 53.8 years.
# About 48.8% have a college degree.
# 17.6% have student loans and 29.1% have vehicle loans.
# Median liquid assets are $12,980, compared to
# average liquid assets of $485,755.
# About 70.1% of records with positive usual income have low liquidity.

# Correlations between different types of debt
cor(project_data$ccbal, project_data$edn_inst)
cor(project_data$ccbal, project_data$veh_inst)
cor(project_data$edn_inst, project_data$veh_inst)

# Correlations with income
cor(project_data$income, project_data$ccbal)
cor(project_data$income, project_data$debt)
cor(project_data$norminc, project_data$ccbal)

# Correlations with age
cor(project_data$age, project_data$ccbal)
cor(project_data$age, project_data$edn_inst)
cor(project_data$age, project_data$veh_inst)

# Correlations with liquid assets
cor(project_data$liq, project_data$ccbal)
cor(project_data$log_liq, project_data$ccbal)
cor(project_data$log_liq, project_data$hccbal)

# Correlations with low liquidity
cor(project_data$low_liquidity, project_data$ccbal,
    use = "complete.obs")

cor(project_data$low_liquidity, project_data$hccbal,
    use = "complete.obs")

# Student and vehicle debt are positively related to credit card debt.
# Income and usual income have very weak negative correlations with debt.
# Families with more liquid assets tend to be less likely to have credit card debt.
# Low liquidity has a stronger relationship with having debt than with its amount.
# Correlation does not show causation.

# Average credit card debt by education
tapply(project_data$ccbal, project_data$edcl, mean)

# Average credit card debt by marital status
tapply(project_data$ccbal, project_data$married_dummy, mean)

# Average credit card debt by homeownership
tapply(project_data$ccbal, project_data$hhouses, mean)

# Average credit card debt by student and vehicle loan status
tapply(project_data$ccbal, project_data$has_student_debt, mean)
tapply(project_data$ccbal, project_data$has_vehicle_debt, mean)

# Average credit card debt by race and ethnicity
tapply(project_data$ccbal, project_data$racecl5, mean)

# Average credit card debt by gender
tapply(project_data$ccbal, project_data$hhsex, mean)

# Average credit card debt by liquidity
tapply(project_data$ccbal, project_data$low_liquidity, mean)

# Proportion with credit card debt by race and ethnicity
tapply(project_data$hccbal, project_data$racecl5, mean)

# Proportion with credit card debt by gender
tapply(project_data$hccbal, project_data$hhsex, mean)

# Proportion with credit card debt by liquidity
tapply(project_data$hccbal, project_data$low_liquidity, mean)

# Select records with credit card debt
cc_borrowers <- subset(project_data, ccbal > 0)

# Check whether liquid assets cover credit card balances
cc_borrowers$can_cover_debt <- as.numeric(
  cc_borrowers$liq >= cc_borrowers$ccbal
)

table(cc_borrowers$can_cover_debt)

# Percentage with enough liquid assets to cover credit card debt
mean(cc_borrowers$can_cover_debt) * 100

# Liquid assets after repayment
cc_borrowers$remaining_liq <- 
  cc_borrowers$liq - cc_borrowers$ccbal

# Classify repayment capacity
cc_borrowers$repayment_status <- ifelse(
  cc_borrowers$liq < cc_borrowers$ccbal,
  "Cannot cover debt",
  ifelse(
    cc_borrowers$remaining_liq < cc_borrowers$norminc / 4,
    "Can repay but low buffer",
    "Can repay and keep buffer"
  )
)

# Number and percentage in each group
table(cc_borrowers$repayment_status)

round(prop.table(table(cc_borrowers$repayment_status)) * 100, 1)

# Low liquidity after repayment among those who can repay
can_repay <- subset(cc_borrowers, liq >= ccbal)

mean(can_repay$remaining_liq < can_repay$norminc / 4) * 100

# About 60.2% of records with credit card debt have enough
# liquid assets to cover their credit card balance.
# Families may retain savings for emergencies or future expenses.
# This is consistent with the credit card debt puzzle.

# Select records with positive usual income
buffer_data <- subset(project_data, norminc > 0)

# Student or vehicle loan indicator
buffer_data$other_loan <- as.numeric(
  buffer_data$has_student_debt == 1 |
    buffer_data$has_vehicle_debt == 1
)

# Number of records by group
table(buffer_data$low_liquidity,
      buffer_data$other_loan)

# Percentage with credit card debt
round(tapply(
  buffer_data$hccbal,
  list(buffer_data$low_liquidity, buffer_data$other_loan),
  mean
) * 100, 1)

# Average credit card balance
round(tapply(
  buffer_data$ccbal,
  list(buffer_data$low_liquidity, buffer_data$other_loan),
  mean
), 0)

# Credit card debt is most common among families
# with low liquidity and student or vehicle loans.

ggplot(project_data, aes(x = ccbal)) +
  geom_histogram(bins = 50, fill = "steelblue") +
  labs(title = "Distribution of Credit Card Debt",
       x = "Credit Card Debt ($)",
       y = "Frequency")
ggplot(project_data, aes(x = factor(edcl), y = ccbal)) +
  geom_bar(stat = "summary", fun = "mean", fill = "steelblue") +
  scale_x_discrete(labels = c("No HS", "High School",
                              "Some College", "College Degree")) +
  labs(title = "Average Credit Card Debt by Education",
       x = "Education Level",
       y = "Average Credit Card Debt ($)")
ggplot(project_data, aes(x = factor(has_student_debt), y = ccbal)) +
  geom_bar(stat = "summary", fun = "mean", fill = "steelblue") +
  scale_x_discrete(labels = c("No Student Loans", "Student Loans")) +
  labs(title = "Credit Card Debt by Student Loan Status",
       x = "Student Loan Status",
       y = "Average Credit Card Debt ($)")
ggplot(project_data, aes(x = factor(has_vehicle_debt), y = ccbal)) +
  geom_bar(stat = "summary", fun = "mean", fill = "steelblue") +
  scale_x_discrete(labels = c("No Vehicle Loans", "Vehicle Loans")) +
  labs(title = "Credit Card Debt by Vehicle Loan Status",
       x = "Vehicle Loan Status",
       y = "Average Credit Card Debt ($)")
ggplot(project_data, aes(x = factor(racecl5), y = ccbal)) +
  geom_bar(stat = "summary", fun = "mean", fill = "steelblue") +
  scale_x_discrete(labels = c("White", "Black", "Hispanic",
                              "Asian", "Other/Multiple")) +
  labs(title = "Average Credit Card Debt by Race and Ethnicity",
       x = "Race and Ethnicity",
       y = "Average Credit Card Debt ($)")
ggplot(project_data, aes(x = factor(racecl5), y = hccbal * 100)) +
  geom_bar(stat = "summary", fun = "mean", fill = "steelblue") +
  scale_x_discrete(labels = c("White", "Black", "Hispanic",
                              "Asian", "Other/Multiple")) +
  labs(title = "Proportion with Credit Card Debt by Race and Ethnicity",
       x = "Race and Ethnicity",
       y = "Percentage with Credit Card Debt")
ggplot(project_data, aes(x = factor(hhsex), y = hccbal * 100)) +
  geom_bar(stat = "summary", fun = "mean", fill = "steelblue") +
  scale_x_discrete(labels = c("Male", "Female")) +
  labs(title = "Credit Card Debt by Gender of Reference Person",
       x = "Gender",
       y = "Percentage with Credit Card Debt")
ggplot(subset(project_data, !is.na(low_liquidity)),
       aes(x = factor(low_liquidity), y = ccbal)) +
  geom_bar(stat = "summary", fun = "mean", fill = "steelblue") +
  scale_x_discrete(labels = c("Higher Liquidity", "Low Liquidity")) +
  labs(title = "Average Credit Card Debt by Liquidity",
       x = "Liquidity Status",
       y = "Average Credit Card Debt ($)")
ggplot(subset(project_data, !is.na(low_liquidity)),
       aes(x = factor(low_liquidity), y = hccbal * 100)) +
  geom_bar(stat = "summary", fun = "mean", fill = "steelblue") +
  scale_x_discrete(labels = c("Higher Liquidity", "Low Liquidity")) +
  labs(title = "Proportion with Credit Card Debt by Liquidity",
       x = "Liquidity Status",
       y = "Percentage with Credit Card Debt")
ggplot(cc_borrowers, aes(x = factor(can_cover_debt))) +
  geom_bar(fill = "steelblue") +
  scale_x_discrete(labels = c("Insufficient Liquid Assets",
                              "Sufficient Liquid Assets")) +
  labs(title = "Ability to Cover Credit Card Debt with Liquid Assets",
       x = "Liquid Assets Relative to Credit Card Balance",
       y = "Number of Records")

# Credit card debt differs across demographic groups.
# Families with low liquidity have higher average debt
# and are more likely to have credit card debt.
# Many families hold credit card debt alongside sufficient
# liquid assets to cover their balances.

# Model 1: Income, age and education

model1 <- lm(ccbal ~ income + age + educ_hs +
               educ_somecoll + educ_college,
             data = project_data)

summary(model1)

# Model 2: Add demographic characteristics

model2 <- lm(ccbal ~ income + age + educ_hs +
               educ_somecoll + educ_college +
               married_dummy + kids + lf +
               female + black + hispanic + asian + other_race,
             data = project_data)

summary(model2)
# Model 3: Add financial characteristics

model3 <- lm(ccbal ~ income + age + educ_hs +
               educ_somecoll + educ_college +
               married_dummy + kids + lf +
               female + black + hispanic + asian + other_race +
               hhouses + has_student_debt + has_vehicle_debt,
             data = project_data)

summary(model3)
# Model 4: Add age squared

model4 <- lm(ccbal ~ income + age + age2 +
               educ_hs + educ_somecoll + educ_college +
               married_dummy + kids + lf +
               female + black + hispanic + asian + other_race +
               hhouses + has_student_debt + has_vehicle_debt,
             data = project_data)

summary(model4)

# Calculate the turning point for age
-coef(model4)["age"] / (2 * coef(model4)["age2"])
# Model 5: Add liquid assets

model5 <- lm(ccbal ~ income + age + age2 +
               educ_hs + educ_somecoll + educ_college +
               married_dummy + kids + lf +
               female + black + hispanic + asian + other_race +
               hhouses + has_student_debt + has_vehicle_debt +
               log_liq,
             data = project_data)

summary(model5)
# Turning point after adding liquid assets
-coef(model5)["age"] / (2 * coef(model5)["age2"])

# Compare R-squared across OLS models
r_squared <- c(
  summary(model1)$r.squared,
  summary(model2)$r.squared,
  summary(model3)$r.squared,
  summary(model4)$r.squared,
  summary(model5)$r.squared
)

barplot(r_squared * 100,
        names.arg = paste("Model", 1:5),
        col = "steelblue",
        main = "R-squared Across OLS Models",
        ylab = "R-squared (%)")

# Model 6: Linear Probability Model

model6 <- lm(hccbal ~ income + age + age2 +
               educ_hs + educ_somecoll + educ_college +
               married_dummy + kids + lf +
               female + black + hispanic + asian + other_race +
               hhouses + has_student_debt + has_vehicle_debt +
               log_liq,
             data = project_data)

summary(model6)

# Model 7: Logit

model7 <- glm(hccbal ~ income + age + age2 +
                educ_hs + educ_somecoll + educ_college +
                married_dummy + kids + lf +
                female + black + hispanic + asian + other_race +
                hhouses + has_student_debt + has_vehicle_debt +
                log_liq,
              data = project_data,
              family = binomial(link = "logit"))

summary(model7)

# Model 7: Logit

model7 <- glm(hccbal ~ income + age + age2 +
                educ_hs + educ_somecoll + educ_college +
                married_dummy + kids + lf +
                female + black + hispanic + asian + other_race +
                hhouses + has_student_debt + has_vehicle_debt +
                log_liq,
              data = project_data,
              family = binomial(link = "logit"))

summary(model7)

# Model 7: Logit

model7 <- glm(hccbal ~ income + age + age2 +
                educ_hs + educ_somecoll + educ_college +
                married_dummy + kids + lf +
                female + black + hispanic + asian + other_race +
                hhouses + has_student_debt + has_vehicle_debt +
                log_liq,
              data = project_data,
              family = binomial(link = "logit"))

summary(model7)

# Check convergence and predicted probabilities
model7$converged
summary(fitted(model7))
model7$converged

# Model 8: Probit

model8 <- glm(hccbal ~ income + age + age2 +
                educ_hs + educ_somecoll + educ_college +
                married_dummy + kids + lf +
                female + black + hispanic + asian + other_race +
                hhouses + has_student_debt + has_vehicle_debt +
                log_liq,
              data = project_data,
              family = binomial(link = "probit"))

# Model 8: Probit

model8 <- glm(hccbal ~ income + age + age2 +
                educ_hs + educ_somecoll + educ_college +
                married_dummy + kids + lf +
                female + black + hispanic + asian + other_race +
                hhouses + has_student_debt + has_vehicle_debt +
                log_liq,
              data = project_data,
              family = binomial(link = "probit"))

summary(model8)

model8$converged
summary(fitted(model8))

# Select one imputation per family
ml_data <- subset(project_data, y1 %% 10 == 1)

# Check the data
dim(ml_data)
length(unique(ml_data$yy1))

# Create training and testing samples
set.seed(123)

train_index <- sample(
  1:nrow(ml_data),
  size = floor(0.75 * nrow(ml_data))
)

train_data <- ml_data[train_index, ]
test_data <- ml_data[-train_index, ]

# Check sample sizes
dim(train_data)
dim(test_data)

# Check distribution of credit card debt
prop.table(table(train_data$hccbal))
prop.table(table(test_data$hccbal))

# Check that no family appears in both samples
length(intersect(train_data$yy1, test_data$yy1))

# install.packages("randomForest")

library(randomForest)

# Model 9: Random Forest
set.seed(123)

model9 <- randomForest(
  factor(hccbal) ~ income + age + age2 +
    educ_hs + educ_somecoll + educ_college +
    married_dummy + kids + lf +
    female + black + hispanic + asian + other_race +
    hhouses + has_student_debt + has_vehicle_debt +
    log_liq,
  data = train_data,
  ntree = 500,
  importance = TRUE
)

print(model9)

# Predict using the testing sample
pred_rf <- predict(model9, newdata = test_data)

# Confusion matrix
table(Actual = test_data$hccbal, Predicted = pred_rf)

# Prediction accuracy
mean(pred_rf == test_data$hccbal)

# Variable importance
importance(model9)

varImpPlot(model9, type = 1,
           main = "Random Forest Variable Importance")

# install.packages("glmnet")
library(glmnet)
# Prepare matrices for LASSO
x_train <- model.matrix(formula(model7), data = train_data)[, -1]
x_test <- model.matrix(formula(model7), data = test_data)[, -1]

y_train <- train_data$hccbal
y_test <- test_data$hccbal

# Model 10: Logistic LASSO
set.seed(123)

model10 <- cv.glmnet(
  x_train,
  y_train,
  family = "binomial",
  alpha = 1,
  nfolds = 10
)

# Plot cross-validation results
plot(model10)

# Selected penalty
model10$lambda.min

# LASSO coefficients
coef(model10, s = "lambda.min")
# Predict using LASSO
prob_lasso <- predict(model10, newx = x_test,
                      s = "lambda.min", type = "response")

pred_lasso <- ifelse(prob_lasso >= 0.5, 1, 0)

# Confusion matrix
table(Actual = y_test, Predicted = pred_lasso)

# Prediction accuracy
mean(pred_lasso == y_test)

# Test the addition of demographic characteristics
anova(model1, model2)

# Test the addition of financial characteristics
anova(model2, model3)

# Test the addition of age squared
anova(model3, model4)

# Test the addition of liquid assets
anova(model4, model5)

# Robustness check: one imputation per family

model5_check <- lm(formula(model5), data = ml_data)
summary(model5_check)

model6_check <- lm(formula(model6), data = ml_data)
summary(model6_check)

# Compare OLS coefficients
cbind(
  Original = coef(model5),
  Robustness = coef(model5_check)
)

# Compare LPM coefficients
cbind(
  Original = coef(model6),
  Robustness = coef(model6_check)
)
