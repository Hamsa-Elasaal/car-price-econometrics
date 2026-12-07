# Transcribed from the appendix of car-price-report.pdf (pages 43-60); the code is as it appears there.

# =====================================================================
# Q1: price and the categorical variables
# =====================================================================

#reading the data
library(readxl)
car_data <- read_excel("car_data_for_econometrics.xlsx")
car_data <- car_data_for_econometrics
View(car_data)

# Load necessary packages
install.packages("ggplot2")
install.packages("car")
install.packages("lmtest")
install.packages("sandwich")
install.packages("tseries")
install.packages("olsrr")
library(ggplot2)
library(car)
library(lmtest)
library(sandwich)
library(tseries)
library(olsrr)


# Convert to factor variables if not already
car_data$`car body` <- as.factor(car_data$`car body`)
car_data$`drive wheel` <- as.factor(car_data$`drive wheel`)

# Fit the interaction model
model <- lm(price ~ `car body` * `drive wheel`, data = car_data)

# View the summary
summary(model)


# ------------------------------------------------------------
# OLS Assumptions Testing
# ------------------------------------------------------------

# 1. Linearity (visual check)
plot(model$fitted.values, model$residuals,
    main = "Residuals vs Fitted",
    xlab = "Fitted values",
    ylab = "Residuals")
abline(h = 0, col = "red")

# RESET test (misspecification / functional form)
resettest(model)

# 2. Homoscedasticity
bptest(model)  # Breusch-Pagan test

# 3. Normality of residuals
# Histogram
hist(residuals(model), main = "Histogram of Residuals", col = "skyblue")
# Q-Q plot
qqnorm(residuals(model))
qqline(residuals(model), col = "red")

# 4. Multicollinearity
vif(model)

# 5. Independence of residuals
dwtest(model)

#####################################################################
#trying with top 3 categories

library(dplyr)

filtered_data <- car_data %>%
  filter(`car body` %in% c("sedan", "hatchback", "wagon"))

#Fit the interaction model

model_filtered <- lm(price ~ `car body` * `drive wheel`, data = filtered_data)
summary(model_filtered)

alias(model_filtered)

vif(model_filtered)
# Install if not already installed
install.packages("car")

# Load the package
library(car)

# Compute VIF
alias(model_filtered)
vif(model_filtered)


# 1. Linearity (visual check)
plot(model_filtered$fitted.values, model_filtered$residuals,
    main = "Residuals vs Fitted",
    xlab = "Fitted values",
    ylab = "Residuals")
abline(h = 0, col = "red")

# RESET test (misspecification / functional form)
install.packages("lmtest")

library(lmtest)

resettest(model_filtered)

# 2. Homoscedasticity
bptest(model_filtered)  # Breusch-Pagan test

# 3. Normality of residuals
# Histogram
hist(residuals(model), main = "Histogram of Residuals", col = "skyblue")
# Q-Q plot
qqnorm(residuals(model_filtered))
qqline(residuals(model_filtered), col = "red")

# shapiro-wilk test and anderson darling test
install.packages("nortest")   # Run this once if not installed
library(nortest)

shapiro.test(residuals(model_filtered))
ad.test(residuals(model_filtered))


# 4. Multicollinearity
vif(model_filtered)

# 5. Independence of residuals
dwtest(model)

# Optional: Influence Plot
ols_plot_resid_lev(model)


#############################boxcox
library(MASS)
boxcox(model_filtered)

############## comparison

# Recreate the filtered dataset (if needed)
car_data_filtered <- subset(car_data, `car body` %in% c("hatchback", "sedan", "wagon"))

# Set base categories
car_data_filtered$`car body` <- relevel(car_data_filtered$`car body`, ref = "hatchback")
car_data_filtered$`drive wheel` <- relevel(car_data_filtered$`drive wheel`, ref = "4wd")

# Then run the model
model_main_effects <- lm(price ~ `car body` + `drive wheel`, data = car_data_filtered)
summary(model_main_effects)


####################### fitting other models
########## transformation log
# 1. Add the log-transformed price variable
filtered_data$log_price <- log(filtered_data$price)

# 2. Fit the interaction model using log_price instead of price
model_log_filtered <- lm(log_price ~ `car body` * `drive wheel`, data = filtered_data)

# 3. View the summary of the new model
summary(model_log_filtered)
summary(model_inv_filtered)

# 4. Re-run diagnostic tests on the new model

# Linearity check: Residuals vs Fitted values plot
plot(model_log_filtered$fitted.values, model_log_filtered$residuals,
    main = "Residuals vs Fitted (log model)",
    xlab = "Fitted values",
    ylab = "Residuals")
abline(h = 0, col = "red")

# RESET test for model specification
resettest(model_log_filtered)

# Breusch-Pagan test for homoscedasticity
bptest(model_log_filtered)

# Normality checks
hist(residuals(model_log_filtered), main = "Histogram of Residuals (log model)"
# NOTE: this line runs past the right edge of the appendix page; the col argument is not visible there.
qqnorm(residuals(model_log_filtered))
qqline(residuals(model_log_filtered), col = "red")
install.packages("nortest")
library(nortest)
shapiro.test(residuals(model_log_filtered))
ad.test(residuals(model_log_filtered))

# Multicollinearity check
library(car)
vif(model_log_filtered)

# Independence of residuals (Durbin-watson test)
library(lmtest)
dwtest(model_log_filtered)

# Influence plot
ols_plot_resid_lev(model_log_filtered)

library(MASS)
boxcox(model_log_filtered)


# Load required packages
install.packages(c("sandwich", "lmtest"))
library(sandwich)
library(lmtest)

# Robust standard errors (heteroscedasticity-consistent)
coeftest(model_filtered, vcov = vcovHC(model_filtered, type = "HC1"))


############ square root transformation
# 1. Add the square root of price
filtered_data$sqrt_price <- sqrt(filtered_data$price)

# 2. Fit the model using sqrt_price
model_sqrt_filtered <- lm(sqrt_price ~ `car body` * `drive wheel`, data = filtered_data)


summary(model_sqrt_filtered)

#4. Re-run diagnostic tests on the new model

# Linearity check: Residuals vs Fitted values plot
plot(model_sqrt_filtered$fitted.values, model_sqrt_filtered$residuals,
    main = "Residuals vs Fitted (model_sqrt_filtered)",
    xlab = "Fitted values",
    ylab = "Residuals")
abline(h = 0, col = "red")

# RESET test for model specification
resettest(model_sqrt_filtered)

# Breusch-Pagan test for homoscedasticity
bptest(model_sqrt_filtered)

# Normality checks
hist(residuals(model_sqrt_filtered), main = "Histogram of Residuals (model_sqrt_filtered)", col = "skyblue")
qqnorm(residuals(model_sqrt_filtered))
qqline(residuals(model_sqrt_filtered), col = "red")
install.packages("nortest")
library(nortest)
shapiro.test(residuals(model_sqrt_filtered))
ad.test(residuals(model_sqrt_filtered))

# Multicollinearity check
library(car)
vif(model_sqrt_filtered)

# Independence of residuals (Durbin-watson test)
library(lmtest)
dwtest(model_sqrt_filtered)

# Influence plot
ols_plot_resid_lev(model_sqrt_filtered)


############ transformation inverse
# 1. Add the inverse of price
filtered_data$inv_price <- 1 / filtered_data$price

# 2. Fit the model using inv_price
model_inv_filtered <- lm(inv_price ~ `car body` * `drive wheel`, data = filtered_data)


summary(model_inv_filtered)

#4. Re-run diagnostic tests on the new model

# Linearity check: Residuals vs Fitted values plot
plot(model_inv_filtered$fitted.values, model_inv_filtered$residuals,
    main = "Residuals vs Fitted (model_inv_filtered)",
    xlab = "Fitted values",
    ylab = "Residuals")
abline(h = 0, col = "red")

# RESET test for model specification
resettest(model_sqrt_filtered)

# Breusch-Pagan test for homoscedasticity
bptest(model_inv_filtered)

# Normality checks
hist(residuals(model_inv_filtered), main = "Histogram of Residuals (model_inv_filtered)", col = "skyblue")
qqnorm(residuals(model_inv_filtered))
qqline(residuals(model_inv_filtered), col = "red")
install.packages("nortest")
library(nortest)
shapiro.test(residuals(model_inv_filtered))
ad.test(residuals(model_inv_filtered))


# Multicollinearity check
library(car)
vif(model_inv_filtered)

# Independence of residuals (Durbin-watson test)
library(lmtest)
dwtest(model_inv_filtered)

# Influence plot
ols_plot_resid_lev(model_inv_filtered)


# =====================================================================
# Q2: engine size and the 150 cubic inch threshold
# =====================================================================

# Load necessary packages
install.packages("ggplot2")
install.packages("car")
install.packages("lmtest")
install.packages("sandwich")
install.packages("tseries")
install.packages("olsrr")
install.packages("nortest")
library(ggplot2)
library(car)
library(lmtest)
library(sandwich)
library(tseries)
library(olsrr)
library(nortest)
install.packages("car")
install.packages("GGally")

#loading package
library(car)
library(GGally)

View(carprice)
###########################
attach(carprice)
data <- ('carprice')
names(carprice)

carprice$engine_size <- as.numeric(engine_size)
carprice$price <- as.numeric(price)
str(carprice)
str(carprice$engine_size)
str(carprice$price)
head(carprice)
summary(carprice)

ggplot(data = carprice, aes(x ='engine_size', y = 'price' )) +
  geom_point(alpha = 0.5) +
  labs(title = 'price VS engine_size ', x = "engine_size", y = "price")

threshold = 150
carprice$dummy <- ifelse(carprice$engine_size > threshold, 1, 0)
carprice$interaction <- (carprice$engine_size - threshold) * carprice$dummy
model.piecwise <- lm(price ~ engine_size + interaction, data = carprice)
summary(model.piecwise)

carprice <- subset(carprice, price > 0 & engine_size > 0 )

# ----------------------------------------------
# OLS Assumptions Testing
# ----------------------------------------------

# 1. Linearity (visual check)
plot(model.piecwise$fitted.values, model.piecwise$residuals,
    main = "Residuals vs Fitted",
    xlab = "Fitted values",
    ylab = "Residuals")
abline(h = 0, col = "red")

# 2. RESET test (misspecification / functional form)
resettest(model.piecwise)

# 3. Normality of residuals
# Histogram
hist(residuals(model.piecwise), main = "Histogram of Residuals", col = "skyblue")
# Q-Q plot
qqnorm(residuals(model.piecwise))
qqline(residuals(model.piecwise), col = "red")
# Shapiro-Wilk test and anderson darling test
shapiro.test(residuals(model.piecwise))
ad.test(residuals(model.piecwise))
# 4. Multicollinearity
vif(model.piecwise)

# 5. Independence of residuals
dwtest(model.piecwise)

# NOTE: lines 77-79 of the appendix listing are not visible in the page image.

# correlation matrix
ggpairs(model.piecwise)

###########################
######tying loglog transformation
# 1. Remove rows where price or engine_size is <= 0 (log not defined for 0 or negative)
carprice <- subset(carprice, price > 0 & engine_size > 0)

# 2. Create log-transformed variables
carprice$log_price <- log(carprice$price)
carprice$log_engine_size <- log(carprice$engine_size)

# 3. Define breakpoint on original engine_size scale (e.g., 150)
threshold <- log(150)  # log threshold because predictor is now log-transformed

# 4. Create dummy and interaction terms based on log_engine_size
carprice$dummy <- ifelse(carprice$log_engine_size > threshold, 1, 0)
carprice$interaction <- (carprice$log_engine_size - threshold) * carprice$dummy

# 5. Fit the log-log piecewise model
model.loglog_piecewise <- lm(log_price ~ log_engine_size + interaction, data = carprice)

# 6. View model summary
summary(model.loglog_piecewise)

# NOTE: lines 104-105 of the appendix listing are not visible in the page image.

#checking ols ass
# 1. Linearity (visual check)
plot(model.loglog_piecewise$fitted.values, model.loglog_piecewise$residuals,
    main = "Residuals vs Fitted",
    xlab = "Fitted values",
    ylab = "Residuals")
abline(h = 0, col = "red")

# RESET test (misspecification / functional form)
resettest(model.loglog_piecewise)


# 3. Normality of residuals
# Histogram
hist(residuals(model.loglog_piecewise), main = "Histogram of Residuals", col = "skyblue")
# Q-Q plot
qqnorm(residuals(model.loglog_piecewise))
qqline(residuals(model.loglog_piecewise), col = "red")
# Shapiro-Wilk test
shapiro.test(residuals(model.loglog_piecewise))
ad.test(residuals(model.loglog_piecewise))
# 4. Multicollinearity
vif(model.loglog_piecewise)

# 5. Independence of residuals
dwtest(model.loglog_piecewise)

# NOTE: lines 132-133 of the appendix listing are not visible in the page image.

##############multiple
# Define threshold and interaction
threshold <- 150
carprice$dummy <- ifelse(carprice$engine_size > threshold, 1, 0)
carprice$interaction <- (carprice$engine_size - threshold) * carprice$dummy

# Create multiplicative predictor
carprice$product_term <- carprice$engine_size * carprice$interaction

# Fit the model with multiplicative term
model_mult <- lm(price ~ product_term, data = carprice)
summary(model_mult)

# 1. Linearity (visual check)
plot(model_mult$fitted.values, model_mult$residuals,
    main = "Residuals vs Fitted",
    xlab = "Fitted values",
    ylab = "Residuals")
abline(h = 0, col = "red")

# RESET test (misspecification / functional form)
resettest(model_mult)

# 3. Normality of residuals
# Histogram
hist(residuals(model_mult), main = "Histogram of Residuals", col = "skyblue")
# Q-Q plot
qqnorm(residuals(model_mult))
qqline(residuals(model_mult), col = "red")
# Shapiro-Wilk test
shapiro.test(residuals(model_mult))
ad.test(residuals(model_mult))
# 4. Multicollinearity
vif(model_mult)

# 5. Independence of residuals
dwtest(model_mult)

carprice$sqrt_price <- sqrt(carprice$price)

###########################################sqrt
threshold = 150
carprice$dummy <- ifelse(carprice$engine_size > threshold, 1, 0)
carprice$interaction <- (carprice$engine_size - threshold) * carprice$dummy
model_sqrt <- lm(sqrt_price ~ engine_size + interaction, data = carprice)
summary(model_sqrt)

# 1. Linearity (visual check)
plot(model_sqrt$fitted.values, model_sqrt$residuals,
    main = "Residuals vs Fitted",
    xlab = "Fitted values",
    ylab = "Residuals")
abline(h = 0, col = "red")

# 2. RESET test (misspecification / functional form)
resettest(model_sqrt)
# 3. Normality of residuals
# Histogram
hist(residuals(model_sqrt), main = "Histogram of Residuals", col = "skyblue")
# Q-Q plot
qqnorm(residuals(model_sqrt))
qqline(residuals(model_sqrt), col = "red")
# Shapiro-Wilk test and anderson darling test
shapiro.test(residuals(model_sqrt))
ad.test(residuals(model_sqrt))
# 4. Multicollinearity
vif(model_sqrt)
# 5. Independence of residuals
dwtest(model_sqrt)

# NOTE: line 205 of the appendix listing is not visible in the page image.

###########################################
carprice$inv_price <- 1 / carprice$price
threshold = 150
carprice$dummy <- ifelse(carprice$engine_size > threshold, 1, 0)
carprice$interaction <- (carprice$engine_size - threshold) * carprice$dummy
model_inv <- lm(inv_price ~ engine_size + interaction, data = carprice)
summary(model_inv)

# 1. Linearity (visual check)
plot(model_inv$fitted.values, model_inv$residuals,
    main = "Residuals vs Fitted",
    xlab = "Fitted values",
    ylab = "Residuals")
abline(h = 0, col = "red")

# 2. RESET test (misspecification / functional form)
resettest(model_inv)
# 3. Normality of residuals
# Histogram
hist(residuals(model_inv), main = "Histogram of Residuals", col = "skyblue")
# Q-Q plot
qqnorm(residuals(model_inv))
qqline(residuals(model_inv), col = "red")
# Shapiro-Wilk test and anderson darling test
shapiro.test(residuals(model_inv))
ad.test(residuals(model_inv))
# 4. Multicollinearity
vif(model_inv)
# 5. Independence of residuals
dwtest(model_inv)


##########################################invsqr
carprice$inv_sqrt_price <- 1 / sqrt(carprice$price)
threshold = 150
carprice$dummy <- ifelse(carprice$engine_size > threshold, 1, 0)
carprice$interaction <- (carprice$engine_size - threshold) * carprice$dummy
model_inv_sqrt <- lm(inv_sqrt_price ~ engine_size + interaction, data = carprice)
summary(model_inv_sqrt)

# 1. Linearity (visual check)
plot(model_inv_sqrt$fitted.values, model_inv_sqrt$residuals,
    main = "Residuals vs Fitted",
    xlab = "Fitted values",
    ylab = "Residuals")
abline(h = 0, col = "red")

# 2. RESET test (misspecification / functional form)
resettest(model_inv_sqrt)
# 3. Normality of residuals
# Histogram
hist(residuals(model_inv_sqrt), main = "Histogram of Residuals", col = "skyblue")
# Q-Q plot
qqnorm(residuals(model_inv_sqrt))
qqline(residuals(model_inv_sqrt), col = "red")
# Shapiro-Wilk test and anderson darling test
shapiro.test(residuals(model_inv_sqrt))
ad.test(residuals(model_inv_sqrt))
# 4. Multicollinearity
vif(model_inv_sqrt)
# 5. Independence of residuals
dwtest(model_inv_sqrt)


######################inv square
carprice$inv_sq_price <- 1 / (carprice$price^2)

carprice$inv_sq_price <- 1 / carprice$price
threshold = 150
carprice$dummy <- ifelse(carprice$engine_size > threshold, 1, 0)
carprice$interaction <- (carprice$engine_size - threshold) * carprice$dummy
model_inv_sq <- lm(inv_sq_price ~ engine_size + interaction, data = carprice)
summary(model_inv_sq)

# 1. Linearity (visual check)
plot(model_inv_sq$fitted.values, model_inv_sq$residuals,
    main = "Residuals vs Fitted",
    xlab = "Fitted values",
    ylab = "Residuals")
abline(h = 0, col = "red")

# 2. RESET test (misspecification / functional form)
resettest(model_inv_sq)
# 3. Normality of residuals
# Histogram
hist(residuals(model_inv_sq), main = "Histogram of Residuals", col = "skyblue")
# Q-Q plot
qqnorm(residuals(model_inv_sq))
qqline(residuals(model_inv_sq), col = "red")
# Shapiro-Wilk test and anderson darling test
shapiro.test(residuals(model_inv_sq))
ad.test(residuals(model_inv_sq))
# 4. Multicollinearity
vif(model_inv_sq)
# 5. Independence of residuals
dwtest(model_inv_sq)


######################################boxcox
library(MASS)
boxcox(model.piecwise)


######################################log

carprice$log_price <- log(carprice$price)

threshold = 150
carprice$dummy <- ifelse(carprice$engine_size > threshold, 1, 0)
carprice$interaction <- (carprice$engine_size - threshold) * carprice$dummy
model_log <- lm(log_price ~ engine_size + interaction, data = carprice)
summary(model_log)

carprice <- subset(carprice, price > 0 & engine_size > 0 )

# ----------------------------------------------
# OLS Assumptions Testing
# ----------------------------------------------

# 1. Linearity (visual check)
plot(model_log$fitted.values, model_log$residuals,
    main = "Residuals vs Fitted",
    xlab = "Fitted values",
    ylab = "Residuals")
abline(h = 0, col = "red")

# 2. RESET test (misspecification / functional form)
resettest(model_log)

# 3. Normality of residuals
# Histogram
hist(residuals(model_log), main = "Histogram of Residuals", col = "skyblue")
# Q-Q plot
qqnorm(residuals(model_log))
qqline(residuals(model_log), col = "red")
# Shapiro-Wilk test and anderson darling test
shapiro.test(residuals(model_log))
ad.test(residuals(model_log))
# 4. Multicollinearity
vif(model_log)
# 5. Independence of residuals
dwtest(model_log)

###################robust This corrects your inference (standard errors, t-values, and
#even if the original OLS assumptions were violated.
coeftest(model_log, vcov = vcovHC(model_log, type = "HC1"))
# NOTE: line 345 runs past the right edge of the appendix page; its ending is not visible there.


# =====================================================================
# Q3: price and horsepower, simultaneity and 2SLS
# =====================================================================

# Install if not already installed
install.packages("AER")
install.packages("readr")
install.packages("dplyr")

# Load packages
library(AER)
library(readr)
library(dplyr)
data <- read_excel("edit_car_for_eco.xlsx", sheet = 1)
# View first few rows
head(data)
data <- data %>%
  rename(
    price = `price`,
    horsepower = `horse power`,
    engine_size = `engine size`,
    car_body = `car body`,
    drive_wheel = `drive wheel`,
    door_number = `door number`,
    citympg = `citympg` )
model_2sls <- ivreg(price ~ horsepower + engine_size + car_body + drive_wheel |
                    engine_size + citympg + car_body + drive_wheel,
                    data = data)
fitted_vals <- fitted(model_2sls)
residual_vals <- resid(model_2sls)

# Create the plot
plot(fitted_vals, residual_vals,
    xlab = "Fitted values",
    ylab = "Residuals",
    main = "Residuals vs Fitted Values",
    pch = 20, col = "darkblue")
abline(h = 0, col = "red", lwd = 2)
RESET test (misspecification / functional form)
resettest(model_2sls)

# 2. Homoscedasticity
bptest(model_2sls)  # Breusch-Pagan test

# 3. Normality of residuals
# Histogram
hist(residuals(model_2sls), main = "Histogram of Residuals", col = "skyblue")
# Q-Q plot
qqnorm(residuals(model_2sls))
qqline(residuals(model_2sls), col = "red")
# Shapiro-Wilk test
shapiro.test(residuals(model_2sls))

# 4. Multicollinearity
vif(model_2sls)

# 5. Independence of residuals
dwtest(model_2sls)

# Optional: Influence Plot
ols_plot_resid_lev(model_2sls)
summary(model_2sls)

model_hp <- lm(horsepower ~ engine_size + citympg + car_body, data = data)
summary(model_hp)
  # Residuals vs Fitted


model_2sls <- ivreg(price ~ horsepower + engine_size + car_body + drive_wheel |
                    engine_size + citympg + car_body + drive_wheel,
                    data = data)

summary(model_2sls)

model_hp <- lm(horsepower ~ engine_size + citympg + car_body, data = data)
summary(model_hp)

# Load necessary package
library(Matrix)
# Full instrument matrix: all exogenous variables in the system
Z <- model.matrix(~ engine_size + citympg + car_body + drive_wheel, data = data)
# Excluded instruments from Equation 1 (only citympg)
Z_excluded_eq1 <- model.matrix(~ citympg, data = data)
# Check rank of excluded instruments for Equation 1
rankMatrix(Z_excluded_eq1)
# Excluded instruments from Equation 2 (only drive_wheel)
Z_excluded_eq2 <- model.matrix(~ drive_wheel, data = data)

# Check rank of excluded instruments for Equation 2
rankMatrix(Z_excluded_eq2)

# Regress horsepower on all exogenous variables (instruments)
reduced_form <- lm(horsepower ~ engine_size + citympg + car_body + drive_wheel, data = data)

# Save predicted horsepower and residuals from this model
data$horsepower_hat <- fitted(reduced_form)
data$resid_hp <- residuals(reduced_form)
# Regress price on horsepower and exogenous variables + residual
hausman_test_model <- lm(price ~ horsepower + engine_size + car_body + drive_wheel + resid_hp, data = data)

summary(hausman_test_model)

data$log_price <- log(data$price)
data$log_horsepower <- log(data$horsepower)
data$log_engine_size <- log(data$engine_size)
data$log_citympg <- log(data$citympg)

# 2SLS estimation for log-log model
model_log2sls <- ivreg(
  log_price ~ log_horsepower + log_engine_size + car_body + drive_wheel |
    log_engine_size + log_citympg + car_body + drive_wheel,
  data = data
)

summary(model_log2sls)


plot(fitted(model_log2sls), resid(model_log2sls))
abline(h = 0, col = "red")

hist(resid(model_log2sls), breaks = 30)
qqnorm(resid(model_log2sls)); qqline(resid(model_log2sls), col = "blue")

library(car)
vif(model_log2sls)
er`,
citympg = `citympg` )
model_2sls <- ivreg(price ~ horsepower + engine_size + car_body + drive_wheel |
                    engine_size + citympg + car_body + drive_wheel,
                    data = data)

# [transcription note: lines 139-140 of the appendix listing are not visible
#  at the page boundary here - check against the original notebook]

model_ols <- lm(log_price ~ log_horsepower + log_engine_size + car_body + drive_wheel, data = data)
library(AER)

model_log_ols <- lm(log_price ~ log_horsepower + log_engine_size + car_body
                    + drive_wheel, data = data)

model_log_2sls <- ivreg(log_price ~ log_horsepower + log_engine_size +
                        car_body + drive_wheel |
                        log_engine_size + log_citympg + car_body +
                        drive_wheel, data = data)

library(AER)
hausman.test(model_log_2sls, model_log_ols)

install.packages("AER")

library(AER)

data$log_price <- log(data$price)
data$log_horsepower <- log(data$horsepower)
data$log_engine_size <- log(data$engine_size)
data$log_citympg <- log(data$citympg)

model_log2sls <- ivreg(
  log_price ~ log_horsepower + log_engine_size + car_body + drive_wheel |
    log_engine_size + log_citympg + car_body + drive_wheel,
  data = data
)

model_ols <- lm(
  log_price ~ log_horsepower + log_engine_size + car_body + drive_wheel,
  data = data
)

hausman.test(model_log2sls, model_ols)

par(mfrow = c(1, 2))
plot(fitted(model_log2sls), resid(model_log2sls),
     main = "Residuals vs Fitted", xlab = "Fitted", ylab = "Residuals")
abline(h = 0, col = "red")

hist(resid(model_log2sls), breaks = 30, main = "Histogram of Residuals")

qqnorm(resid(model_log2sls))
qqline(resid(model_log2sls), col = "blue")

library(AER)

# Step 1: Reduced form regression with log(horsepower) on exogenous variables (instruments)
# [transcription note: this line runs past the right edge of the appendix page; the
#  formula is cut off after "... + drive_wheel" and is completed here as in the pattern
#  used by reduced_form above]
reduced_form_log <- lm(log_horsepower ~ log_engine_size + log_citympg + car_body + drive_wheel, data = data)

# Step 2: Save residuals from this reduced form
data$resid_log_hp <- residuals(reduced_form_log)

# Step 3: Main regression with log(price) on log(horsepower), exogenous vars, and residuals
# [transcription note: this line also runs past the right edge; the regressor list is cut
#  off after "car_body + drive_wheel" - resid_log_hp is included as in Step 3's description]
hausman_test_model_log <- lm(log_price ~ log_horsepower + log_engine_size + car_body + drive_wheel + resid_log_hp, data = data)

# Step 4: Summary to check significance of resid_log_hp
summary(hausman_test_model_log)
