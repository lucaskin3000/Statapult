
################################################################################
# SE375: Statistics for Engineers
# Design of Experiments Project - Statapult
# Team: Inference Invincibles
# CDT Isaiah Bates, CDT Nathan Kan, CDT Lucas Kinkead
# Target Distance: 30 inches
# Experimental Design: 2^3 Full Factorial
################################################################################


# 0. DATA IMPORT AND PREPARATION -----------------------------------------------

### 0.1 Import the Dataset ----

library(readxl)

df <- read_xlsx("SE375 Project Excel .xlsx",
                sheet = "Sheet1",
                range = "A2:E34")


### 0.2 Rename Columns ----

colnames(df) <- c("Run", "Tension", "StopAngle",
                  "Hook", "Distance")


### 0.3 Convert Variables to Factors ----

# Ensure the three experimental factors are categorical

df$Tension <- as.factor(df$Tension)
df$StopAngle <- as.factor(df$StopAngle)
df$Hook <- as.factor(df$Hook)


### 0.4 Inspect the Dataset ----

str(df)
head(df)
summary(df)


################################################################################
# 1. EXPLORATORY DATA ANALYSIS (EDA) --------------------------------------------
################################################################################


### 1.1 Descriptive Statistics ----

# Calculate individual descriptive statistics

nrow(df)
mean(df$Distance)
median(df$Distance)
sd(df$Distance)
min(df$Distance)
max(df$Distance)

# Display descriptive statistics in a table

descriptive_stats <- data.frame(
  Sample_Size = nrow(df),
  Mean = mean(df$Distance),
  Median = median(df$Distance),
  Std_Dev = sd(df$Distance),
  Minimum = min(df$Distance),
  Maximum = max(df$Distance)
)

round(descriptive_stats, 2)


### 1.2 Box Plots by Factor ----

# Display three plots side by side

par(mfrow = c(1, 3))

# Tension Pin

boxplot(Distance ~ Tension, data = df,
        main = "Tension Pin",
        xlab = "Tension Pin Level",
        ylab = "Distance (in)",
        col = "lightblue")

# Stop Angle

boxplot(Distance ~ StopAngle, data = df,
        main = "Stop Angle",
        xlab = "Stop Angle Level",
        ylab = "Distance (in)",
        col = "lightblue")

# Hook Position

boxplot(Distance ~ Hook, data = df,
        main = "Hook Position",
        xlab = "Hook Position Level",
        ylab = "Distance (in)",
        col = "lightblue")

# Reset plot layout

par(mfrow = c(1, 1))


### 1.3 Main Effects ----

#### 1.3.1 Calculate Mean Distance at Each Factor Level ----

tension_means <- aggregate(Distance ~ Tension,
                           data = df, FUN = mean)

stop_means <- aggregate(Distance ~ StopAngle,
                        data = df, FUN = mean)

hook_means <- aggregate(Distance ~ Hook,
                        data = df, FUN = mean)

# Display mean distances

tension_means
stop_means
hook_means


#### 1.3.2 Calculate Main Effects ----

# Main Effect = High-Level Mean - Low-Level Mean
# Low Level = 1
# High Level = 4

tension_effect <- tension_means$Distance[2] -
  tension_means$Distance[1]

stop_effect <- stop_means$Distance[2] -
  stop_means$Distance[1]

hook_effect <- hook_means$Distance[2] -
  hook_means$Distance[1]

# Display main effects in a table

main_effects <- data.frame(
  Factor = c("Tension Pin", "Stop Angle", "Hook Position"),
  Low_Mean = c(tension_means$Distance[1],
               stop_means$Distance[1],
               hook_means$Distance[1]),
  High_Mean = c(tension_means$Distance[2],
                stop_means$Distance[2],
                hook_means$Distance[2]),
  Main_Effect = c(tension_effect,
                  stop_effect,
                  hook_effect)
)

main_effects


#### 1.3.3 Generate Main Effects Plots ----

# Display three plots side by side
# Red dashed line represents the overall mean distance

par(mfrow = c(1, 3))

# Tension Pin Main Effect

plot(c(1, 4), tension_means$Distance,
     type = "b", pch = 19,
     main = "Tension Pin",
     xlab = "Level",
     ylab = "Mean Distance (in)",
     ylim = c(0, 80),
     xaxt = "n")

axis(1, at = c(1, 4))
abline(h = mean(df$Distance), lty = 2, col = "red")

# Stop Angle Main Effect

plot(c(1, 4), stop_means$Distance,
     type = "b", pch = 19,
     main = "Stop Angle",
     xlab = "Level",
     ylab = "Mean Distance (in)",
     ylim = c(0, 80),
     xaxt = "n")

axis(1, at = c(1, 4))
abline(h = mean(df$Distance), lty = 2, col = "red")

# Hook Position Main Effect

plot(c(1, 4), hook_means$Distance,
     type = "b", pch = 19,
     main = "Hook Position",
     xlab = "Level",
     ylab = "Mean Distance (in)",
     ylim = c(0, 80),
     xaxt = "n")

axis(1, at = c(1, 4))
abline(h = mean(df$Distance), lty = 2, col = "red")

# Reset plot layout

par(mfrow = c(1, 1))


### 1.4 Interaction Effects Plots ----

# Nonparallel lines suggest potential interaction effects

par(mfrow = c(1, 3))


#### 1.4.1 Tension Pin x Stop Angle ----

interaction.plot(
  x.factor = df$Tension,
  trace.factor = df$StopAngle,
  response = df$Distance,
  fun = mean,
  type = "b",
  pch = c(19, 17),
  col = c("blue", "red"),
  main = "Tension x Stop",
  xlab = "Tension Pin",
  ylab = "Mean Distance (in)",
  trace.label = "Stop Angle",
  ylim = c(0, 100)
)


#### 1.4.2 Tension Pin x Hook Position ----

interaction.plot(
  x.factor = df$Tension,
  trace.factor = df$Hook,
  response = df$Distance,
  fun = mean,
  type = "b",
  pch = c(19, 17),
  col = c("blue", "red"),
  main = "Tension x Hook",
  xlab = "Tension Pin",
  ylab = "Mean Distance (in)",
  trace.label = "Hook Position",
  ylim = c(0, 100)
)


#### 1.4.3 Stop Angle x Hook Position ----

interaction.plot(
  x.factor = df$StopAngle,
  trace.factor = df$Hook,
  response = df$Distance,
  fun = mean,
  type = "b",
  pch = c(19, 17),
  col = c("blue", "red"),
  main = "Stop x Hook",
  xlab = "Stop Angle",
  ylab = "Mean Distance (in)",
  trace.label = "Hook Position",
  ylim = c(0, 100)
)

# Reset plot layout

par(mfrow = c(1, 1))


################################################################################
# 2. ANALYSIS OF VARIANCE (ANOVA) -----------------------------------------------
################################################################################


### 2.1 Full Factorial Model ----

# Include all three main effects, three two-factor interactions,
# and one three-factor interaction

full_model <- lm(Distance ~ Tension * StopAngle * Hook,
                 data = df)

# Display full factorial regression model

summary(full_model)


### 2.2 Full Factorial ANOVA Table ----

# Conduct ANOVA to evaluate main effects and interactions

aov_mod <- aov(Distance ~ Tension * StopAngle * Hook,
               data = df)

# Display degrees of freedom, sum of squares, mean squares,
# F-statistics, and p-values

summary(aov_mod)


### 2.3 Interpretation of Statistical Significance ----

# Significance Level: alpha = 0.05
# Reject the null hypothesis when p-value < 0.05
# Fail to reject the null hypothesis when p-value >= 0.05
# Interpret statistical significance using the ANOVA table above.


################################################################################
# 3. MODEL SELECTION -----------------------------------------------------------
################################################################################


### 3.1 Selected Full Factorial Model ----

# Retain all main effects and interaction terms

summary(full_model)


### 3.2 Model Performance ----

# Display R-squared, adjusted R-squared, and residual standard error

model_performance <- data.frame(
  R_Squared = summary(full_model)$r.squared,
  Adjusted_R_Squared = summary(full_model)$adj.r.squared,
  Residual_Standard_Error = summary(full_model)$sigma
)

round(model_performance, 4)


### 3.3 Final Regression Equation ----

#### 3.3.1 Original Regression Coefficients ----

# Display coefficients using categorical reference-level coding

coef(full_model)


#### 3.3.2 Code Experimental Factors ----

# A = Tension Pin
# B = Stop Angle
# C = Hook Position
# Low Level (1) = -1
# High Level (4) = +1

df$A <- ifelse(df$Tension == "1", -1, 1)
df$B <- ifelse(df$StopAngle == "1", -1, 1)
df$C <- ifelse(df$Hook == "1", -1, 1)


#### 3.3.3 Coded Full Factorial Model ----

# Fit the full factorial model using coded variables

coded_model <- lm(Distance ~ A * B * C, data = df)

# Display coded regression model summary

summary(coded_model)

# Display coefficients for the final regression equation

coef(coded_model)


################################################################################
# 4. MODEL ASSUMPTIONS AND VALIDATION -------------------------------------------
################################################################################


### 4.1 Normality ----

par(mfrow = c(1, 1))


#### 4.1.1 Normal Q-Q Plot ----

# Evaluate whether residuals approximately follow a normal distribution

plot(full_model, which = 2)


#### 4.1.2 Shapiro-Wilk Normality Test ----

# H0: Errors are normally distributed
# Ha: Errors are not normally distributed
# Significance Level: alpha = 0.05

shapiro.test(full_model$residuals)


### 4.2 Constant Variance ----

#### 4.2.1 Default Residuals vs Fitted Plot ----

# Evaluate whether residuals have approximately constant variance

plot(full_model, which = 1)


#### 4.2.2 Custom Residuals vs Fitted Plot ----

plot(full_model$fitted.values,
     full_model$residuals,
     main = "Residuals vs Fitted Values",
     xlab = "Fitted Values",
     ylab = "Residuals",
     pch = 19)

abline(h = 0, col = "red", lwd = 2)


### 4.3 Independence ----

# Plot residuals against experimental run order
# Assumes spreadsheet row order reflects actual collection order
# Evaluate potential trends, cycles, or systematic patterns

plot(1:nrow(df), full_model$residuals,
     type = "b",
     pch = 19,
     main = "Residuals vs Run Order",
     xlab = "Experimental Run Order",
     ylab = "Residuals (in)")

abline(h = 0, col = "red", lwd = 2)


################################################################################
# END OF ANALYSIS
################################################################################
