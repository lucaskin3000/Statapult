# Import the dataset
library(readxl)

df <- read_xlsx("SE375 Project Excel .xlsx",
                sheet = "Sheet1",
                range = "A2:E34")

# Rename columns to make them easier to reference
colnames(df) <- c("Run", "Tension", "StopAngle",
                  "Hook", "Distance")

# Ensure the factors are categorical
df$Tension <- as.factor(df$Tension)
df$StopAngle <- as.factor(df$StopAngle)
df$Hook <- as.factor(df$Hook)

# Inspect the data
str(df)
head(df)
summary(df)

# 1.1 Descriptive Statistics

nrow(df)
mean(df$Distance)
median(df$Distance)
sd(df$Distance)
min(df$Distance)
max(df$Distance)

#Table
descriptive_stats <- data.frame(
  Sample_Size = nrow(df),
  Mean = mean(df$Distance),
  Median = median(df$Distance),
  Std_Dev = sd(df$Distance),
  Minimum = min(df$Distance),
  Maximum = max(df$Distance)
)

round(descriptive_stats, 2)

# 1.2 Box Plots by Factor

par(mfrow = c(1,3))

boxplot(Distance ~ Tension, data = df,
        main = "Tension Pin",
        xlab = "Tension Pin Level",
        ylab = "Distance (in)",
        col = "lightblue")

boxplot(Distance ~ StopAngle, data = df,
        main = "Stop Angle",
        xlab = "Stop Angle Level",
        ylab = "Distance (in)",
        col = "lightblue")

boxplot(Distance ~ Hook, data = df,
        main = "Hook Position",
        xlab = "Hook Position Level",
        ylab = "Distance (in)",
        col = "lightblue")

par(mfrow = c(1,1))

# 1.3 Main Effects

tension_means <- aggregate(Distance ~ Tension,
                           data = df, FUN = mean)

stop_means <- aggregate(Distance ~ StopAngle,
                        data = df, FUN = mean)

hook_means <- aggregate(Distance ~ Hook,
                        data = df, FUN = mean)

tension_means
stop_means
hook_means

# Calculate high-level mean minus low-level mean

tension_effect <- tension_means$Distance[2] -
  tension_means$Distance[1]

stop_effect <- stop_means$Distance[2] -
  stop_means$Distance[1]

hook_effect <- hook_means$Distance[2] -
  hook_means$Distance[1]

# Display results in a table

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

# Generate main effects plots

par(mfrow = c(1,3))

plot(c(1,4), tension_means$Distance,
     type = "b", pch = 19,
     main = "Tension Pin",
     xlab = "Level",
     ylab = "Mean Distance (in)",
     ylim = c(0,80),
     xaxt = "n")
axis(1, at = c(1,4))
abline(h = mean(df$Distance), lty = 2, col = "red")

plot(c(1,4), stop_means$Distance,
     type = "b", pch = 19,
     main = "Stop Angle",
     xlab = "Level",
     ylab = "Mean Distance (in)",
     ylim = c(0,80),
     xaxt = "n")
axis(1, at = c(1,4))
abline(h = mean(df$Distance), lty = 2, col = "red")

plot(c(1,4), hook_means$Distance,
     type = "b", pch = 19,
     main = "Hook Position",
     xlab = "Level",
     ylab = "Mean Distance (in)",
     ylim = c(0,80),
     xaxt = "n")
axis(1, at = c(1,4))
abline(h = mean(df$Distance), lty = 2, col = "red")

par

# 1.4 Interaction Effects Plots

par(mfrow = c(1,3))

# Tension Pin x Stop Angle

interaction.plot(
  x.factor = df$Tension,
  trace.factor = df$StopAngle,
  response = df$Distance,
  fun = mean,
  type = "b",
  pch = c(19,17),
  col = c("blue","red"),
  main = "Tension x Stop",
  xlab = "Tension Pin",
  ylab = "Mean Distance (in)",
  trace.label = "Stop Angle",
  ylim = c(0,100)
)

# Tension Pin x Hook Position

interaction.plot(
  x.factor = df$Tension,
  trace.factor = df$Hook,
  response = df$Distance,
  fun = mean,
  type = "b",
  pch = c(19,17),
  col = c("blue","red"),
  main = "Tension x Hook",
  xlab = "Tension Pin",
  ylab = "Mean Distance (in)",
  trace.label = "Hook Position",
  ylim = c(0,100)
)

# Stop Angle x Hook Position

interaction.plot(
  x.factor = df$StopAngle,
  trace.factor = df$Hook,
  response = df$Distance,
  fun = mean,
  type = "b",
  pch = c(19,17),
  col = c("blue","red"),
  main = "Stop x Hook",
  xlab = "Stop Angle",
  ylab = "Mean Distance (in)",
  trace.label = "Hook Position",
  ylim = c(0,100)
)

par(mfrow = c(1,1))

# 2.1 Full Factorial Model

full_model <- lm(Distance ~ Tension * StopAngle * Hook,
                 data = df)

summary(full_model)

# 2.2 Full Factorial ANOVA

aov_mod <- aov(Distance ~ Tension * StopAngle * Hook,
               data = df)

summary(aov_mod)

# 3.1 Selected Full Factorial Model

summary(full_model)

model_performance <- data.frame(
  R_Squared = summary(full_model)$r.squared,
  Adjusted_R_Squared = summary(full_model)$adj.r.squared,
  Residual_Standard_Error = summary(full_model)$sigma
)

round(model_performance, 4)

# 3.3 Regression Coefficients

coef(full_model)

# Code factors as -1 (low) and +1 (high)

df$A <- ifelse(df$Tension == "1", -1, 1)
df$B <- ifelse(df$StopAngle == "1", -1, 1)
df$C <- ifelse(df$Hook == "1", -1, 1)

# Fit the coded full factorial model

coded_model <- lm(Distance ~ A * B * C, data = df)

summary(coded_model)
coef(coded_model)
# 4.1 Normality

par(mfrow = c(1,1))

# Normal Q-Q Plot
plot(full_model, which = 2)

# Shapiro-Wilk Normality Test
shapiro.test(full_model$residuals)

# 4.2 Constant Variance

plot(full_model, which = 1)

plot(full_model$fitted.values,
     full_model$residuals,
     main = "Residuals vs Fitted Values",
     xlab = "Fitted Values",
     ylab = "Residuals",
     pch = 19)

abline(h = 0, col = "red", lwd = 2)

# 4.3 Independence

plot(1:nrow(df), full_model$residuals,
     type = "b",
     pch = 19,
     main = "Residuals vs Run Order",
     xlab = "Experimental Run Order",
     ylab = "Residuals (in)")

abline(h = 0, col = "red", lwd = 2)
