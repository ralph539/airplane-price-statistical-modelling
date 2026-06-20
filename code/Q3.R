###############################################
## SMDE First Assignment - Question 3
###############################################

if (!dir.exists("figures_q3")) dir.create("figures_q3")
set.seed(123)

library(lmtest)
library(car)

data <- read.csv("airplane_price_dataset.csv", check.names = FALSE, stringsAsFactors = FALSE)
names(data) <- trimws(names(data))

data$Model <- factor(trimws(data$Model))
data$EngineType <- factor(trimws(data$EngineType))
data$SalesRegion <- factor(trimws(data$SalesRegion))

num_vars <- c("ProductionYear","NumberofEngines","Capacity","Range(km)",
              "FuelConsumption(L/h)","HourlyMaintenance($)","Age","Price($)")
for (v in num_vars) data[[v]] <- as.numeric(data[[v]])

data$log_price <- ifelse(data$`Price($)` > 0, log10(data$`Price($)`), NA)

predictors <- c("ProductionYear","NumberofEngines","Capacity",
                "Range(km)","FuelConsumption(L/h)","HourlyMaintenance($)","Age")

## 3.a)
results <- data.frame()

for (p in predictors) {
  x <- data[[p]]

  # Price ~ x
  df1 <- data.frame(y = data$`Price($)`, x = x)
  df1 <- df1[complete.cases(df1),]
  if (nrow(df1) >= 30 && sd(df1$x) > 0) {
    fit <- lm(y ~ x, data = df1)
    s <- summary(fit)
    results <- rbind(results, data.frame(model = "Price~x", predictor = p,
      r2 = s$r.squared, adj_r2 = s$adj.r.squared, aic = AIC(fit)))
  }

  # logPrice ~ x
  df2 <- data.frame(y = data$log_price, x = x)
  df2 <- df2[complete.cases(df2),]
  if (nrow(df2) >= 30 && sd(df2$x) > 0) {
    fit <- lm(y ~ x, data = df2)
    s <- summary(fit)
    results <- rbind(results, data.frame(model = "logPrice~x", predictor = p,
      r2 = s$r.squared, adj_r2 = s$adj.r.squared, aic = AIC(fit)))
  }

  # logPrice ~ log(x)
  xlog <- ifelse(x > 0, log10(x), NA)
  df3 <- data.frame(y = data$log_price, x = xlog)
  df3 <- df3[complete.cases(df3),]
  if (nrow(df3) >= 30 && sd(df3$x) > 0) {
    fit <- lm(y ~ x, data = df3)
    s <- summary(fit)
    results <- rbind(results, data.frame(model = "logPrice~logX", predictor = p,
      r2 = s$r.squared, adj_r2 = s$adj.r.squared, aic = AIC(fit)))
  }
}

results <- results[order(results$aic),]
head(results, 10)

best_pred <- results$predictor[1]
best_type <- results$model[1]

# fit best
df_best <- data.frame(y = data$log_price,
                      x = ifelse(data[[best_pred]] > 0, log10(data[[best_pred]]), NA))
df_best <- df_best[complete.cases(df_best),]
best_slr <- lm(y ~ x, data = df_best)
summary(best_slr)

# assumptions
res <- residuals(best_slr)
if (length(res) > 5000) shapiro.test(sample(res, 5000)) else shapiro.test(res)
bptest(best_slr)
dwtest(best_slr, alternative = "two.sided")

# scatter
png("figures_q3/Q3a_scatter_best_simple.png", width = 900, height = 650)
plot(df_best$x, df_best$y, xlab = best_pred, ylab = "log10(Price)",
     main = paste("Best simple regression: log10(Price) ~", best_pred),
     pch = 19, col = "steelblue")
abline(best_slr, col = 2, lwd = 2)
dev.off()

# diagnostics
png("figures_q3/Q3a_best_simple_diagnostics.png", width = 1100, height = 900)
par(mfrow = c(2, 2))
plot(best_slr, pch = 19, col = "steelblue")
par(mfrow = c(1, 1))
dev.off()

# qq residuals
png("figures_q3/Q3a_best_simple_qq_resid.png", width = 900, height = 700)
qqnorm(residuals(best_slr), main = "Q-Q plot (residuals)", pch = 19, col = "steelblue")
qqline(residuals(best_slr), col = 2, lwd = 2)
dev.off()

## 3.b)
pair_results <- data.frame()

for (i in 1:(length(predictors) - 1)) {
  for (j in (i + 1):length(predictors)) {
    p1 <- predictors[i]; p2 <- predictors[j]

    # logPrice ~ x1 + x2
    df <- data.frame(y = data$log_price, x1 = data[[p1]], x2 = data[[p2]])
    df <- df[complete.cases(df),]
    if (nrow(df) >= 30 && sd(df$x1) > 0 && sd(df$x2) > 0) {
      fit <- lm(y ~ x1 + x2, data = df)
      pair_results <- rbind(pair_results,
        data.frame(type = "linear", p1 = p1, p2 = p2,
                   adj_r2 = summary(fit)$adj.r.squared, aic = AIC(fit)))
    }

    # logPrice ~ log(x1) + log(x2)
    xl1 <- ifelse(data[[p1]] > 0, log10(data[[p1]]), NA)
    xl2 <- ifelse(data[[p2]] > 0, log10(data[[p2]]), NA)
    df2 <- data.frame(y = data$log_price, x1 = xl1, x2 = xl2)
    df2 <- df2[complete.cases(df2),]
    if (nrow(df2) >= 30 && sd(df2$x1) > 0 && sd(df2$x2) > 0) {
      fit <- lm(y ~ x1 + x2, data = df2)
      pair_results <- rbind(pair_results,
        data.frame(type = "loglog", p1 = p1, p2 = p2,
                   adj_r2 = summary(fit)$adj.r.squared, aic = AIC(fit)))
    }
  }
}

pair_results <- pair_results[order(pair_results$aic),]
head(pair_results, 10)

bp1 <- pair_results$p1[1]
bp2 <- pair_results$p2[1]
btype <- pair_results$type[1]

# fit best pair
if (btype == "loglog") {
  df_b <- data.frame(y = data$log_price,
    x1 = ifelse(data[[bp1]] > 0, log10(data[[bp1]]), NA),
    x2 = ifelse(data[[bp2]] > 0, log10(data[[bp2]]), NA))
} else {
  df_b <- data.frame(y = data$log_price, x1 = data[[bp1]], x2 = data[[bp2]])
}
df_b <- df_b[complete.cases(df_b),]

best_2pred <- lm(y ~ x1 + x2, data = df_b)
summary(best_2pred)

# compare
cat("Simple model AIC:", AIC(best_slr), "adj-R2:", summary(best_slr)$adj.r.squared, "\n")
cat("2-pred model AIC:", AIC(best_2pred), "adj-R2:", summary(best_2pred)$adj.r.squared, "\n")

# assumptions
bptest(best_2pred)
dwtest(best_2pred, alternative = "two.sided")

# diagnostics
png("figures_q3/Q3b_best_two_predictors_diagnostics.png", width = 1100, height = 900)
par(mfrow = c(2, 2))
plot(best_2pred, pch = 19, col = "steelblue")
par(mfrow = c(1, 1))
dev.off()

png("figures_q3/Q3b_best_two_predictors_qq_resid.png", width = 900, height = 700)
qqnorm(residuals(best_2pred), main = "Q-Q (2-predictor model)", pch = 19, col = "steelblue")
qqline(residuals(best_2pred), col = 2, lwd = 2)
dev.off()

## 3.c)
mg <- as.character(data$Model)
mg <- ifelse(grepl("^Airbus", mg), "Airbus",
        ifelse(grepl("^Boeing", mg), "Boeing", "Other"))
data$ModelGroup <- factor(mg, levels = c("Other","Airbus","Boeing"))

if (btype == "loglog") {
  df_c <- data.frame(y = data$log_price,
    x1 = ifelse(data[[bp1]] > 0, log10(data[[bp1]]), NA),
    x2 = ifelse(data[[bp2]] > 0, log10(data[[bp2]]), NA),
    ModelGroup = data$ModelGroup)
} else {
  df_c <- data.frame(y = data$log_price, x1 = data[[bp1]], x2 = data[[bp2]],
                     ModelGroup = data$ModelGroup)
}
df_c <- df_c[complete.cases(df_c),]

# without vs with ModelGroup
fit_no_grp <- lm(y ~ x1 + x2, data = df_c)
fit_with_grp <- lm(y ~ x1 + x2 + ModelGroup, data = df_c)

summary(fit_no_grp)
summary(fit_with_grp)

# nested F-test
anova(fit_no_grp, fit_with_grp)
cat("AIC without group:", AIC(fit_no_grp), "\n")
cat("AIC with group:", AIC(fit_with_grp), "\n")

# multicollinearity
vif(fit_with_grp)

# choose final
anp <- anova(fit_no_grp, fit_with_grp)$`Pr(>F)`[2]
use_grp <- !is.na(anp) && anp < 0.05 && AIC(fit_with_grp) < AIC(fit_no_grp)
final_model <- if (use_grp) fit_with_grp else fit_no_grp
summary(final_model)

# diagnostics
png("figures_q3/Q3c_with_modelgroup_diagnostics.png", width = 1100, height = 900)
par(mfrow = c(2, 2))
plot(fit_with_grp, pch = 19, col = "steelblue")
par(mfrow = c(1, 1))
dev.off()

png("figures_q3/Q3c_with_modelgroup_qq_resid.png", width = 900, height = 700)
qqnorm(residuals(fit_with_grp), pch = 19, col = "steelblue")
qqline(residuals(fit_with_grp), col = 2, lwd = 2)
dev.off()

## 3.d)
# normality
res <- residuals(final_model)
if (length(res) > 5000) shapiro.test(sample(res, 5000)) else shapiro.test(res)

# homoscedasticity + independence
bptest(final_model)
dwtest(final_model, alternative = "two.sided")

# influence
cooks <- cooks.distance(final_model)
head(sort(cooks, decreasing = TRUE), 10)

png("figures_q3/Q3d_cooks_distance.png", width = 1000, height = 600)
plot(cooks, type = "h", main = "Cook's distance",
     ylab = "Cook's D", col = "steelblue")
abline(h = 4/length(cooks), col = 2, lty = 2, lwd = 2)
dev.off()

png("figures_q3/Q3d_final_diagnostics.png", width = 1100, height = 900)
par(mfrow = c(2, 2))
plot(final_model, pch = 19, col = "steelblue")
par(mfrow = c(1, 1))
dev.off()

png("figures_q3/Q3d_final_qq_resid.png", width = 900, height = 700)
qqnorm(residuals(final_model), pch = 19, col = "steelblue")
qqline(residuals(final_model), col = 2, lwd = 2)
dev.off()

# train/test
n <- nrow(df_c)
idx <- sample(n)
n_train <- floor(0.7 * n)
train <- df_c[idx[1:n_train],]
test <- df_c[idx[(n_train + 1):n],]

if (use_grp) {
  fit_tt <- lm(y ~ x1 + x2 + ModelGroup, data = train)
} else {
  fit_tt <- lm(y ~ x1 + x2, data = train)
}

pred_test <- predict(fit_tt, newdata = test)
rmse_test <- sqrt(mean((test$y - pred_test)^2))
ss_res <- sum((test$y - pred_test)^2)
ss_tot <- sum((test$y - mean(test$y))^2)
r2_test <- 1 - ss_res / ss_tot

cat("Test RMSE:", rmse_test, "\n")
cat("Test R2:", r2_test, "\n")

# pred vs obs
png("figures_q3/Q3d_pred_vs_obs_test.png", width = 900, height = 650)
plot(test$y, pred_test,
     xlab = "Observed log10(Price)", ylab = "Predicted log10(Price)",
     main = "Test set: observed vs predicted", pch = 19, col = "steelblue")
abline(0, 1, col = 2, lwd = 2)
dev.off()
