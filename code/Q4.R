###############################################
## SMDE First Assignment - Question 4
###############################################

if (!dir.exists("figures_q4")) dir.create("figures_q4")
set.seed(123)

library(lmtest)

data <- read.csv("airplane_price_dataset.csv", check.names = FALSE, stringsAsFactors = FALSE)
names(data) <- trimws(names(data))

data$row_id <- seq_len(nrow(data))
data$Model <- factor(trimws(data$Model))
data$EngineType <- factor(trimws(data$EngineType))
data$SalesRegion <- factor(trimws(data$SalesRegion))

num_vars <- c("ProductionYear","NumberofEngines","Capacity","Range(km)",
              "FuelConsumption(L/h)","HourlyMaintenance($)","Age","Price($)")
for (v in num_vars) data[[v]] <- as.numeric(data[[v]])

data$log_price <- ifelse(data$`Price($)` > 0, log10(data$`Price($)`), NA)

predictors <- c("ProductionYear","NumberofEngines","Capacity",
                "Range(km)","FuelConsumption(L/h)","HourlyMaintenance($)","Age")

## 4.a)
pca_data <- data[, c("row_id","log_price","Model", predictors)]
pca_data <- pca_data[complete.cases(pca_data),]
X <- as.matrix(pca_data[, predictors])

# pca
pca_fit <- prcomp(X, center = TRUE, scale. = TRUE)

# variance explained
eigs <- pca_fit$sdev^2
var_expl <- eigs / sum(eigs)
cum_var <- cumsum(var_expl)

print(data.frame(PC = paste0("PC", 1:length(eigs)),
                 eigenvalue = round(eigs, 4),
                 prop_var = round(var_expl, 4),
                 cum_var = round(cum_var, 4)))

cat("PCs for >=80% variance:", which(cum_var >= 0.80)[1], "\n")
cat("PCs for >=90% variance:", which(cum_var >= 0.90)[1], "\n")

# loadings
print(round(pca_fit$rotation[, 1:min(4, ncol(pca_fit$rotation))], 4))

# scree plot
png("figures_q4/Q4a_scree_cumulative.png", width = 950, height = 650)
par(mar = c(5, 5, 4, 5) + 0.1)
barplot(100 * var_expl, names.arg = paste0("PC", 1:length(var_expl)),
        col = "steelblue", border = NA, ylab = "% variance explained",
        main = "Scree plot + cumulative variance")
par(new = TRUE)
plot(1:length(cum_var), 100 * cum_var, type = "b", pch = 19, col = 2,
     axes = FALSE, xlab = "", ylab = "")
axis(side = 4)
mtext("Cumulative %", side = 4, line = 3)
abline(h = c(80, 90), col = "grey60", lty = 3)
legend("bottomright", c("Individual","Cumulative"),
       col = c("steelblue", 2), lty = c(NA, 1), pch = c(15, 19), bty = "n")
par(mar = c(5, 4, 4, 2) + 0.1)
dev.off()

# model groups for coloring
mg <- as.character(pca_data$Model)
mg <- ifelse(grepl("^Airbus", mg), "Airbus",
        ifelse(grepl("^Boeing", mg), "Boeing", "Other"))
mg <- factor(mg, levels = c("Other","Airbus","Boeing"))
grp_cols <- c(Other = "grey50", Airbus = "steelblue", Boeing = "darkorange")

scores <- as.data.frame(pca_fit$x)
scores$row_id <- pca_data$row_id
scores$ModelGroup <- mg

# scores PC1 vs PC2
png("figures_q4/Q4a_scores_PC1_PC2.png", width = 900, height = 650)
plot(scores$PC1, scores$PC2, pch = 19,
     col = adjustcolor(grp_cols[as.character(scores$ModelGroup)], alpha.f = 0.6),
     xlab = "PC1", ylab = "PC2", main = "PCA scores: PC1 vs PC2")
legend("topright", levels(mg), col = grp_cols, pch = 19, bty = "n")
dev.off()

# loadings barplots
for (pc in 1:2) {
  v <- pca_fit$rotation[, pc]
  v <- v[order(abs(v), decreasing = TRUE)]
  png(paste0("figures_q4/Q4a_loadings_PC", pc, ".png"), width = 1100, height = 650)
  par(mar = c(8, 5, 4, 2) + 0.1)
  barplot(v, las = 2, col = ifelse(v >= 0, "steelblue", "darkorange"),
          border = NA, main = paste0("Loadings for PC", pc), ylab = "Loading")
  abline(h = 0, col = "grey40")
  par(mar = c(5, 4, 4, 2) + 0.1)
  dev.off()
}

## 4.b)
k95 <- which(cum_var >= 0.95)[1]
k_pool <- min(length(predictors), max(2, min(k95, 10)))
pc_cols <- paste0("PC", 1:k_pool)

df_pc <- data.frame(row_id = scores$row_id, y = pca_data$log_price,
                    scores[, pc_cols, drop = FALSE])
df_pc <- df_pc[is.finite(df_pc$y),]

# stepwise on PCs
full_fit <- lm(y ~ ., data = df_pc[, c("y", pc_cols)])
best_pc <- step(full_fit, direction = "both", trace = 0)

print(formula(best_pc))
summary(best_pc)

# normality
res <- residuals(best_pc)
if (length(res) > 5000) shapiro.test(sample(res, 5000)) else shapiro.test(res)

# homoscedasticity + independence
bptest(best_pc)
dwtest(best_pc, alternative = "two.sided")

# diagnostics
png("figures_q4/Q4b_pc_model_diagnostics.png", width = 1100, height = 900)
par(mfrow = c(2, 2))
plot(best_pc, pch = 19, col = "steelblue")
par(mfrow = c(1, 1))
dev.off()

# qq residuals
png("figures_q4/Q4b_pc_model_qq_resid.png", width = 900, height = 700)
qqnorm(residuals(best_pc), main = "Q-Q (PC model)", pch = 19, col = "steelblue")
qqline(residuals(best_pc), col = 2, lwd = 2)
dev.off()

# cook's distance
cooks_pc <- cooks.distance(best_pc)
png("figures_q4/Q4b_cooks_distance.png", width = 1000, height = 600)
plot(cooks_pc, type = "h", main = "Cook's distance (PC model)",
     ylab = "Cook's D", col = "steelblue")
abline(h = 4/length(cooks_pc), col = 2, lty = 2, lwd = 2)
dev.off()

# train/test
idx <- sample(nrow(df_pc))
n_train <- floor(0.7 * nrow(df_pc))
train_pc <- df_pc[idx[1:n_train],]
test_pc <- df_pc[idx[(n_train + 1):nrow(df_pc)],]

fit_pc_tt <- lm(formula(best_pc), data = train_pc)
pred_pc <- predict(fit_pc_tt, newdata = test_pc)
rmse_pc <- sqrt(mean((test_pc$y - pred_pc)^2))
r2_pc <- 1 - sum((test_pc$y - pred_pc)^2) / sum((test_pc$y - mean(test_pc$y))^2)
cat("Test RMSE:", rmse_pc, "\nTest R2:", r2_pc, "\n")

# pred vs obs
png("figures_q4/Q4b_pred_vs_obs_test.png", width = 900, height = 650)
plot(test_pc$y, pred_pc,
     xlab = "Observed log10(Price)", ylab = "Predicted log10(Price)",
     main = "PC model: observed vs predicted (test)", pch = 19, col = "steelblue")
abline(0, 1, col = 2, lwd = 2)
dev.off()

## 4.c)
# rebuild Q3 best pair search
pair_res <- data.frame()
for (i in 1:(length(predictors) - 1)) {
  for (j in (i + 1):length(predictors)) {
    p1 <- predictors[i]; p2 <- predictors[j]

    # loglog
    xl1 <- ifelse(pca_data[[p1]] > 0, log10(pca_data[[p1]]), NA)
    xl2 <- ifelse(pca_data[[p2]] > 0, log10(pca_data[[p2]]), NA)
    df_ll <- data.frame(row_id = pca_data$row_id, y = pca_data$log_price,
                        x1 = xl1, x2 = xl2)
    df_ll <- df_ll[complete.cases(df_ll),]
    if (nrow(df_ll) >= 30 && sd(df_ll$x1) > 0 && sd(df_ll$x2) > 0) {
      fit <- lm(y ~ x1 + x2, data = df_ll)
      pair_res <- rbind(pair_res,
        data.frame(type = "loglog", p1 = p1, p2 = p2, aic = AIC(fit)))
    }

    # linear
    df_lin <- data.frame(row_id = pca_data$row_id, y = pca_data$log_price,
                         x1 = pca_data[[p1]], x2 = pca_data[[p2]])
    df_lin <- df_lin[complete.cases(df_lin),]
    if (nrow(df_lin) >= 30 && sd(df_lin$x1) > 0 && sd(df_lin$x2) > 0) {
      fit <- lm(y ~ x1 + x2, data = df_lin)
      pair_res <- rbind(pair_res,
        data.frame(type = "linear", p1 = p1, p2 = p2, aic = AIC(fit)))
    }
  }
}

pair_res <- pair_res[order(pair_res$aic),]
best_p1 <- pair_res$p1[1]; best_p2 <- pair_res$p2[1]; best_tp <- pair_res$type[1]

# model group factor
mg_q3 <- as.character(pca_data$Model)
mg_q3 <- ifelse(grepl("^Airbus", mg_q3), "Airbus",
           ifelse(grepl("^Boeing", mg_q3), "Boeing", "Other"))
mg_q3 <- factor(mg_q3, levels = c("Other","Airbus","Boeing"))

# best pair + ModelGroup
if (best_tp == "loglog") {
  df_q3 <- data.frame(row_id = pca_data$row_id, y = pca_data$log_price,
    x1 = ifelse(pca_data[[best_p1]] > 0, log10(pca_data[[best_p1]]), NA),
    x2 = ifelse(pca_data[[best_p2]] > 0, log10(pca_data[[best_p2]]), NA),
    ModelGroup = mg_q3)
} else {
  df_q3 <- data.frame(row_id = pca_data$row_id, y = pca_data$log_price,
    x1 = pca_data[[best_p1]], x2 = pca_data[[best_p2]], ModelGroup = mg_q3)
}
df_q3 <- df_q3[complete.cases(df_q3),]

# nested F-test
fit_nogrp <- lm(y ~ x1 + x2, data = df_q3)
fit_grp <- lm(y ~ x1 + x2 + ModelGroup, data = df_q3)
anp <- anova(fit_nogrp, fit_grp)$`Pr(>F)`[2]
use_grp <- !is.na(anp) && anp < 0.05 && AIC(fit_grp) < AIC(fit_nogrp)
q3_formula <- if (use_grp) y ~ x1 + x2 + ModelGroup else y ~ x1 + x2

# same rows for comparison
ids_common <- intersect(df_pc$row_id, df_q3$row_id)
pc_comp <- df_pc[df_pc$row_id %in% ids_common,]
q3_comp <- df_q3[df_q3$row_id %in% ids_common,]
pc_comp <- pc_comp[order(pc_comp$row_id),]
q3_comp <- q3_comp[order(q3_comp$row_id),]

set.seed(123)
idx_comp <- sample(nrow(pc_comp))
n_tr <- floor(0.7 * nrow(pc_comp))

# PC model on common set
fit_pc_c <- lm(formula(best_pc), data = pc_comp[idx_comp[1:n_tr],])
pred_pc_c <- predict(fit_pc_c, newdata = pc_comp[idx_comp[(n_tr+1):nrow(pc_comp)],])
y_test <- pc_comp$y[idx_comp[(n_tr+1):nrow(pc_comp)]]
rmse_pc_c <- sqrt(mean((y_test - pred_pc_c)^2))
r2_pc_c <- 1 - sum((y_test - pred_pc_c)^2) / sum((y_test - mean(y_test))^2)

# Q3 model on common set
fit_q3_c <- lm(q3_formula, data = q3_comp[idx_comp[1:n_tr],])
pred_q3_c <- predict(fit_q3_c, newdata = q3_comp[idx_comp[(n_tr+1):nrow(q3_comp)],])
rmse_q3_c <- sqrt(mean((y_test - pred_q3_c)^2))
r2_q3_c <- 1 - sum((y_test - pred_q3_c)^2) / sum((y_test - mean(y_test))^2)

cat("PC model  -> RMSE:", rmse_pc_c, " R2:", r2_pc_c, "\n")
cat("Q3 model  -> RMSE:", rmse_q3_c, " R2:", r2_q3_c, "\n")

# comparison barplot
png("figures_q4/Q4c_compare_rmse_r2.png", width = 900, height = 650)
par(mfrow = c(1, 2))
barplot(c(rmse_pc_c, rmse_q3_c), names.arg = c("PC model","Q3 model"),
        col = c("steelblue","darkorange"), border = NA,
        main = "Test RMSE", ylab = "RMSE")
barplot(c(r2_pc_c, r2_q3_c), names.arg = c("PC model","Q3 model"),
        col = c("steelblue","darkorange"), border = NA,
        main = "Test R2", ylab = "R2")
par(mfrow = c(1, 1))
dev.off()
