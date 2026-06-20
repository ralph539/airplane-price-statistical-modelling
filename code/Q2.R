###############################################
## SMDE First Assignment - Question 2
###############################################

if (!dir.exists("figures_q2")) dir.create("figures_q2")

data <- read.csv("airplane_price_dataset.csv", check.names = FALSE, stringsAsFactors = FALSE)
names(data) <- trimws(names(data))

data$Model <- factor(trimws(data$Model))
data$EngineType <- factor(trimws(data$EngineType))
data$SalesRegion <- factor(trimws(data$SalesRegion))

num_vars <- c("ProductionYear","NumberofEngines","Capacity","Range(km)",
              "FuelConsumption(L/h)","HourlyMaintenance($)","Age","Price($)")
for (v in num_vars) data[[v]] <- as.numeric(data[[v]])

## 2.a)
models_keep <- c("Airbus A320", "Airbus A350", "Boeing 737", "Boeing 777")
dsub <- subset(data, Model %in% models_keep)
dsub$Model <- droplevels(dsub$Model)
dsub$log_price <- log10(dsub$`Price($)`)

summary(dsub$log_price)
by(dsub$log_price, dsub$Model, summary)

cols <- c("coral","steelblue","orange","forestgreen")

# overall histogram
png("figures_q2/Q2a_hist_logprice_overall.png", width = 900, height = 600)
hist(dsub$log_price, breaks = 40, main = "log10(Price) - overall",
     xlab = "log10(Price)", col = "steelblue", border = "white")
dev.off()

# per-model histograms
png("figures_q2/Q2a_hist_logprice_by_model.png", width = 1200, height = 900)
par(mfrow = c(2, 2))
for (i in seq_along(levels(dsub$Model))) {
  m <- levels(dsub$Model)[i]
  x <- dsub$log_price[dsub$Model == m]
  hist(x, breaks = 30, main = paste("log10(Price):", m),
       xlab = "log10(Price)", col = cols[i], border = "white")
}
par(mfrow = c(1, 1))
dev.off()

# boxplot
png("figures_q2/Q2a_boxplot_logprice_by_model.png", width = 900, height = 600)
boxplot(log_price ~ Model, data = dsub,
        main = "log10(Price) by Model", col = cols)
dev.off()

## 2.b)
vars_test <- c("log_price","Capacity","Range(km)",
               "FuelConsumption(L/h)","HourlyMaintenance($)")

for (v in vars_test) {
  cat("\n--- Variable:", v, "---\n")
  y <- dsub[[v]]
  g <- dsub$Model
  ok <- is.finite(y) & !is.na(g)
  y <- y[ok]; g <- droplevels(g[ok])

  # shapiro per group
  for (m in levels(g)) {
    xm <- y[g == m]
    if (length(xm) > 5000) xm <- sample(xm, 5000)
    if (sd(xm) > 0) { cat(m, ": "); print(shapiro.test(xm)) }
  }

  # homogeneity
  print(bartlett.test(y ~ g))
  print(fligner.test(y ~ g))

  # anova
  fit <- aov(y ~ g)
  print(summary(fit))

  # post-hoc if significant
  pval <- summary(fit)[[1]][["Pr(>F)"]][1]
  if (!is.na(pval) && pval < 0.05) {
    print(TukeyHSD(fit))
    print(pairwise.t.test(y, g, p.adjust.method = "holm", pool.sd = FALSE))
    print(pairwise.t.test(y, g, p.adjust.method = "bonferroni", pool.sd = FALSE))
  }
}

# qq plots - log_price
png("figures_q2/Q2b_qqplot_log_price.png", width = 1200, height = 900)
par(mfrow = c(2, 2))
for (i in seq_along(levels(dsub$Model))) {
  m <- levels(dsub$Model)[i]
  x <- dsub$log_price[dsub$Model == m]
  qqnorm(x, main = paste("Q-Q:", m), pch = 19, col = cols[i])
  qqline(x, col = cols[i], lwd = 2)
}
par(mfrow = c(1, 1))
dev.off()

# diagnostics - log_price
fit_lp <- aov(log_price ~ Model, data = dsub)
png("figures_q2/Q2b_diag_residuals_log_price.png", width = 1000, height = 900)
par(mfrow = c(2, 2))
plot(fit_lp, pch = 19, col = "steelblue")
par(mfrow = c(1, 1))
dev.off()

# qq + diagnostics for other variables
other_vars <- c("Capacity","Range(km)","FuelConsumption(L/h)","HourlyMaintenance($)")
for (v in other_vars) {
  vname <- gsub("[^A-Za-z0-9]+", "_", v)
  y <- dsub[[v]]; g <- dsub$Model
  ok <- is.finite(y); y <- y[ok]; g <- droplevels(g[ok])

  png(paste0("figures_q2/Q2b_qqplot_", vname, ".png"), width = 1200, height = 900)
  par(mfrow = c(2, 2))
  for (i in seq_along(levels(g))) {
    m <- levels(g)[i]
    x <- y[g == m]
    qqnorm(x, main = paste("Q-Q:", v, "-", m), pch = 19, col = cols[i])
    qqline(x, col = cols[i], lwd = 2)
  }
  par(mfrow = c(1, 1))
  dev.off()

  fit_v <- aov(y ~ g)
  png(paste0("figures_q2/Q2b_diag_residuals_", vname, ".png"), width = 1000, height = 900)
  par(mfrow = c(2, 2))
  plot(fit_v, pch = 19, col = "steelblue")
  par(mfrow = c(1, 1))
  dev.off()
}

## 2.c)
# additive
fit_add <- aov(log_price ~ Model + SalesRegion, data = dsub)
summary(fit_add)

# interaction
fit_int <- aov(log_price ~ Model * SalesRegion, data = dsub)
summary(fit_int)

TukeyHSD(fit_add, which = "Model")

## 2.d)
med_year <- median(dsub$ProductionYear, na.rm = TRUE)
dsub$year_cat <- factor(ifelse(dsub$ProductionYear <= med_year, "Older", "Newer"),
                        levels = c("Older", "Newer"))
table(dsub$year_cat)

## 2.e)
fit_yr <- aov(log_price ~ Model * year_cat, data = dsub)
summary(fit_yr)

# interaction plot
png("figures_q2/Q2e_interaction_plot_logprice_model_yearcat.png", width = 1000, height = 700)
interaction.plot(dsub$year_cat, dsub$Model, dsub$log_price,
                 fun = mean, type = "b", pch = 19, lty = 1,
                 xlab = "year_cat", ylab = "Mean log10(Price)",
                 main = "Interaction: Model x year_cat",
                 col = cols)
dev.off()

TukeyHSD(fit_yr)
pairwise.t.test(dsub$log_price, dsub$Model, p.adjust.method = "holm", pool.sd = FALSE)
pairwise.t.test(dsub$log_price, dsub$Model, p.adjust.method = "bonferroni", pool.sd = FALSE)
