###############################################
## SMDE First Assignment - Question 1
###############################################

if (!dir.exists("figures_q1")) dir.create("figures_q1")

## 1.a)
data <- read.csv("airplane_price_dataset.csv", check.names = FALSE, stringsAsFactors = FALSE)
names(data) <- trimws(names(data))

data$Model <- factor(trimws(data$Model))
data$EngineType <- factor(trimws(data$EngineType))
data$SalesRegion <- factor(trimws(data$SalesRegion))

num_vars <- c("ProductionYear","NumberofEngines","Capacity","Range(km)",
              "FuelConsumption(L/h)","HourlyMaintenance($)","Age","Price($)")
for (v in num_vars) data[[v]] <- as.numeric(data[[v]])

str(data)
summary(data)

## 1.b)
summary(data$`Price($)`)
summary(data$`FuelConsumption(L/h)`)
by(data$`Price($)`, data$EngineType, summary)
by(data$`FuelConsumption(L/h)`, data$EngineType, summary)

## 1.c)
# boxplot
png("figures_q1/Q1c_boxplot_fuel_by_engine.png", width = 900, height = 600)
boxplot(`FuelConsumption(L/h)` ~ EngineType, data = data,
        main = "Fuel Consumption by Engine Type",
        xlab = "Engine Type", ylab = "Fuel Consumption (L/h)",
        col = c(3, 4))
dev.off()

# normality
for (lvl in levels(data$EngineType)) {
  x <- data$`FuelConsumption(L/h)`[data$EngineType == lvl]
  x <- x[is.finite(x)]
  if (length(x) > 5000) x <- sample(x, 5000)
  cat(lvl, ":\n")
  print(shapiro.test(x))
}

# qq plots
png("figures_q1/Q1c_qqplots_fuel_by_engine.png", width = 1200, height = 600)
par(mfrow = c(1, 2))
for (lvl in levels(data$EngineType)) {
  x <- data$`FuelConsumption(L/h)`[data$EngineType == lvl]
  qqnorm(x, main = paste("Q-Q:", lvl), pch = 19)
  qqline(x, col = 2, lwd = 2)
}
par(mfrow = c(1, 1))
dev.off()

# welch t-test
t.test(`FuelConsumption(L/h)` ~ EngineType, data = data)

## 1.d)
for (lvl in levels(data$EngineType)) {
  cat("\nEngine:", lvl, "\n")
  x <- data$`FuelConsumption(L/h)`[data$EngineType == lvl]
  print(t.test(x, conf.level = 0.95))
}

## 1.e)
tabMR <- table(data$Model, data$SalesRegion)
tabMR
chisq.test(tabMR)

## 1.f)
data_filt <- subset(data, Model %in% c("Bombardier CRJ200", "Cessna 172"))
table(data_filt$Model)

## 1.g)
# raw scale
png("figures_q1/Q1g_boxplot_price_by_engine_filtered.png", width = 900, height = 600)
boxplot(`Price($)` ~ EngineType, data = data_filt,
        main = "Price by Engine Type (filtered models)",
        xlab = "Engine Type", ylab = "Price ($)", col = c(3, 4))
dev.off()

# log scale
png("figures_q1/Q1g_boxplot_log10_price_by_engine_filtered.png", width = 900, height = 600)
boxplot(log10(`Price($)`) ~ EngineType, data = data_filt,
        main = "log10(Price) by Engine Type (filtered models)",
        xlab = "Engine Type", ylab = "log10(Price)", col = c(3, 4))
dev.off()

## 1.h)
med_price <- median(data$`Price($)`, na.rm = TRUE)
data$PriceCategory <- factor(ifelse(data$`Price($)` <= med_price, "Low", "High"),
                             levels = c("Low", "High"))
table(data$PriceCategory)

## 1.i)
tabMPC <- table(data$Model, data$PriceCategory)
tabMPC
prop.table(tabMPC, margin = 1)

## 1.j)
chisq.test(tabMPC)

## 1.k)
prop.table(tabMR, margin = 1)

png("figures_q1/Q1k_barplot_model_by_sales_region.png", width = 1200, height = 700)
barplot(tabMR, beside = TRUE, legend.text = TRUE,
        main = "Aircraft Models by Sales Region",
        xlab = "Sales Region", ylab = "Frequency",
        col = terrain.colors(nrow(tabMR)),
        args.legend = list(x = "top", bty = "n", ncol = 3))
dev.off()

chisq.test(tabMR)
