install.packages("readxl")
install.packages("tidyverse")

library(readxl)
library(tidyverse)

#input the data from excel
data <- read_excel("C:/Users/89287/Desktop/EDA/Report/Input.xlsx")

#Descriptive Statistical Analysis of CO₂
mean(data$co2, na.rm = TRUE)
median(data$co2, na.rm = TRUE)
sd(data$co2, na.rm = TRUE)
max(data$co2, na.rm = TRUE)
min(data$co2, na.rm = TRUE)
quantile(data$co2, na.rm = TRUE)
summary(data$co2)
co2_stats <- data.frame(
  Mean = mean(data$co2, na.rm = TRUE),
  Median = median(data$co2, na.rm = TRUE),
  SD = sd(data$co2, na.rm = TRUE),
  Min = min(data$co2, na.rm = TRUE),
  Max = max(data$co2, na.rm = TRUE)
)
co2_stats

#Distribution of CO2 Concentration
ggplot(data, aes(x = co2)) +
  geom_histogram(
    bins = 30,
    fill = "#69b3a2",
    color = "black",
    alpha = 0.8
  ) +
  labs(
    title = "Distribution of CO2 Concentration",
    subtitle = "Histogram of CO2 Levels",
    x = "CO2 (ppm)",
    y = "Frequency"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 16, face = "bold"),
    plot.subtitle = element_text(size = 12),
    axis.title = element_text(size = 12),
    axis.text = element_text(size = 10)
  )

#CO₂ Time Trend Chart
ggplot(data, aes(x= date, y = co2)) + 
  geom_line() +
  geom_smooth(method = "lm", se = FALSE) +
  labs(
    title = "Trend of CO2 Concentration Over Time",
    x = "Date",
    y = "CO2 (ppm)"
  )

#Linear Regression Analysis of CO₂
data$time <- 1:nrow(data)
model <- lm(co2 ~ time, data = data)
summary(model)

ggplot(data, aes(x = time, y = co2)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE) +
  labs(
    title = "Linear Regression of CO2 Over Time",
    x = "Time",
    y = "CO2 (ppm)"
  )

#Correlation Analysis of CO₂
cor(data$co2, data$time, method = "pearson")
cor.test(data$co2, data$time)
cor.test(data$co2, data$gr)

#Trend Analysis of Growth Rate (GR)
ggplot(data, aes(x = time, y = gr)) +
  geom_line(color = "blue") +
  geom_smooth(method = "lm", se = FALSE, color = "red") +
  labs(
    title = "Trend of CO2 Growth Rate Over Time",
    x = "Time",
    y = "Growth Rate (ppm/year)"
  )

model_gr <- lm(gr ~ time, data = data)
summary(model_gr)

#Conduct Residual Analysis
res <- model$residuals
plot(data$time, res,
     main = "Residuals vs Time",
     xlab = "Time",
     ylab = "Residuals")

abline(h = 0, col = "red")

hist(res,
     main = "Histogram of Residuals",
     xlab = "Residuals",
     col = "lightblue")

#The improved model
model2 <- lm(co2 ~ time + I(time^2), data = data)
summary(model2)
ggplot(data, aes(x = time, y = co2)) +
  geom_point() +
  geom_smooth(method = "lm", formula = y ~ x + I(x^2))

#Conduct residual analysis on the improved model
res2 <- model2$residuals
plot(data$time, res2,
     main = "Residuals vs Time (Quadratic Model)",
     xlab = "Time",
     ylab = "Residuals")

abline(h = 0, col = "red")

#Piecewise Analysis
early <- data[data$time <= 300, ]
late  <- data[data$time > 300, ]

mean(early$gr)
mean(late$gr)

#Model Comparison Analysis
anova(model, model2)


