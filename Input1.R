install.packages("readxl")
install.packages("tidyverse")

library(readxl)
library(tidyverse)

#input the data from excel
data_ch4 <- read_excel("C:/Users/89287/Desktop/EDA/Report/Input1.xlsx")

#Descriptive Statistical Analysis of ch4
mean(data_ch4$ch4, na.rm = TRUE)
median(data_ch4$ch4, na.rm = TRUE)
sd(data_ch4$ch4, na.rm = TRUE)
max(data_ch4$ch4, na.rm = TRUE)
min(data_ch4$ch4, na.rm = TRUE)
quantile(data_ch4$ch4, na.rm = TRUE)
summary(data_ch4$ch4)
ch4_stats <- data.frame(
  Mean = mean(data_ch4$ch4, na.rm = TRUE),
  Median = median(data_ch4$ch4, na.rm = TRUE),
  SD = sd(data_ch4$ch4, na.rm = TRUE),
  Min = min(data_ch4$ch4, na.rm = TRUE),
  Max = max(data_ch4$ch4, na.rm = TRUE)
)
ch4_stats

#Distribution of ch4 Concentration
ggplot(data_ch4, aes(x = ch4)) +
  geom_histogram(
    bins = 30,
    fill = "#69b3a2",
    color = "black",
    alpha = 0.8
  ) +
  labs(
    title = "Distribution of ch4 Concentration",
    subtitle = "Histogram of ch4 Levels",
    x = "ch4 (ppm)",
    y = "Frequency"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 16, face = "bold"),
    plot.subtitle = element_text(size = 12),
    axis.title = element_text(size = 12),
    axis.text = element_text(size = 10)
  )

#ch4 Time Trend Chart
ggplot(data_ch4, aes(x= date, y = ch4)) + 
  geom_line() +
  geom_smooth(method = "lm", se = FALSE) +
  labs(
    title = "Trend of ch4 Concentration Over Time",
    x = "Date",
    y = "ch4 (ppm)"
  )

#Linear Regression Analysis of ch4
data_ch4$time <- 1:nrow(data_ch4)
model1 <- lm(ch4 ~ time, data = data_ch4)
summary(model1)

#Correlation Analysis of ch4
cor(data_ch4$ch4, data_ch4$time)
cor.test(data_ch4$ch4, data_ch4$time)
cor(data_ch4$ch4, data_ch4$gr)
cor.test(data_ch4$ch4, data_ch4$gr)

#Trend Analysis of Growth Rate (GR)
ggplot(data_ch4, aes(x = time, y = gr)) +
  geom_line(color = "blue") +
  geom_smooth(method = "lm", se = FALSE, color = "red") +
  labs(
    title = "Trend of ch4 Growth Rate Over Time",
    x = "Time",
    y = "Growth Rate (ppm/year)"
  )

model_gr <- lm(gr ~ time, data = data_ch4)
summary(model_gr)

#Conduct Residual Analysis
res <- model1$residuals
plot(data_ch4$time, res,
     main = "Residuals vs Time",
     xlab = "Time",
     ylab = "Residuals")
abline(h = 0, col = "red")

hist(res,
     main = "Histogram of Residuals",
     xlab = "Residuals",
     col = "lightblue")

#The improved model  
model_ch4_2 <- lm(ch4 ~ time + I(time^2), data = data_ch4)
summary(model_ch4_2)

ggplot(data_ch4, aes(x = time, y = ch4)) +
  geom_point() +
  geom_smooth(method = "lm", formula = y ~ x + I(x^2))

#Conduct residual analysis on the improved model
res2 <- model_ch4_2$residuals
plot(data_ch4$time, res2,
     main = "Residuals vs Time (Quadratic Model)",
     xlab = "Time",
     ylab = "Residuals")

abline(h = 0, col = "red")

#Try the periodic term model(fail)
model_ch4_3 <- lm(ch4 ~ time + I(time^2) +
                    sin(time) + cos(time),
                  data = data_ch4)
summary(model_ch4_3)

res3 <- model_ch4_3$residuals
plot(data_ch4$time, res3,
     main = "Residuals vs Time",
     xlab = "Time",
     ylab = "Residuals")

abline(h = 0, col = "red")

#Try the another periodic term model(better)
model_ch4_4 <- lm(ch4 ~ time + I(time^2) +
                    sin(2*pi*time/12) + cos(2*pi*time/12),
                  data = data_ch4)
summary(model_ch4_4)

res4 <- model_ch4_4$residuals
plot(data_ch4$time, res4,
     main = "Residuals vs Time",
     xlab = "Time",
     ylab = "Residuals")

abline(h = 0, col = "red")

#Model Comparison Analysis
anova(model_ch4_2, model_ch4_4)



