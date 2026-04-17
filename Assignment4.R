install.packages("data.table")
library(data.table)


set.seed(123)
DT <- data.table(
  Income = rnorm(100, 1000, 10000),                 
  Household = sample(1:6, 100, replace = TRUE),        
  Degree = sample(0:1, 100, replace = TRUE)       
)
DT

DT[, Y1 := 0.5*Income + 200*Household - 1000*Degree + rnorm(100, 0, 500)]
DT[, Y2 := -0.3*Income + 300*Household + 1500*Degree + rnorm(100, 0, 500)]
DT[, Y3 := 0.4*Income - 250*Household + 1200*Degree + rnorm(100, 0, 500)]

model1 <- lm(Y1 ~ Income + Household + Degree, data = DT)
model2 <- lm(Y2 ~ Income + Household + Degree, data = DT)
model3 <- lm(Y3 ~ Income + Household + Degree, data = DT)

summary(model1)
summary(model2)
summary(model3)


# Model 1 plots
plot(DT$Income, DT$Y1, main="Income vs Y1")
abline(lm(Y1 ~ Income, data=DT), col="red")

plot(DT$Household, DT$Y1, main="Household Size vs Y1")
abline(lm(Y1 ~ Household, data=DT), col="blue")

plot(DT$Degree, DT$Y1, main="Degree vs Y1")
abline(lm(Y1 ~ Degree, data=DT), col="green")

# Model 2 plots
plot(DT$Income, DT$Y2, main="Income vs Y2")
abline(lm(Y2 ~ Income, data=DT), col="red")

plot(DT$Household, DT$Y2, main="Household Size vs Y2")
abline(lm(Y2 ~ Household, data=DT), col="blue")

plot(DT$Degree, DT$Y2, main="Degree vs Y2")
abline(lm(Y2 ~ Degree, data=DT), col="green")

# Model 3 plots
plot(DT$Income, DT$Y3, main="Income vs Y3")
abline(lm(Y3 ~ Income, data=DT), col="red")

plot(DT$Household, DT$Y3, main="Household Size vs Y3")
abline(lm(Y3 ~ Household, data=DT), col="blue")

plot(DT$Degree, DT$Y3, main="Degree vs Y3")
abline(lm(Y3 ~ Degree, data=DT), col="green")
