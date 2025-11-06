library(xts)

library(moments)

path = "C:/Users/Raymond/Desktop/R programming course files/Linear regression package/SPY.csv."

Path = "C:/Users/Raymond/Desktop/R programming course files/Linear regression package/SMCI.csv"
# Import SPY and SMCI data

SPY = read.csv("C:/Users/Raymond/Desktop/R programming course files/Linear regression package/SPY.csv")

SPY = xts(SPY[,-1], order.by=as.Date(as.character(SPY[,1]), "%m/%d/%Y"))

SMCI = read.csv("C:/Users/Raymond/Desktop/R programming course files/Linear regression package/SMCI.csv")

SMCI = xts(SMCI[,-1], order.by=as.Date(as.character(SMCI[,1]), "%m/%d/%Y"))

risk_free = read.csv("C:/Users/Raymond/Desktop/R programming course files/Linear regression package/risk_free.csv")

risk_free = xts(risk_free[,-1], order.by=as.Date(as.character(risk_free[,1]), "%m/%d/%Y"))

# Compute returns and excess returns

SPY_ret = na.omit(diff(log(SPY)))

SMCI_ret = na.omit(diff(log(SMCI)))

SPY_eret = SPY_ret - (0.1 * risk_free)

SMCI_eret = SMCI_ret -(0.1 * risk_free)


# Regression

SMCI_SPY_reg = lm(SMCI_eret ~ SPY_eret)

plot(as.numeric(SPY_ret), as.numeric(SMCI_ret), pch=19)
abline(SMCI_SPY_reg$coefficients[1], SMCI_SPY_reg$coefficients[2])

summary(SMCI_SPY_reg)

confint(SMCI_SPY_reg)
confint(SMCI_SPY_reg, level = 0.99)
confint(SMCI_SPY_reg, level = 0.95)

