library(xts)

library(moments)


path = "C:/Users/Raymond/Desktop/R programming course files/Multiple Regression/HMC.csv"

path = "C:/Users/Raymond/Desktop/R programming course files/Multiple Regression/risk_free.csv"

path = "C:/Users/Raymond/Desktop/R programming course files/Multiple Regression/SPY.csv"

path = "C:/Users/Raymond/Desktop/R programming course files/Multiple Regression/TLT.csv"

# Import SPY and HMC data

SPY = read.csv("C:/Users/Raymond/Desktop/R programming course files/Multiple Regression/SPY.csv")

SPY = xts(SPY[,-1], order.by=as.Date(as.character(SPY[,1]), "%m/%d/%Y"))

TLT = read.csv("C:/Users/Raymond/Desktop/R programming course files/Multiple Regression/HMC.csv")

TLT = xts(TLT[,-1], order.by=as.Date(as.character(TLT[,1]), "%m/%d/%Y"))

HMC = read.csv("C:/Users/Raymond/Desktop/R programming course files/Multiple Regression/HMC.csv")

HMC = xts(HMC[,-1], order.by=as.Date(as.character(HMC[,1]), "%m/%d/%Y"))

risk_free = read.csv("C:/Users/Raymond/Desktop/R programming course files/Multiple Regression/risk_free.csv")

risk_free = xts(risk_free[,-1], order.by=as.Date(as.character(risk_free[,1]), "%m/%d/%Y"))

# Compute returns and excess returns

SPY_ret = na.omit(diff(log(SPY)))

TLT_ret = na.omit(diff(log(TLT)))

HMC_ret = na.omit(diff(log(HMC)))

SPY_eret = SPY_ret - risk_free

TLT_eret = TLT_ret - risk_free

HMC_eret = HMC_ret - risk_free

# Simple Regression

HMC_SPY_reg = lm(HMC_eret ~ SPY_eret)

HMC_TLT_reg = lm(HMC_eret ~ TLT_eret)

summary(HMC_SPY_reg)

summary(HMC_TLT_reg)

# Multiple Regression

HMC_SPY_TLT_reg = lm(HMC_eret ~ SPY_eret + TLT_eret)

summary(HMC_SPY_TLT_reg)



# F Test: SPY coef=1 and TLT coef=0

RSS_u = sum(HMC_SPY_TLT_reg$residuals^2)

m = 2

k = 3

t = length(HMC_ret)

HMC_reg_restricted = lm(HMC_eret - SPY_eret ~ 1)

RSS_r = sum(HMC_reg_restricted$residuals^2)

F_stat = ((RSS_r - RSS_u) / m) / (RSS_u / (t-k))

F_crit = qf(0.05,m,t-k,lower.tail=FALSE)



