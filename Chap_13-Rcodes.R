
rm(list=ls())
library(tidyverse)

# Example 13.1

#' Estimating a VEC model
#browseURL("http://www.principlesofeconometrics.com/poe5/data/def/gdp.def")
load(url("http://www.principlesofeconometrics.com/poe5/data/rdata/gdp.rdata"))
str(gdp)
head(gdp)
  
usa <- ts(gdp$usa, start=c(1970,1), end=c(2000,4), frequency=4)
aus <- ts(gdp$aus, start=c(1970,1), end=c(2000,4), frequency=4)


ts.plot(usa,aus, type="l", lty=c(1,2), col=c(1,2), main="GDP")
legend("topleft", border=NULL, legend=c("USA","AUS"), lty=c(1,2), col=c(1,2))

#' They have a common trend, and a non constant mean,

##################################################
# VAR model 
library(vars)
?VAR
varfit <- VAR(cbind(usa,aus), ic = "SC")
summary(varfit) 

# VECM 
library(tsDyn)
?VECM
vecm <- VECM(cbind(usa,aus), lag=1, estim="2OLS")
summary(vecm)
###########################################


 
#' the series are probably nonstationary.
library(urca)
summary(ur.df(usa, type = "trend", selectlags = "BIC"))#keep Ho: non-stationary
summary(ur.df(aus, type = "trend", selectlags = "BIC"))#keep Ho

# first difference 
summary(ur.df(diff(usa), type = "none", selectlags = "BIC"))# Reject Ho
summary(ur.df(diff(aus), type = "none", selectlags = "BIC"))# Reject H0
#' The stationarity tests indicate that both series are I(1).
#' Hence, we can perform cointegration test 


#' Check for cointegration.
#' Estimate the long-run relationship
library(dynlm)
fit1 <- dynlm(aus~0+usa)
summary(fit1) 
#' The intercept term is omitted because it has 
#' no economic meaning.
#' If USA were to increase by 1 unit, Australia would increase 
#' by 0.985 unit. 

#' residuals 
ehat <- resid(fit1)
plot(ehat)

# check the stationarity of the residual
# 1. Autocorrelation 
library(forecast)
ggAcf(ehat) + labs(title = "Correlogram for the residual")
#' A visual inspection of the the time series suggests that 
#' the residuals may be stationary 

#' A formal test
# 2) Engle-Granger test 
fit2 <- dynlm(d(ehat)~L(ehat)-1)
summary(fit2)
# A 5% level critical value is -2.76.
#' Our test rejects the null of no cointegration, meaning that the 
#' series are cointegrated.
#' With cointegrated series we can construct a VEC model to better 
#' understand the causal relationship between the two variables.

# Alternatively 
summary(ur.df(ehat, type = "none", selectlags = "BIC"))# Reject H0

#' A cointegration test using the Johansen Approach 

library(vars)

joh=ca.jo(cbind(aus,usa), type = "trace", ecdet = c("const"), K = 2, spec = "longrun")
summary(joh)

#Example 13.9: Vector (Error correction model)
vecaus<- dynlm(d(aus)~L(ehat))
vecusa <- dynlm(d(usa)~L(ehat))

summary(vecaus)
summary(vecusa)

#' The coefficient on the error correction term e_(t-1) is significant for Australia, 
#' suggesting that changes in the US (large) economy do affect Australian (small) economy.
#' 
#' The error correction coefficient in the US equation is not statistically significant,
#' suggesting that changes in Australia do not influence American economy.
#' 



#Fit a VECM with Engle-Granger 2OLS estimator:
library(tsDyn)
??VECM
vecm.eg <- VECM(cbind(aus,usa), lag=1, estim = "2OLS")
vecm.eg
summary(vecm.eg)



#Fit a VECM with Johansen MLE estimator:

vecm.jo <- VECM(gdp, lag=1, estim="ML")
vecm.jo
summary(vecm.jo)

#' The VEC model is a multivariate dynamic model that incorporates a cointegration equation.
#' It is relevant when we have two variables that are both I(1), but are cointegrated.
#' 
#' What do we do when we are interested in interdependence when there is no cointegration?
#' Then we turn to the VAR model.


#Example 13.2

#' ## VAR models

#browseURL("http://www.principlesofeconometrics.com/poe5/data/def/fred5.def")

# Obs: 118 quarterly observations on U.S. macro variables from 1986Q1 to 2015Q2.
# 
# C or CONS      log of real personal consumption expenditure
# Y     	       log of real personal disposable income
rm(list=ls())
library(tidyverse)

load(url("http://www.principlesofeconometrics.com/poe5/data/rdata/fred5.rdata"))
str(fred5)
head(fred5)

fred5 %>%
  ggplot(aes(x = dateid01, y= consn))+
  geom_line(col = "red")+
  geom_line(aes(x= dateid01, y= y), col = "blue")

y <- ts(fred5$y, start=c(1986,1),end=c(2015,2),frequency=4)
cons <- ts(fred5$consn, start=c(1986,1),end=c(2015,2),frequency=4)

fred<- ts(fred5, start=c(1986,1),end=c(2015,2),frequency=4)

library(urca)
summary(ur.df(y, type = "trend", selectlags = "BIC"))#keep Ho: non-stationary
summary(ur.df(cons, type = "trend", selectlags = "BIC"))#keep Ho

# first difference 
summary(ur.df(diff(y), type = "none", selectlags = "BIC"))# Reject Ho
summary(ur.df(diff(cons), type = "none", selectlags = "BIC"))# Reject H0

#--------------------------------------

library(tseries)
#' Are the two series stationary?
adf.test(fred[,"consn"]) # I(1)?
adf.test(diff(fred[,"consn"])) # Not I(0)!
adf.test(diff(diff(fred[,"consn"]))) # The consumption series is I(2)

adf.test(fred[,"y"])
adf.test(diff(fred[,"y"])) # I(1)

#' Since one of the series, consumption, is I(2), and income is I(1),
#' there cannot exist a cointegration relationship between them.
#---------------------------------------------------------

# cointegration test 

library(dynlm)
fit_coint <- dynlm(cons ~y)
ehat <- resid(fit_coint)

summary(dynlm(diff(ehat) ~ L(ehat,1)+L(diff(ehat),1)))
# The tau value is -3.034
# The critical value (from Table 12.4, pp-583) at 5% is -3.37
# conclusion: keep H0: no cointegration 

# Alternatively 
summary(ur.df(ehat, type = "none", selectlags = "BIC"))

# Thus, we would not apply a VEC model to examine the dynamic 
# relationship b/n Cons and Y.Instead. we would estimate a VAR model for the 
# set of I(0) variables, dcons, and dy.

library(vars)
Dc <- diff(cons)
Dy <- diff(y)

varmat <- as.matrix(cbind(Dc,Dy))

varfit <- VAR(varmat) # `VAR()` from package `vars`
summary(varfit)

# Having estimated these models, we can infer some relevant information
# from the estimated models.
# For example, if the system is subjected to an income shock, what is 
# the effect of the shock on the dynamic path of the quarterly growth 
# in cons and income? Will they rise and by how much?

#If the system is also subjected to a consumption shock, what 
# is the contribution of an income vs a contribution a consumption
# shock on the variation of income?


# impulse response function 
plot(irf(varfit))

?irf

#' The dotted lines show the 95 percent interval estimates of these effects.
#' The impulse (shock) to Dc at time zero has large effects the next period,
#' but the effects become smaller and smaller as the time passes.


#' The VAR function prints the values corresponding to the impulse response graphs.
irf(varfit)

par(mfrow=c(1,1))
plot(fevd(varfit))

#' Almost 100 percent of the variance in  Dc  is caused by  Dc  itself,
#' while some 85 percent in the variance of  Dy  is caused by  Dy  and the rest is caused by  Dc . 
