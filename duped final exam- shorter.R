## OLS: criteria: minimize the sum of the squared differences between the actual values of Y and fitted values of Y.

## SLR: the slope coefficient (b1) shows the average expected change in Y for a one unit change in X.

## correlation coefficient: negative (ex: -0.90) implies a strong inverse relationship between X and Y.

## heteroskedasticity : ocours when the variance of the error term Ui is not constant. 
########################################################################
# ECN 377 FINAL EXAM - R REFERENCE SCRIPT
# Open notes / open R.  Search for a section with Ctrl+F (or Cmd+F): "## 8."
# Round answers to hundredths ONLY at the very end (round(x, 2)).
########################################################################
# TABLE OF CONTENTS
#  0. Setup & data
#  1. Expected value / variance from a probability table
#  2. Sample mean, variance, sd, group means
#  3. Simple regression: OLS by hand, fitted values, residuals, R2
#  4. Functional form: rescaling, log-level, log-log, exp()
#  5. Unbiasedness, Var(b1) = sigma^2 / SST_X, bigger samples
#  6. Multiple regression: predictions, predicted changes, OLS properties
#  7. Omitted-variable bias
#  8. Variances & standard errors BY HAND (check vs summary)
#  9. t-statistics: H0: bj = 0 (what summary() tests)
# 10. One-sided tests (critical value method)
# 11. Two-sided tests
# 12. H0: bj = aj  (aj NOT zero)
# 13. p-values
# 14. Confidence intervals
# 15. Critical value cheat table
# 16. How to word conclusions
########################################################################


########################################################################
## 0. SETUP & DATA  (change the dataset/variables to match the question)
########################################################################
# install.packages("wooldridge")   # only if not installed
library(wooldridge)
data(wage1)      # examples: wage1, meap93, gpa1, campus, hprice2
# data(meap93); data(gpa1); data(campus); data(hprice2)

# If the question gives you a data frame already, just use its name below.
# Quick look:
head(wage1)
nrow(wage1)
names(wage1)


########################################################################
## 1. EXPECTED VALUE & VARIANCE FROM A PROBABILITY TABLE
########################################################################
## E[X] and Var(X) from a table
x <- c(1,7,13)            # values of X
p <- c(0.1, 0.5, 0.4)    # probabilities (must sum to 1)
# x <- c(10,23,43)            # values of X
# p <- c(0.5, 0.3, 0.2)    # probabilities (must sum to 1)
sum(p)                        # check = 1
EX <- sum(x * p)              # E[X]
EX
EX2 <- sum(x^2 * p)           # E[X^2]
varX <- sum((x - EX)^2 * p)   # Var(X) = E[(X-E[X])^2]
varX
varX_alt <- EX2 - EX^2        # same thing, shortcut
varX_alt
sdX <- sqrt(varX)             # standard deviation
sdX

## Find E[aX+bY]= aE[X] + bE[Y]
exptx <- 4
expty <- 3
a <- 5
b <- 2
expectxy <- (a * exptx) + (b * expty)
expectxy

## Find Var(aX+bY) = a^2 Var(X) + b^2 Var(Y) + 2ab Cov(X,Y)
varx <- 9
vary <- 4
covxy <- 1.5      # if X and Y independent, Cov = 0
a <- 5
b <- 2
# varx <- 10
# vary <- 12
# covxy <- -4.7      # if X and Y independent, Cov = 0
# a <- 2
# b <- -2
varaxby <- (a^2 * varx) + (b^2 * vary) + (2 * a * b * covxy)
varaxby

## Var(aX + b) = a^2 Var(X)  (adding a constant does nothing)
a <- 5
varx <- 9
varaX <- a^2 * varx
varaX

## FIND Cor(X,Y) joint distribution
x <- c(1, 5, 6, 7)
y <- c(6, 11, 12, 10)
p <- c(0.1, 0.4, 0.3, 0.2)
EX <- sum(x*p)
EY <- sum(y*p)
CovXY <- sum(x*y*p) - EX*EY
CorXY <- CovXY / sqrt(
  (sum(x^2*p)-EX^2) * (sum(y^2*p)-EY^2))
CorXY



########################################################################
## 2. SAMPLE MEAN, VARIANCE, SD, GROUP MEANS
########################################################################
## Sample mean, variance, sd of a variable
mean(wage1$wage)
var(wage1$wage)       # divides by n-1
sd(wage1$wage)
nrow(wage1)           # n

## Mean WITHIN a group (e.g., women)
data("wage1")
mean(wage1$wage[wage1$female == 1])
mean(wage1$wage[wage1$female == 0])
sd(wage1$wage[wage1$female == 1])
length(wage1$wage[wage1$female == 1])   # number in the group

## Difference in group means
mean(wage1$wage[wage1$female == 1]) - mean(wage1$wage[wage1$female == 0])

## Variance by hand: SST/(n-1)
y <- wage1$wage
sst_y <- sum((y - mean(y))^2)
sst_y
sst_y / (length(y) - 1)       # = var(y)

## sample mean ybar
b1 <- 1.7
b0 <- 1.6
b2 <- -1.4  
x1 <- 11.4
x2 <- 13.3
b0 + (b1 * x1) + (b2 * x2)


########################################################################
## 3. SIMPLE REGRESSION: OLS BY HAND, FITTED, RESIDUALS, R2
########################################################################
reg <- lm(wage ~ educ, data = wage1)
summary(reg)

## Coefficients
b0 <- reg$coefficients[1]
b1 <- reg$coefficients[2]
b0
b1

## OLS by hand:  b1 = Cov(x,y)/Var(x)   b0 = ybar - b1*xbar
x <- wage1$educ
y <- wage1$wage
b1_hand <- cov(x, y) / var(x)
b1_hand
b0_hand <- mean(y) - b1_hand * mean(x)
b0_hand
# alt: b1 = sum((x-xbar)(y-ybar)) / sum((x-xbar)^2)
sum((x - mean(x)) * (y - mean(y))) / sum((x - mean(x))^2)

## Fitted value (prediction) at a specific x
xnew <- 12
yhat <- b0 + b1 * xnew
yhat
# or:  predict(reg, newdata = data.frame(educ = 12))

## Predicted CHANGE in y when x changes by delta
delta_x <- 4
b1 * delta_x

## Fitted values and residuals
fitted_vals <- reg$fitted.values
resids <- reg$residuals
head(fitted_vals)
head(resids)
## Residual for ONE observation (e.g., row 1) = actual - fitted
wage1$wage[1] - fitted_vals[1]

## R-squared
summary(reg)$r.squared
## R2 by hand:  1 - SSR/SST   (= SSE/SST)
ssr <- sum(resids^2)
sst <- sum((y - mean(y))^2)
1 - ssr / sst
## R2 = squared correlation in simple regression
cor(x, y)^2

## Sums of squares
ssr
sst
sst - ssr      # SSE (explained)


########################################################################
## 4. FUNCTIONAL FORM: RESCALING, LOG-LEVEL, LOG-LOG, exp()
########################################################################
## Rescaling Y (multiply y by c): ALL coefficients (and se) multiply by c
## Rescaling X (multiply x by c):  that slope is DIVIDED by c. R2 never changes.
wage1$wage_cents <- wage1$wage * 100
summary(lm(wage_cents ~ educ, data = wage1))$coefficients
wage1$educ_months <- wage1$educ * 12
summary(lm(wage ~ educ_months, data = wage1))$coefficients

## LOG-LEVEL:  log(y) = b0 + b1 x      -> %change y = 100*b1*change in x
data(wage1)
reg_ll <- log(wage) ~ educ + exper + numdep, data = wage1)
summary(reg_ll)
b1 <- reg_ll$coefficients[2]
delta_x <- 16
100 * b1 * delta_x            # approx % change in wage per delta_x

## LOG-LOG (elasticity):  log(y) = b0 + b1 log(x)
## b1 = % change in y for a 1% change in x
reg_lg <- lm()   # +1 avoids log(0)
summary(reg_lg)
reg_lg$coefficients[2]

## 

## Predicted log(y) -> convert back to y with exp()
b0 <- reg_ll$coefficients[1]
b1 <- reg_ll$coefficients[2]
logyhat <- b0 + b1 * 12       # predicted log(wage) at educ = 12
logyhat
exp(logyhat)                  # predicted wage (the level)

## what percent does predicted y change? (log(y)hat)
b1 <- 0.034
b2 <- -0.024
dx1 <- 4
dx2 <- 1
pct_change_y <- 100 * (b1 * dx1 + b2 * dx2)
pct_change_y

## what percent does predicted salary change when sales rise by 4% (log-log predict)
reg <- lm(log(salary) ~ log(sales), data = ceosal1)
b1 <- summary(reg)$coefficients[2]
changex <- 4
b1 * changex

## MLR PREDICT
library(wooldridge)
data(wage1)
reg32 <- lm(log(wage) ~ educ + exper + numdep, data = wage1)
b <- coef(reg32)
# Plug in educ = 16, exper = 16, numdep = 1, then exponentiate
log_wage_hat <- b[1] + b[2] * 16 + b[3] * 16 + b[4] * 1
wage_hat <- exp(log_wage_hat)
round(wage_hat, 2)

## MLR PERCENT CHANGE IN WAGE 2 REGRESSIONS: we are using the same regression from the MLR predict above
pct_change <- 100 * (b[2] * 2 + b[3] * 9)
pct_change

## ------- QUICK FORM GUIDE -------
## level-level : y = b0 + b1 x         1 unit x -> b1 units y
## log-level   : log(y) = b0 + b1 x    1 unit x -> (100*b1)% y
## level-log   : y = b0 + b1 log(x)    1% x     -> (b1/100) units y
## log-log     : log(y) = b0 + b1 log x   1% x  -> b1 % y


########################################################################
## 5. UNBIASEDNESS, Var(b1) = sigma^2/SST_X, BIGGER SAMPLES
########################################################################
## Var(b1hat) = sigma^2 / SST_X   with   SST_X = (n-1) * S_X^2
sigma2 <- 25            # error variance (given)
n <- 100
sx2 <- 4                # sample variance of X (given)
sstx <- (n - 1) * sx2
sstx
varb1 <- sigma2 / sstx
varb1
sdb1 <- sqrt(varb1)
sdb1

## Sample k times as large -> sd of b1hat is divided by sqrt(k)
sd_old <- 0.50
k <- 4
sd_new <- sd_old / sqrt(k)
sd_new
## (variance is divided by k)

## Simulation: b1hat averages out to beta1 (unbiasedness)
set.seed(1)
beta0 <- 1
beta1 <- 2
reps <- 1000
n <- 50
b1s <- numeric(reps)
for (i in 1:reps) {
  xs <- rnorm(n)
  us <- rnorm(n)
  ys <- beta0 + beta1 * xs + us
  b1s[i] <- lm(ys ~ xs)$coefficients[2]
}
mean(b1s)     # close to beta1 = 2
sd(b1s)       # spread of b1hat


########################################################################
## 6. MULTIPLE REGRESSION: PREDICTIONS, CHANGES, OLS PROPERTIES
########################################################################
reg <- lm(wage ~ educ + exper + tenure, data = wage1)
summary(reg)
reg$coefficients

## Predicted value with several variables
b0 <- 3
b1 <- 0.5
b2 <- -1.2
x1 <- 1
x2 <- 6
# Calculate predicted value y-hat
y_hat <- b0 + b1 * x1 + b2 * x2
y_hat

b <- reg$coefficients
yhat <- b[1] + b[2] * 12 + b[3] * 10 + b[4] * 5   # educ=12, exper=10, tenure=5
yhat
# or:
predict(reg, newdata = data.frame(educ = 12, exper = 10, tenure = 5))

## Predicted CHANGE (ceteris paribus: change only the listed variables)
## e.g., exper +2 and tenure +2, educ fixed
b1 <- 0.5
b2 <- -1.2
dx1 <- 1
dx2 <- 6
delta_y_hat <- b1 * dx1 + b2 * dx2
delta_y_hat

## Each slope = ceteris paribus effect: "holding the other X's fixed,
## one more unit of Xj changes y by bj on average."

## log-level= %change_y = 100 * b1hat * change_x, and a fall means deltax is negative
b1 <- 0.042
deltay <- 100 * b1 * 2
deltay

## log-log : %change y = b1hat * %changex
b1 <- 0.82
change_x <- 2
b1 * change_x

## level-log : %change_y = b1/100 * change_x
b1 <- 
  change_x <- 
  deltay <- (b1/100) * change_x
deltay

## level-level : change_y = b1 * change_x
b1 <- 
  change_x <- 
  b1 * change_x

## predict variale in MLR
data("gpa1")
reg31 <- lm(colGPA ~ ACT + hsGPA, data = gpa1)
b <- coef(reg31)
pred_gpa <- b[1] + b[2] * 21 + b[3] * 3
pred_gpa

## --- OLS PROPERTIES ---
## 1. Line passes through the point of means
xbars <- c(1, mean(wage1$educ), mean(wage1$exper), mean(wage1$tenure))
sum(b * xbars)         # = mean(wage)
mean(wage1$wage)
## 2. Residuals average to zero
mean(reg$residuals)    # ~ 0 (tiny rounding)
## 3. Residuals uncorrelated with each X
cor(reg$residuals, wage1$educ)     # ~ 0
cor(reg$residuals, wage1$exper)    # ~ 0
cor(reg$residuals, wage1$tenure)   # ~ 0

## R2 and adjusted R2
summary(reg)$r.squared
summary(reg)$adj.r.squared

## MLR ASSUMPTIONS (for unbiasedness, Thm 3.1)
## MLR1 linear in parameters      MLR2 random sample
## MLR3 no PERFECT collinearity   (fails if X2 = c*X1, or dummies for ALL
##      categories + intercept, or n < K+1)
## MLR4 zero conditional mean E[u|X]=0  (fails with omitted variables,
##      wrong functional form, measurement error, simultaneity)
## MLR5 homoskedasticity Var(u|X) = sigma^2   (needed for the se formula, G-M)
## MLR6 normality u ~ N(0, sigma^2)           (needed for exact t distribution)

## sd(b1) 9x as large
## Under MLR1-MLR5, a regression has sd(b1hat) = 8.81. If the sample were approximately 9 times as large, with SST1 9 times as large and R1^2 unchaged, what would sd(b1) be?
sd_old <- 8.81
increase <- 9 
sd_new <- sd_old / sqrt(increase)

## multiple regression slope : b1hat = b1_tilde - b2hat * delta1_tilde
beta1_tilde <- 1.59
beta2_hat <- -0.66
delta1_tilde <- 0.64
beta1_hat <- beta1_tilde - beta2_hat * delta1_tilde
beta1_hat

## FIND Yi : Uihat + yihat
## FIND Ui : Yi - Yihat



########################################################################
## 7. OMITTED-VARIABLE BIAS
########################################################################
## True model: y = b0 + b1 x1 + b2 x2 + u     (long regression)
## We run:     y on x1 only                   (short regression)
## beta1_tilde = beta1_hat + beta2_hat * delta1_tilde        (3.23)
## Bias(beta1_tilde) = beta2 * delta1_tilde
data(wage2)
## OLS BIAS 3.23
long  <- lm(wage ~ educ + IQ, data = wage2)
short <- lm(IQ ~ educ, data = wage2)
aux   <- lm(IQ ~ educ, data = wage2)  # delta_tilde 1 
b2hat   <- long$coefficients[3]    # IQ coefficient from the multiple regression
delta1  <- aux$coefficients[2]     # educ slope from the IQ ~ educ regression
b2hat
delta1
bias <- b2hat * delta1
bias

## bias of SLR
b2 <- 7.89
delta_tilde1 <- 0.72
biasb1 <- b2 * delta_tilde1
biasb1

## Direction of bias (Table 3.2):
##                 Corr(x1,x2) > 0     Corr(x1,x2) < 0
## beta2 > 0       POSITIVE bias       NEGATIVE bias
## beta2 < 0       NEGATIVE bias       POSITIVE bias
## Positive bias = overestimate beta1.  Negative bias = underestimate.
## delta1 has the same sign as Corr(x1, x2).
cor(wage1$educ, wage1$exper)


########################################################################
## 8. VARIANCES & STANDARD ERRORS BY HAND  (Problem Set 12)
########################################################################
## Var(bj_hat) = sigma^2 / [ SSTj * (1 - Rj^2) ]
## se(bj_hat)  = sigma_hat / sqrt( SSTj * (1 - Rj2) )
## sigma_hat^2 = SSR / df,   df = n - K - 1

##sebjhat
sigma_hat <- 16.4
SSTj <- 543
Rj2 <- 0.64
sigma_hat / sqrt( SSTj * (1 - Rj2) )

## standard error (se) of a regression
reg <- lm(wage ~ educ + exper + IQ, data = wage2)
summary(reg)$sigma
## Rj2 from regression
reg37_aux <- lm(educ ~ exper + IQ, data = wage2)
summary(reg37_aux)$r.squared

n <- 37                   # or nrow(wage1) if no missing values
K <- 4                           # number of slope variables (NOT counting intercept)
df <- n - K - 1
df
reg$df.residual                   # check: same as df

ssr <- 3682
ssr
sigma2hat <- ssr / df             # estimate of sigma^2
sigma2hat
sigmahat <- sqrt(sigma2hat)       # "Residual standard error" in summary()
sigmahat
summary(reg)$sigma                # check

## Standard Error: (n-1)S^2x
n <- 11
ohat <- 16.4
sx <- 0.7
SSTx <- (n-1) * sx^2
seb1 <- ohat/sqrt(SSTx)
seb1

## For the variable of interest, e.g. educ (Xj = educ)
sstj <- sum((wage1$educ - mean(wage1$educ))^2)       # SST of Xj
sstj
aux <- lm(educ ~ exper + tenure, data = wage1)        # Xj on OTHER x's
r2j <- summary(aux)$r.squared                         # Rj^2
r2j
varbj <- sigma2hat / (sstj * (1 - r2j))
varbj
sebj <- sqrt(varbj)
sebj
summary(reg)$coefficients[2, 2]                       # check against R's se

## What makes Var(bj) BIGGER:   larger sigma^2 (noisier errors)
##                              smaller SSTj (less variation in Xj / smaller n)
##                              larger Rj^2 (more collinearity w/ other X's)
## VIF = 1/(1 - Rj^2)
1 / (1 - r2j)

## Gauss-Markov: under MLR1-MLR5, OLS is BLUE
## (Best = smallest variance, Linear, Unbiased Estimator)

## Pulling pieces from summary()
s <- summary(reg)$coefficients
s                                   # columns: Estimate, Std.Error, t value, Pr(>|t|)
s[2, 1]     # estimate of 2nd coefficient (row 2, col 1)
s[2, 2]     # std. error
s[2, 3]     # t value
s[2, 4]     # p-value


########################################################################
## 9. t-STATISTIC FOR H0: bj = 0   (what summary() reports)
########################################################################
reg <- lm(wage ~ educ + exper + tenure, data = wage1)
s <- summary(reg)$coefficients
bj <- s[2, 1]
sebj <- s[2, 2]
tstat <- bj / sebj          # = (bj_hat - 0)/se
tstat
s[2, 3]                     # check
## Under MLR6:  (bj_hat - bj)/se(bj_hat) ~ t with df = n-K-1
## (we use se instead of sd(bj_hat) because sigma is unknown)

## TSTAT ANOTHER WAY
## FIND TSTAT LOG-LOG (ANOTHER WAY)
data("hprice1")
reg <- lm(log(price) ~ log(assess), data = hprice1)
summary(reg)
b1 <- 1.01341
sebj1 <- 0.06
t <- (b1-1)/sebj1
t


########################################################################
## 10. ONE-SIDED TESTS (3 steps: compute t, find c, compare)
########################################################################
## Choose H1 from the wording:  "does X increase/raise Y?"  -> bj > 0
##                              "does X reduce/lower Y?"    -> bj < 0
## H0: bj = 0 always the null.  alpha = P(reject H0 | H0 true)
reg <- lm(wage ~ educ + exper + tenure, data = wage1)
s <- summary(reg)$coefficients
df <- reg$df.residual
alpha <- 0.05               # 0.10, 0.05, 0.01
bj <- s[2, 1]
sebj <- s[2, 2]
aj <- 0
tstat <- (bj - aj) / sebj
tstat

## H1: bj > aj   (right tail)    reject if t > c
c_right <- qt(1 - alpha, df)
c_right
tstat > c_right               # TRUE = reject H0

## H1: bj < aj   (left tail)     reject if t < c   (c is NEGATIVE)
c_left <- qt(alpha, df)
c_left
tstat < c_left                # TRUE = reject H0

## "Statistically significant at the 1% level" = reject H0 using alpha = 0.01
## Check all three levels quickly (right-tail):
c(tstat > qt(1 - 0.10, df), tstat > qt(1 - 0.05, df), tstat > qt(1 - 0.01, df))


########################################################################
## 11. TWO-SIDED TESTS
########################################################################
## H1: bj != aj     reject if |t| > c   with alpha/2 in each tail
alpha <- 0.05
c_two <- qt(1 - alpha / 2, df)
c_two
abs(tstat) > c_two            # TRUE = reject H0
## Under H0 t-stats pile up near 0; under H1 they drift away (more as n grows)


########################################################################
## 12. H0: bj = aj  (aj NOT zero)   Examples 4.4 and 4.5
########################################################################
## t = (bj_hat - aj)/se.  summary()'s t value ONLY tests bj = 0,
## so you MUST compute this one yourself.
data(hprice2)
reg <- lm(log(price) ~ log(nox) + log(dist) + rooms + stratio, data = hprice2)
s <- summary(reg)$coefficients
df <- reg$df.residual
j <- 2                         # row of the coefficient being tested (intercept = row 1)
aj <- -1                       # hypothesized value
alpha <- 0.05

bj <- s[j, 1]
sebj <- s[j, 2]
tstat <- (bj - aj) / sebj
tstat

## Two-sided  H1: bj != aj
abs(tstat) > qt(1 - alpha / 2, df)
## One-sided  H1: bj > aj
tstat > qt(1 - alpha, df)
## One-sided  H1: bj < aj
tstat < qt(alpha, df)

## FIND TSTAT (FROM GITHUB)


########################################################################
## 13. p-VALUES
########################################################################
## p-value = smallest significance level at which we would reject H0.
## Reject H0 if alpha > p.   Small p = evidence against H0.

## (a) aj = 0, two-sided: use the Pr(>|t|) column
s[j, 4]

## (b) any aj, TWO-sided
p_two <- 2 * (1 - pt(abs(tstat), df = reg$df.residual))
p_two

## (c) ONE-sided  H1: bj > aj
p_right <- 1 - pt(tstat, df = reg$df.residual)
p_right
## (d) ONE-sided  H1: bj < aj
p_left <- pt(tstat, df = reg$df.residual)
p_left
## Shortcut for one-sided when t has the "right" sign: p_one = p_two / 2

## Decision
alpha <- 0.05
p_two < alpha        # TRUE = reject H0


########################################################################
## 14. CONFIDENCE INTERVALS
########################################################################
## (1 - alpha) CI = bj_hat +/- c * se(bj_hat),  c = qt(1 - alpha/2, df)
alpha <- 0.05
cval <- qt(1 - alpha / 2, df)
lower <- bj - cval * sebj
upper <- bj + cval * sebj
c(lower, upper)

## Built in:
confint(reg, level = 0.95)
confint(reg, level = 0.99)       # WIDER than 95% (bigger critical value)
confint(reg, level = 0.90)
confint(reg)["log(nox)", ]       # one coefficient (use its name)

## Use the CI to test: is aj in the CI?
aj <- -1
(aj >= lower) & (aj <= upper)    # TRUE  = FAIL to reject H0: bj = aj  (two-sided, 5%)
# FALSE = REJECT
## One CI gives the test result for EVERY aj.
## 0 in the CI  <=>  p-value > alpha for H0: bj = 0.


########################################################################
## 15. CRITICAL VALUE CHEAT TABLE
########################################################################
##  H1            reject H0 if      c in R
##  bj > aj       t > c             qt(1 - alpha, df)
##  bj < aj       t < c             qt(alpha, df)       (c is negative)
##  bj != aj      |t| > c           qt(1 - alpha/2, df)
##
## Print the common ones for a given df:
df <- 100
alphas <- c(0.10, 0.05, 0.01)
rbind(one_sided = qt(1 - alphas, df), two_sided = qt(1 - alphas / 2, df))
## columns correspond to alpha = 0.10, 0.05, 0.01
## Large df -> t approx normal: 1.28, 1.645, 2.33 (one-sided); 1.645, 1.96, 2.58 (two-sided)

## find critical value at 5% level
qt(0.975, df = 13)
## at the 1% level, two tailed 
qt(1 - 0.005, df = 31)

## find t-stat for testing H0: Bj1
#hint: t = (bjhat - aj)/se(bj)
bj <- 0.06
sebj <- 0.25
t <- (bj - 1)/sebj
t

## h0
t = -1.80
c = -1.67
## t < c

## h1
t = 1.80
c = 2
## t < c ; fail to reject both


qt(0.95, df = reg$df.residual)

data(discrim)
reg <- lm(log(psoda) ~ prpblck + log(income) + prppov, data=discrim)
summary(reg)

df <- reg$df.residual

qt(1 - 0.01/2, df)
reg$df.residual

data("hprice1")
reg <- lm(log(price) ~ log(assess), data = hprice1)
b1 <- summary(reg)$coefficents[2]
summary(reg)
t <- (b1-1)/0.06
t

## PROBLEM SET 15
# remeber: aj in the CI -> fail to reject
#       : bj = aj, not in the CI -> reject
# if 0 is inbetween the 2 values, FAIL TO REJECT

# find two sided p value
data (ceosal2)
reg <- lm(log(salary) ~ log(sales) + log(mktval) + ceoten, data = ceosal2)
summary(reg)$coefficients[3,4]  ##pval of mktval
## see the intervals!!!
confint(reg, level = 0.99)
## find tstatistic for H0 blog()
# t= (bhat - log given)/sebhat
b1hat <- summary(reg)$coefficients[2,1]
se <- summary(reg)$coefficients[2,2]
t <- (b1hat - 0.2)/se
## find two sided p value for above
2 * (1 - pt(abs(t), df = reg$df.residual))

# find lower bound of 95% confidence 
confint(reg, level = 0.95)
########################################################################
## 16. HOW TO WORD CONCLUSIONS (copy and fill in)
########################################################################
## - Interpretation of slope:
##   "Holding [other variables] fixed, a one-unit increase in [X] is
##    associated with a [b1] unit change in [Y], on average."
## - Reject:  "We reject H0 at the [5]% level.  There is statistically
##    significant evidence that [bj > / < / != aj]."
## - Fail to reject: "We fail to reject H0 at the [5]% level; the evidence is
##    not strong enough to conclude [H1]."  (NEVER say "accept H0".)
## - p-value: "p = [..] < alpha = [..], so reject H0."
## - CI: "We are 95% confident the true effect lies between [lower] and [upper]."
## - Omitted variable bias: "beta2 is [+/-] and x1, x2 are [pos/neg]
##    correlated, so the bias is [positive/negative]: the estimate is
##    [too large / too small]."

## Percentages --> decmimal and etc.: If X is multiplied by 100, divide the slope by 100. If X is divided by 100, multiply the slope by 100.