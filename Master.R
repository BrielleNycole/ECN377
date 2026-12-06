## ECN 377 - Master

library(wooldridge)

xj <- c(7,7,4,4)
yj <- c(3,6,5,2)          
pj <- c(0.3,0.2,0.1,0.4)  
EX  <- sum(xj*pj)            
EY  <- sum(yj*pj)    # E[Y | X = x]          
EXY <- sum(xj*yj*pj)        
Cov <- EXY - EX*EY  
EX2 <- sum((xj^2)*pj)
EY2 <- sum((yj^2)*pj)
VarX <- EX2 - EX^2           
VarY <- EY2 - EY^2   # Var(Y | X = x)          
sdX <- sqrt(VarX)            
sdY <- sqrt(VarY)            
Cor <- Cov / (sdX*sdY)
Cov/VarX             #population regression slope beta1

## ================= RULES FOR E, Var, Cov ============================
VarX <- 9
VarY <- 8
Cov <- -4.3
(3^2)*(VarX) + ((-2)^2)*(VarY) + 2*(3)*(-2)*(Cov)
#Var(aX+bY) = (a^2)(VarX) + (b^2)(VarY) + 2ab(Cov(x,y))

#Var(aX+b) = a^2(VarX)
#sd(aX + b) = |a| sd(x)
#E[aX + bY] = a*E[X] + b*E[Y] 
#E[aX + b] = a*E[X] + b
#Cov(a1*X + b1, a2*Y + b2) = a1*a2*Cov
#Y = b0 + b1*X + U
#E[Y|X=x]= b0 + b1*x

# ============================== OLS by hand ================================
x <- c(1,5,7,9,10)
y <- c(2,4,11,8,8)
b1    <- cov(x,y) / var(x)        #OLS slope
b0    <- mean(y) - b1 * mean(x)   #OLS intercept
yhat <- b0 + b1 * x               #fitted values
uhat = y - yhat                   #residuals from fitted values
uhat[3]                           #residual at observation 4

# =============================== OLS data ==============================
library(wooldridge)
data("wage1")
reg <- lm(wage ~ tenure, data=wage1)
reg$coeffients
b0 <- reg$coefficients[[1]]             # intercept            
b1 <- reg$coefficients[[2]]             # slope
reg$residuals[9]                        # residual at observation 9

nrow(wage1)                             # sample size
mean(wage1$wage)                        # a column with $
reg1 <- lm(wage ~ tenure, data = wage1) # y ~ x, data = the dataset
reg1$coefficients
reg1$residuals[2]                       # residual of the worker in row 2
mean(wage1$wage[wage1$educ == 12])      # average wage among workers with educ = 12

yhat <- b0 + b1 * x                     # predicted y at x = 6  (fitted value)
fitted_vals <- yhat
b1 * 4                                  # predicted CHANGE in y when x rises by 4
reg$fitted.values[9]                    # fitted value of observation 3
reg$residuals[9]                        # residual of observation 3 = actual - fitted
y[3] - (b0 + b1 * x[3])                 # the same residual, by hand
uhat = y - yhat                         # find residual from fitted value
uhat <- resids
-sum(c(-0.7,2.3,2.3,1.8))             # missing residual = minus the sum of the others
SSR <- sum(uhat^2)                      # find SSR
SSR <- sum(resids^2) 

#-----------------Exam 1 Data-------------------------
library(wooldridge)
data("ceosal1")
n <- nrow(ceosal1) #how many in sample
reg <- lm(salary ~ roe, data = ceosal1)
b0 <- reg$coefficients[1]
b1 <- reg$coefficients[2]
mean <- mean(ceosal1$roe)
#another example mean(wage1$wage[wage1])
cor <- cor(ceosal1$salary,ceosal1$roe)
data("wage1")
reg2 <- lm(wage ~ tenure, data=wage1)
b1 <- reg2$coefficients[2]
b0 <- reg2$coefficients[1]
yhat <- b0 + b1 * 13 #predicted y with tenure of 13 years
ychange <- b1*13 #y change with tenure rising from 3 to 16
r2_percent <- summary(reg2)$r.squared *100 #what percent of sample variation in wage is explained by tenure
residuals(reg2)[2] #residual of worker in second row of wage1

data("bwght")
reg2 <- lm(bwght ~ faminc, data = bwght) 
b0 <- reg2$coefficients[1]
b1 <- reg2$coefficients[2]
SST <- (nrow(bwght)-1) * var(bwght$bwght)        #(n-1)*var(y)
SSR <- (nrow(bwght)-1) * var(reg2$residuals)     #(n-1)*var(resids)
SSE <- (nrow(bwght)-1) * var(reg2$fitted.values) #(n-1)*var(fitted_vals)
R2  <- SSE/SST  
R2 <- summary(reg2)$r.squared
summary(reg2)

# ============================= OLS PROPERTIES ================================
sum(reg$residuals) = 0                      
sum(x * reg$residuals) = 0                 
b0 + b1 * mean(x) = mean(y)   #(xbar, ybar) is always on the OLS line

## ========================= SST, SSE, SSR, R^2 ========================
SST <- sum((y - mean(y))^2)             # total variation
SSR <- sum(reg$residuals^2)             # unexplained
SSE <- SST - SSR                        # explained
SSE / SST                               # R^2 = 1 - SSR / SST
summary(reg)$r.squared                  # check
100 * summary(reg)$r.squared            # "what percentage is explained?" -> a percent
SSE <- 187
R2 <- 0.39
SST<-SSE/R2
SST-SSE
#R2=SSE/SST
#R2=1-(SSR/SST)
#SST=SSE+SSR
#sum(uhat)=0
#delta_yhat = b1 * delta_x

## From summary numbers instead of data
n <- 25
VarY <- 16
SST <- (n - 1) * VarY   
SSE <- 90
R2 <- 0.3
SSR <- SSE / R2 - SSE   

# ======================== Table 2.3 Regression Models ========================
#level-level
changeY=b1*changeX
#level-log
changeY=(b1/100)*perchangeX
#log-level
perchangeY=100*b1*changeX
#log-log
perchangeY=b1*perchangeX
##   level-level:  change in y   = b1 * (change in x)
##   log-level:    % change in y = 100 * b1 * (change in x)
100*0.016*(-3)
##   level-log:    change in y   = (b1 / 100) * (% change in x)
##   log-log:      % change in y = b1 * (% change in x)

#log-level data set
lm(log(salary)~roe,data=ceosal1)
b1 <- lm(log(salary)~roe,data=ceosal1)$coefficients[2]
100*b1*2
#level-log regression
reg <- lm(salary~log(sales),data=ceosal1)
b1 <- reg$coefficients[2]
(b1/100)*10
#log-log data set
library(wooldridge)
data('bwght')
reg4 <- lm(log(bwght) ~ log(faminc), data = bwght)   
b1 <- reg4$coefficients[[2]] # elasticity: % change in salary from +1% sales
b1*15

#==================== Var with SSTx =======================
sigma <- #
  sigma <- sqrt(sum(reg$residuals^2)/(nrow(wage1)-2)) #from data
#or summary(reg)$sigma
sigma2 <- SSR/(n-2)
Varb1 <- sigma2/SSTx
SSTx <- (n-1)*VarX
sdb1 <- sigma/sqrt(SSTx)

# ====================== Multiple Linear Regression ========================
#Find predicted value y
8 + 1.8(x1) + 1.3(x2)
b0 <- 2
b1 <- 2.2
x1 <- 6
b2 <- -0.6
x2 <- 4
y <- b0 + b1*x1 + b2*x2
#Find change in y
changeY <- b1*x1 + b2*x2
#Using data to find predicted y
library(wooldridge)
data('wage1')
reg <- lm(wage ~ educ + exper + tenure, data = wage1)
b0 <- reg$coefficients[1] #intercept
b1 <- reg$coefficients[2] #educ
b2 <- reg$coefficients[3] #exper
b3 <- reg$coefficients[4] #tenure
y <- b0 + b1*16 + b2*5 + b3*2
p <- b2*10
100*(b1*1+b3*2)
exp(b0+b1*16+b2*5+b3*1)
#Using data to find percent change (log-level)
data(ceosal1)
reg <- lm(log(salary) ~ log(sales) + roe, data=ceosal1)
b0 <- reg$coefficients[1] #intercept
b1 <- reg$coefficients[2] #log sales
b2 <- reg$coefficients[3] #roe
#find perchange when change in roe is +10
perchange <- 100*b2*10 
#find predicted y with log function
exp(b0 + b1*log(5000) + b2*15)


#compute b2*d2
reg1 <- lm(wage ~ educ + exper, data=wage1)
reg2 <- lm(exper ~ educ, data=wage1)
b2hat <- coefficients(reg1)['exper']
d1tilde <- coefficients(reg2)['educ']
b2hat*d1tilde

#Find b2*d1
data("hprice1")
reg <- lm(sqrft ~ bdrms, data=hprice1)
reg2 <- lm(price ~ bdrms + sqrft, data=hprice1)
d1tilde <- reg$coefficients[2]
b2hat <- reg2$coefficients[3]
b2hat*d1tilde

#============Omitted Variable Bias=========================
#b1tilde = b1hat + b2hat * d1tilde
regSLR <- lm(colGPA ~ ACT, data=gpa1)         #SLR 
regMLR <- lm(colGPA ~ ACT + hsGPA, data=gpa1) #MLR
b1tilde <- regSLR$coefficients[2]             #SLR ACT slope
b1hat <- regMLR$coefficients[2]               #MLR ACT slope
b2hat <- regMLR$coefficients[3]               #MLR hsGPA slope
reg_delta <- lm(hsGPA ~ ACT, data=gpa1)       #omitted variable regression
d1tilde <- reg_delta$coefficients[2]          #relationship between hsGPA and ACT
bias <- b2hat*d1tilde                         #Bias(b1tilde)

# ====================== A standard error by hand ===========================
reg <- lm(wage ~ educ + exper, data=wage1)
xj <- wage1$educ
n <- nrow(wage1)
K <- 2   #educ and exper so two independent variables
df <- n - K - 1
SSR <- sum(reg$residuals^2)
sigma_hat <- sqrt(SSR/df)
SSTj <- (n-1)*var(xj)
regj <- lm(educ ~ exper, data=wage1)
rj2 <- summary(regj)$r.squared
se_xj <- sigma_hat/sqrt(SSTj*(1-rj2))
summary(reg) #std error for educ





# ========================== Problem Set 9 ================================
#14 find sd(b1)
sigma <- 7
x <- c(2,3,4,8,9)
SSTx <- sum((x-mean(x))^2)
sdb1 <- sigma/sqrt(SSTx)
sdb1
#15 find sigma2
n <- 48
SSR <- 183
sigma2 <- SSR/(n-2)
sigma^2
#16 seb1 (standard error of b1)
n <- 13
SSR <- 53
SSTx <- 21
SSTx <- (n-1)*(0.9^2) #(n-1)*(Sx^2)
SSTx <- sum((c(2,3,5,6,11)-mean(c(2,3,5,6,11)))^2)
sigma <- sqrt(SSR/(n-2))
sigma <- 7.9
seb1 <- sigma/sqrt(SSTx)
seb1
#find standard error of the regression (seb1)
library(wooldridge)
data('ceosal1')
reg <- lm(salary  ~ roe, data=ceosal1)
SSR <- sum(reg$residuals^2)
sigma <- sqrt(SSR/(nrow(ceosal1)-2))
summary(reg)
SSTx <- sum((ceosal1$roe - mean(ceosal1$roe))^2)
seb1 <- sigma/sqrt(SSTx)

# ============================ Problem Set 8 ==================================
#Q14
#when x is mulitplied by c, b1 us mulitplied by 1/c and b0 does not change
#dividing by k is multiplying by c=1/k

#15
#In a regression of y on x, every value x is mulitplied by 10 so the slope is divided by 10, the intercept does not change, and R2 does not change
.76*1000


#=========================== Problem Set 11 =================================
#Q1 precent change in y 
given <- 2.5 + 0.049*x1 - 0.052*x2
b1 <- 0.049
b2 <- -0.052
x1 <- 2
x2 <- 3
100*(b1*x1+b2*x2)

#Q2 Data
data(wage1)
reg<- lm(log(wage) ~ educ + exper + tenure, data=wage1)
b <- reg$coefficients
#Q2 Percent change in predicted wage with exper rise by 2 and tenure rise by 1
100*(b[3]*2 + b[4]*1) 

#Q3 Predict wage in dollar undoing log
exp(b[1]+b[2]*12+b[3]*10+b[4]*3) 

#Q5 Data
data(gpa1)
reg <- lm(colGPA~ACT+hsGPA, data=gpa1)
x1 <- mean(gpa1$ACT)
x2 <- mean(gpa1$hsGPA)
b <- reg$coefficients

#Q5 compute predicted colGPA at ACT and hsGPA
b[1]+b[2]*(x1)+b[3]*(x2) #or below
mean(gpa1$colGPA)

#Q6 Find sample mean y
given <- 4.2 + 2.4*x1 - 2.5*x2
b0 <- 4.2
b1 <- 2.4
b2 <- (-2.5)
x1 <- 2.6
x2 <- 3.6
yhat <- b0+b1*x1+b2*x2

#Q8 Data
data(vote1)
vote1$totexpend <- vote1$expendA + vote1$expendB
lm(voteA ~ expendA + expendB + totexpend, data=vote1)

#Q11 Find MLR slope
btilde <- b1hat + b2hat*dtilde
btilde <- 0.73
b2hat <- 1.23
dtilde <- (-0.33)
b1hat <- btilde - b2hat*dtilde

#Q12 Data
data(bwght)
reg <- lm(bwght ~ cigs, data=bwght)
summary(reg)
reg$coefficients

#Q13
reg2 <- lm(bwght~cigs+faminc, data=bwght)
reg2$coefficients

#=========================Problem Set 12====================
#Q8
data(hprice1)
reg <- lm(price~sqrft+bdrms+lotsize, data=hprice1)
nrow(hprice1)
df <- 88-3-1
SSR <- sum(reg$residuals^2)
sigma_hat <- sqrt(SSR/df)
#xj is bdrms 
xj <- hprice1$bdrms
SSTj <- sum((xj - mean(xj))^2) #or below
SSTj <- sum((hprice1$bdrms - mean(hprice1$bdrms))^2)
regj <- lm(bdrms~sqrft+lotsize,data=hprice1)
rj2 <- summary(regj)$r.squared
se_bdrms <- sigma_hat/sqrt(SSTj*(1-rj2))
summary(reg)$coefficients[3,2] #bdrms is b[3] and std error is column 2
summary(reg) #residual standard error: __ (sigma) on __ degrees of freedom

#PS13 Q14
install.packages('wooldridge')
library(wooldridge)
reg <- lm(bwght ~ cigs + faminc, data=bwght)
summary(reg)$coefficients
summary(reg)$coefficients[2,3] #second row (cigs), third column (t value)

#Q20
reg <- lm(log(price) ~ log(sqrft) + bdrms, data=hprice1)
b <- reg$coefficients
exp(b[1]+b[2]*log(2500)+b[3]*4)
-2/0

#===============================t-test======================================

## t = beta-hat / se, and under H0: beta = 0 it has a t distribution with df = n - K - 1.
## H1: beta > 0  ->  reject H0 if t > c,  c = qt(1 - alpha, df)   (right tail)
## H1: beta < 0  ->  reject H0 if t < c,  c = qt(alpha, df)       (left tail, c is negative)
## H1: beta != 0 ->  reject H0 if |t|>c,  c = qt(1 - alpha/2, df)   (alpha/2 in EACH tail)
## H0: beta = a  ->  t = (beta-hat - a) / se, then the same steps (one- or two-sided).

## ---- Example 4.1: is the return to experience positive?
## H0: beta = 0 vs H1: beta > 0 for exper
reg <- lm(log(wage) ~ educ + exper + tenure, data = wage1)
s <- summary(reg)$coefficients
s
t_exper <- s[3,3]     # s[row, column]
a <- 0.05
c_05 <- qt(1-a, df = nrow(wage1)-3-1)   # 5% critical value (hint: df = reg$df.residual)
c_01 <- qt(1-0.01, df= nrow(wage1)-3-1) # 1% critical value
## Reject H0 at 5%? At 1%?                    
## ANSWER: Reject at both because t>c
t_exper>c_05 #true so reject
t_exper>c_01 #true so reject

##======= Example 4.2: do larger schools do worse?
## H0: beta = 0 vs H1: beta < 0 for enroll
reg <- lm(math10 ~ totcomp + staff + enroll, data = meap93)
s <- summary(reg)$coefficients
s
t_enroll <- s[4,3]    # s[row,column]
c_left <- qt(0.05, df=nrow(meap93)-3-1)
## Reject H0 at 5%?                           
t_enroll<c_left #false so do not reject

##=======Example 4.3 Two Sided t-test
reg <- lm(colGPA ~ hsGPA + ACT + skipped, data=gpa1)
s <- summary(reg)$coefficients
s
t_skipped <- s[4,3]
c_05 <- qt(1-0.05/2, df= nrow(gpa1)-3-1)
c_01 <- qt(1-0.01/2, df=nrow(gpa1)-3-1)
abs(t_skipped)>c_05 #true so reject

## ---- Example 4.4 (one-sided): does crime rise more than one-for-one with enrollment? ----
## H0: beta = 1 vs H1: beta > 1 for log(enroll)
data("campus")
reg <- lm(log(crime) ~ log(enroll), data = campus)
s <- summary(reg)$coefficients
s
t_enroll <- (s[2,1]-1)/s[2,2] #H0: beta = a -> t = (bhat-a)/se
c_right <- qt(1-0.05, df=nrow(campus)-1-1)     # 5% critical value
c_two <- qt(1-0.05/2,df=nrow(campus)-1-1)
## Reject H0 at 5%?                           
t_enroll>c_right #true so reject
abs(t_enroll)>c_two #true so reject

#t test by hand aka anything other than bj=0
data("wage1")
reg <- lm(log(wage) ~ educ + exper + tenure, data = wage1)
s <- summary(reg)$coefficients
s
b_exper <- s[3,1]      # estimate for exper   (hint: s[row, column]; which row is exper?)
se_exper <- s[3,2]     # its standard error   (hint: same row, the "Std. Error" column)
t_hand <- b_exper/se_exper       # t value by hand      (hint: estimate / se)
t_table <- ______      # t value from s       (hint: the "t value" column)

#find upper bound  of 95% confidence interval for bj
bj <- -1.87
se_bj <- 1.63
c <- qt(0.975, df = 30)
c <- qt(1-0.05/2, df=30)
upper_bound <- bj+c*se_bj
## confidence intervals =============
## ---- Example 4.5 again: hprice2 ----
data("hprice2")
reg <- lm(log(price) ~ log(nox) + log(dist) + rooms + stratio, data = hprice2)
ci <- confint(reg, level = 1-0.05)  # 95% CI for every coefficient
ci

## ================= Part 1: p-values =========================
## ---- H0: beta = 0
data("gpa1")
reg <- lm(colGPA ~ hsGPA + ACT + skipped, data = gpa1)
s <- summary(reg)$coefficients
s
p_skipped <- s[4,4] 
p_ACT <- s[3,4]   
0.05>p_skipped #true so reject
0.01>p_skipped #true so reject
0.05>p_ACT #false so fail to reject
0.01>p_ACT #false so fail to reject

## ---- H0: beta = 1: build p by hand (Example 4.4) ----
data("campus")
reg <- lm(log(crime) ~ log(enroll), data = campus)
s <- summary(reg)$coefficients
s
t_enroll <- ((s[2,1])-1)/s[2,2]    # bj-1/se
s <- summary(reg)$coefficients
s
p_enroll <- 2*(1-pt(abs(t_enroll),df=nrow(campus)-1-1)) # two-sided p-value 
#or 2*(1-pt(abs(t_enroll),df=reg$df.residual))
## Reject at 5%? at 1%?                      
0.05>p_enroll #true so reject
0.01>p_enroll #false so fail to reject

reg <- lm(log(salary) ~ log(sales) + log(mktval) + ceoten, data = ceosal2)
s <- summary(reg)$coefficients
s
#find 
p_mktval <- s[3,4]
0.05>p_mktval
0.01>p_mktval
confint(reg, level=0.99)

t_sales <- ((s[2,1])-0.2)/s[2,2] #bhat-(given value)/sebj
p_sales <- 2*(1-pt(abs(t_sales),df= reg$df.residual))
confint(reg, level=0.95)
