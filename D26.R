## ECN 377 - Day 26 STARTER  |  p-values; confidence intervals
## ------------------------------------------------------------------
## p-value = smallest alpha at which we reject H0.   Reject H0 if alpha > p.
##   1. t = (beta-hat - a) / se      2. p = 2 * (1 - pt(abs(t), df = reg$df.residual))
##   (for a = 0, R reports p: the Pr(>|t|) column, column 4)
## 95% CI: confint(reg, level = 0.95).   a in the CI  =  fail to reject H0: beta = a (two-sided, 5%).
## Fill each ______ and ANSWER, then upload to GitHub.
## ------------------------------------------------------------------

library(wooldridge)

## ================= Part 1: p-values =========================
## ---- H0: beta = 0: read p from the table (Example 4.3) ----
data("gpa1")
reg <- lm(colGPA ~ hsGPA + ACT + skipped, data = gpa1)
s <- summary(reg)$coefficients
s
p_skipped <- s[4,4] 
p_ACT <- s[3,4]   

## skipped: reject at 5%? at 1%?             
0.05>p_skipped #true so reject
0.01>p_skipped #true so reject

## ACT: reject at 5%? at 1%?                
0.05>p_ACT #false so fail to reject
0.01>p_ACT #false so fail to reject

## ---- H0: beta = 1: build p by hand (Example 4.4) ----
data("campus")
reg <- lm(log(crime) ~ log(enroll), data = campus)
s <- summary(reg)$coefficients
s
t_enroll <- ((s[2,1])-1)/s[2,2]    # t for H0: beta = 1
p_enroll <- 2*(1-pt(abs(t_enroll),df=nrow(campus)-1-1)) # two-sided p-value 
        #or 2*(1-pt(abs(t_enroll),df=reg$df.residual))
## Reject at 5%? at 1%?                      
0.05>p_enroll #true so reject
0.01>p_enroll #false so fail to reject




## ================= Part 2: confidence intervals =============
## ---- Example 4.5 again: hprice2 ----
data("hprice2")
reg <- lm(log(price) ~ log(nox) + log(dist) + rooms + stratio, data = hprice2)
ci <- confint(reg, level = 1-0.05)  # 95% CI for every coefficient
ci
## Is -1 inside the log(nox) CI? Reject H0: beta = -1 at 5%?   
#Fail to reject because -1 is in the CI
## Is 0 inside? Reject H0: beta = 0 at 5%?                    
#Reject




## ================= PROBLEMS (your turn) =========================
## (a) p = 0.03 for H0: beta = 0. Reject at 0.05? at 0.01?     ANSWER:

## beta-hat = 0.30, se = 0.10, use c = 1.96 for a 95% CI
bhat <- 0.30
se <- 0.10
c <- 1.96
lower <- ______   # (b) lower bound
upper <- ______   # (b) upper bound
## (c) Reject H0: beta = 0 at 5%?  H0: beta = 0.2?  H0: beta = 0.6?   ANSWER: