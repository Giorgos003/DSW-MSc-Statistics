install.packages("ISLR2")
library("ISLR2")
#plots (barplot, hist) for Purchases 
#At start we add a Purchase rate per category of a variable = P(Purchase = Yes | category)
#with some barplots for MKOOPKLA (purchasing power) ,  MGEMLEEF (average age)
#PPERSAUT (car policy contribution), PBRAND (fire policy contribution)
rate <- function(v) prop.table(table(Caravan[[v]], Caravan$Purchase), 1)[, "Yes"]

par(mfrow = c(2, 2))
barplot(rate("MKOOPKLA"),main="Purchase rate by MKOOPKLA",
        xlab="MKOOPKLA",ylab="Purchase rate")
barplot(rate("MGEMLEEF"),main="Purchase rate by MGEMLEEF",
        xlab="MGEMLEEF",ylab="Purchase rate")
barplot(rate("PPERSAUT"),main="Purchase rate by PPERSAUT",
        xlab="PPERSAUT",ylab="Purchase rate")
barplot(rate("PBRAND"),main="Purchase rate by  PBRAND",
        xlab="PBRAND",ylab="Purchase rate")
#after that we see some histograms with who Purchase and who not
# Total number of policies per client
Caravan$nPolicies <- rowSums(a)
# Groups: purchased 
yes <- Caravan[Caravan$Purchase == "Yes", ] #348 obs. of 87 variables
par(mfrow = c(2, 2))
hist(yes$nPolicies, main = "Purchased", xlab = "Total number of policies")
# Groups: no purchases
no <- Caravan[Caravan$Purchase == "No", ] #5474 obs. of 87 variables

hist(no$nPolicies,  main = "Did not purchase", xlab = "Total number of policies")

#now we do some hypothesis test with a=00.5
# Decision: p > alpha -> do not reject H0,  p <= alpha -> reject H0
# at start we do two means (independent samples): total number of policies
# H0: m1 = m2   H1: m1 != m2   (1 = purchased, 2 = did not purchase)

# Normality check: Q-Q plot and Kolmogorov-Smirnov
X <- yes$nPolicies
Y <- no$nPolicies
summary(X); summary(Y)
#   Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
#0.000   1.750   3.000   2.655   4.000   9.000 
#Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
#0.000   1.000   1.000   1.853   3.000  16.000 
length(X); length(Y)
#[1] 348
#[1] 5474

par(mfrow = c(2, 2))
hist(X); qqnorm(X); qqline(X)

hist(Y); qqnorm(Y); qqline(Y)
#The Q-Q plot of the total number of policies shows clear deviations from the reference line,
#especially in the right tail, indicating a right-skewed, 
#discrete distribution that is not normal.

par(mfrow = c(1, 1))
#Warning message:
#In ks.test.default(X, "pnorm", mean(X), sd(X)) :
  #ties should not be present for the one-sample Kolmogorov-Smirnov test
ks.test(X, "pnorm", mean(X), sd(X))
ks.test(Y, "pnorm", mean(Y), sd(Y))
#The Kolmogorov-Smirnov test gives a warning about ties,
# because the variable is discrete (integer counts), so its p-value is approximate.
#Given how small it is (p < 0.001) and the clear deviation in the Q-Q plot,
#the conclusion that the data are not normal does not change.

# Equality of variances (F-test) -> determines var.equal
var.test(X, Y)
#The F-test rejects the hypothesis of equal variances 
#(F = 1.26, p = 0.0018; 95% CI for the variance ratio: [1.09, 1.48],
#which does not contain 1). We therefore use Welch's t-test (var.equal = FALSE)
#for the comparison of means.
t.test(X, Y, var.equal = FALSE)
#t = 9.2106, df = 382.72, p-value < 2.2e-16
#alternative hypothesis: true difference in means is not equal to 0

# Non-parametric test (Mann-Whitney), since normality is violated
wilcox.test(X, Y)
#W = 1255133, p-value < 2.2e-16
#alternative hypothesis: true location shift is not equal to 0

# Bootstrap 95% c.i. for the difference of means (10000 resamples with replacement)
bootmeandiff <- numeric(10000)
for (i in 1:10000) {
  bootmeandiff[i] <- mean(sample(X, replace = TRUE)) - mean(sample(Y, replace = TRUE))
}
summary(bootmeandiff)
hist(bootmeandiff)
quantile(bootmeandiff, probs = c(0.025, 0.975))   #[0.63, 0.97]
#the null difference is rejected because of all are in 0

ks.test(X, Y)
#Warning message:
#In ks.test.default(X, Y) :
  #p-value will be approximate in the presence of ties

#now two means (MINKGEM)
var.test(yes$MINKGEM, no$MINKGEM)
#F = 0.97239, num df = 347, denom df = 5473, p-value = 0.7391
#alternative hypothesis: true ratio of variances is not equal to 1
t.test(yes$MINKGEM, no$MINKGEM, var.equal = TRUE)   # equal variances (p > 0.05)
#t = 6.9083, df = 5820, p-value = 5.428e-12
#alternative hypothesis: true difference in means is not equal to 0
wilcox.test(yes$MINKGEM, no$MINKGEM)
#W = 1176300, p-value = 2.109e-14
#alternative hypothesis: true location shift is not equal to 0

#purchase rate for clients with / without a car policy
#     H0: p1 = p2   H1: p1 != p2

has_car <- Caravan$APERSAUT > 0
success <- c(sum(Caravan$Purchase[has_car]  == "Yes"),
             sum(Caravan$Purchase[!has_car] == "Yes"))
n <- c(sum(has_car), sum(!has_car))
success; n; success / n
#[1] 276  72
#[1] 2977 2845
#[1] 0.09271078 0.02530756
prop.test(success, n)
#X-squared = 116.4, df = 1, p-value < 2.2e-16
#alternative hypothesis: two.sided
#95 percent confidence interval:
  #0.05514955 0.07965691
#sample estimates:
  #prop 1     prop 2 
#0.09271078 0.02530756 

#Chi-squared test of independence (contingency table)
#     H0: Purchase and the variable are independent   H1: dependent

#MKOOPKLA
tab1 <- table(Caravan$MKOOPKLA, Caravan$Purchase)
tab1
chisq.test(tab1)
#data:  tab1
#X-squared = 82.888, df = 7, p-value = 3.545e-15
#PPERSAUT: rare categories grouped (0, 5, 6, other)
ppers <- ifelse(Caravan$PPERSAUT %in% c(0, 5, 6), Caravan$PPERSAUT, 99)
tab2 <- table(ppers, Caravan$Purchase)
tab2
chisq.test(tab2)
#X-squared = 194.69, df = 3, p-value < 2.2e-16
#Warning message:
#In chisq.test(tab2) : Chi-squared approximation may be incorrect

#MGEMLEEF
tab3 <- table(Caravan$MGEMLEEF, Caravan$Purchase)
tab3
chisq.test(tab3)
#X-squared = 3.2919, df = 5, p-value = 0.6551

#Warning message:
  #In chisq.test(tab3) : Chi-squared approximation may be incorrect
fisher.test(tab3)     # Fisher's test for tables that violate the chi-squared condition
#p-value = 0.689
#alternative hypothesis: two.sided
