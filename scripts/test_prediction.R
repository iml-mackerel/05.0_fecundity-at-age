########################################################################################
# script to demonstrate different options for FAA prediction and aggregation      ######
########################################################################################

library(mgcv)

# simulated relationship
inter <- 10
a <- 1
b <- 0.5
sd <- 0.2
n <- 10000

# training set (pelletier)
set.seed(1234)
x1 <- round(runif(n,1,10),0)
x2 <- round(rnorm(n,15,3),2)
y <- exp(inter+a*log(x1)+b*log(x2)+rnorm(n,0,sd))

df <- data.frame(y=y,x1=x1,x2=x2)

par(mfrow=c(4,2),mar = c(2.5, 2.5, 1, 0.5),oma = c(0, 0, 0, 0))
plot(df$y~df$x2)
plot(df$y~df$x1)

# fit model
m <- gam(log(y)~log(x1)+log(x2),data=df)
coef(m)

# predictions on (bio) data (df2)
df2 <- df

### Q: how to get fec + CI by age, on the original scale? bio database (many observations)
# 3 sources of bias:
# 1) observation variance (variance across all individuals of age 1, in terms of GSI)
# 2) parameter uncertainty (fitted model uncertainty)
# 3) bias from back transforming log scale.
# back transformation needs to account for all three...


# the following things are NOT the same and demonstrate differnt options (more or less statistically rigourous): 
# 0) true values
t0 <- tapply(y,x1,mean) 
points(t0,pch=16,col='red')

# 1) option 1 (predict on pre-aggregated data; Boudreau et al.)
plot(df$y~df$x1);points(t0,pch=16,col='red')

t1 <- exp(predict(m,data.frame(x1=sort(unique(df2$x1)),x2=tapply(df2$x2,df2$x1,mean)))) 
lines(t1,col='green')

t1l <- t1 - exp(predict(m,data.frame(x1=sort(unique(df2$x1)),x2=tapply(df2$x2,df2$x1,mean)-2*tapply(df2$x2,df2$x1,sd)))) # can't really do that...
t1u <- t1 + exp(predict(m,data.frame(x1=sort(unique(df2$x1)),x2=tapply(df2$x2,df2$x1,mean)-2*tapply(df2$x2,df2$x1,sd)))) 
lines(t1l,col='green',lty='dashed') # will overestimate the lower bound. see shrinkage!
lines(t1u,col='green',lty='dashed')

# 2) option 2 (predicted and then aggregate)
# model predicts the average on a lognormal distribution or hat(log(y)). Here you subsequently assume a normal one...
plot(df$y~df$x1);points(t0,pch=16,col='red')

df2$logpred <- predict(m,df2)
df2$logpred.sd <- predict(m,df2,se.fit = TRUE)$se.fit
t2 <- exp(tapply(df2$logpred,x1,mean))
lines(t2,col='blue')

t2l <- t2 - 2*tapply(exp(df2$logpred),x1,sd) # INCORRECT. Demo.
t2u <- t2 + 2*tapply(exp(df2$logpred),x1,sd)
lines(t2l,col='blue',lty='dashed')  
lines(t2u,col='blue',lty='dashed')

# 3) option 3: option 2 with correction for transformation to normal (better).
plot(df$y~df$x1);points(t0,pch=16,col='red')

sd <- tapply(df2$logpred,x1,sd)
t3 <- exp(tapply(df2$logpred,x1,mean)+sd^2/2)
lines(t3,col='darkblue')

sd <- sqrt(t3^2*(exp(tapply(df2$logpred,x1,sd)^2)-1)) # https://stats.stackexchange.com/questions/241187/calculating-standard-deviation-after-log-transformation
t3l <- t3 - 2*sd
t3u <- t3 + 2*sd
lines(t3l,col='darkblue',lty='dashed')  
lines(t3u,col='darkblue',lty='dashed')

# 4) option 4: option 2 (predict then aggregate) with duan's smearing estimator (very similar to option 3)
plot(df$y~df$x1);points(t0,pch=16,col='red')

p <- predict(m,df2, se.fit=TRUE)
smear <- mean(exp(residuals(m))) # https://en.wikipedia.org/wiki/Smearing_retransformation
t4 <- tapply(exp(p$fit) * smear,x1,mean)
lines(t4,col='lightblue')

t4l <- exp(p$fit - 1.96 * p$se.fit) * smear # averaging those bounds is not statistically rigorous.
t4u <- exp(p$fit + 1.96 * p$se.fit) * smear # averaging those bounds is not statistically rigorous.
t4l <- tapply(t4l,x1,mean)
t4u <- tapply(t4u,x1,mean)
lines(t4l,col='lightblue',lty='dashed')  # something wrong here...
lines(t4u,col='lightblue',lty='dashed')

# 5) option 5: there is covariance between the sds; include this based on simulation
library(MASS)

B <- 1000

beta_sim <- mvrnorm(B,mu = coef(m), Sigma = vcov(m))

X <- predict(m, df2, type="lpmatrix")
sigma2 <- summary(m)$scale
pred.sim <- exp(X %*% t(beta_sim) + sigma2/2)

t5 <- ldply(sort(unique(df2$x1)), function(xx){
    rows <- df2$x1==xx
    this <- pred.sim[rows,,drop=FALSE]
    cbind(
        age = xx,
        mean = mean(this),
        lwr = quantile(this, 0.025),
        upr = quantile(this, 0.975)
    )
    # cbind(
    #     age = xx,
    #     mean = mean(this),
    #     lwr = mean(this)-2*sd(this),
    #     upr = mean(this)+2*sd(this)
    # )
})
plot(df$y~df$x1);points(t0,pch=16,col='red')

lines(t5$mean,col='orange')
lines(t5$lwr,col='orange',lty='dashed')  
lines(t5$upr,col='orange',lty='dashed')


# average absolute error across all age classes
means <- cbind(age=sort(unique(x1)),t1,t2,t3,t4,t5=t5$mean)
means

apply(means[,-1],2,function(x){round(mean(abs(t0-x)*100/t0),2)})

lower <- cbind(age=sort(unique(x1)),t1l,t2l,t3l,t4l,t5l=t5$lwr)
lower

upper <- cbind(age=sort(unique(x1)),t1u,t2u,t3u,t4u,t5u=t5$upr)
upper

# whatever seed is used, t5 seems and is logically most appropriate?
# note: CI depends on n (narrower when smaller n) and can't be evaluated visually. plots just for comparison

