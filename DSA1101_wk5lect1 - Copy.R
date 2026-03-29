getwd()
x=c(-1,3,5)
y=c(-1,3.5,3)

plot(x,y)

lm(y~x)

M = lm(y~x)

summary(M)

# check goodness of fit model by a significance test
# to test if the built model is signifiant or not
# 2 statements: H null: mode is not significant
# H 1 (alternatve): model is significant
#aim to find eidence from data & built model to support H null

# p-value: is small: data provide not much evidence to support H null
#                  => reject H null

# p-value < 0.05 is small
# if p-value > 0.05, enough evidence to support the null
#                   => do not reject H null

set.seed(250)

#generate 100 value for IQ
rnorm(100, 100, 15)
x1=rnorm(100)
x2=rnorm(100)
y= 1 + 2*x1 -5*x2 + rnorm(100)
cbind(y, x1,x2)

M2 = lm(y~x1+x2)
summary(M2)
getwd()
setwd("C:/Users/chenj/OneDrive/desktop/DSA1101")