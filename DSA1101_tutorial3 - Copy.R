getwd()
setwd("C:/Users/chenj/OneDrive/desktop/DSA1101")
df=read.table('Colleges.txt',header=TRUE, sep='\t')
head(df)
attach(df)
?read.table

M1=lm(Acceptance~SAT)
M1
summary(M1)
#Q1a)
# y=202.2677-0.1301x
# Acceptance = 202.2677-0.1301SAT

simple<-function(x,y){beta_1 <- (sum(x*y)-mean(y)*sum(x))}


