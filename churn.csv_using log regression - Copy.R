setwd('C:/Users/chenj/OneDrive/Desktop/DSA1101')
churn=read.csv('churn.csv')
head(churn)
dim(churn)
churn=churn[,-1]
attach(churn)
names(churn)
Churned
table(Churned)
prop.table(table(Churned))
M1 = glm(Churned~. , data=churn , family=binomial(link= "logit")) 
summary(M1)