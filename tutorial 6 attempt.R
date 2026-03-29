setwd('C:/Users/chenj/OneDrive/Desktop/DSA1101')
credit=read.csv('German_credit.csv')
dim(credit)
head(credit)
set.seed(1)

#1b 
#scaling data
credit[,2:5]=lapply(credit[,2:5], scale)
credit

#1c




numeric(100)

fit.iris = rpart(species~.) #. means to use all features X