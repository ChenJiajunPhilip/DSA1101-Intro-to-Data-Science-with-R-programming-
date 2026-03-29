setwd('C:/Users/chenj/OneDrive/Desktop/DSA1101')
banktrain=read.csv('bank-sample.csv')
#10-fold CV
dim(banktrain)
library(rpart)
library(rpart.plot)
drops=c('age','balance','day','campaign','pdays','previous','month','duration')
banktrain=banktrain[,!(names(banktrain) %in% drops)]
head(banktrain)

length(which(banktrain[,9]=='yes'))

table(banktrain$subscribed)

#randomly split data into 10 sets of equal size (200 each)
#overall proportion of 'yes' is about 10% of entire dataset
#however, proportion of 'yes' might not be the same in each fold 

n=2000
n_folds=10
folds_j=sample(rep(n_folds, length.out=n))
folds_j

cp=10^(-5:5)
cp