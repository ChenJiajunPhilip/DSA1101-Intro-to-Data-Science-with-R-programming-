setwd('C:/Users/chenj/OneDrive/Desktop/DSA1101')
banktrain=read.csv('bank-sample.csv')
head(banktrain)
library(rpart)
library(rpart.plot)
fit=rpart(subscribed~ job+ marital+ education+ default+ housing+ loan+ contact+ poutcome,
          method='class',
          data= banktrain,
          control=rpart.control(cp=0.01),
          parms=list(split='information')  
)

rpart.plot(fit, type=4 ,extra=2)

dim(banktrain)[1]

##drop unneeded columns
drops<-c("age", "balance", "day", "campaign", 
         "pdays", "previous", "month", "duration")
banktrain = banktrain[,!(names(banktrain) %in% drops) ]

length(banktrain[,9] == 'yes')
length(banktrain$subscribed == 'yes')
table(banktrain$subscribed)
table(banktrain[,9])
n=dim(banktrain)[1]; n

#randomly split data into 10 sets of (about) equal size
n_folds=10
set.seed(555)
folds_j=sample(rep(1:n_folds,length.out=n))
v=c(1:10)
sample(v)
cp=10^(-5:5);cp
length(cp)

#let misC be vector to store the misclassification rates
misC=rep(0,length.out=length(cp))

numeric(11)
