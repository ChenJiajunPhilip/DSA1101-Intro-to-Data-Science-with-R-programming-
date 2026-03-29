setwd('C:/Users/user/Desktop/DSA1101')
################# STOCK MARKET EXAMPLE

market = read.csv("Smarket.csv")
dim(market) #1250 10
head(market)
summary(market)
summary(market[,2:10])




###################################  PREPARING DATA TO FORM MODEL AND TO TEST MODEL


# to separate the data above to two parts: 
# one part is used to train the model
# another part is to test the model.
# We'll select the rows that belong to the years before 2005 to train model 
# index of the rows before year 2005 is in the vector "train":


train =(market$Year <2005)# index of the rows in the years from 2001 to 2004 for training set
head(train)
# create data that having rows before year 2005:
train.data = market[train,]
tail(train.data)

# the rest of rows in "market" is for testing model:
test.data  = market[!train ,] # take the year 2005 as test set
head(test.data)

dim(test.data)

install.packages("class")
library(class)

# form a SET OF FEATURES for the training; and for testing:

train.x = train.data[,c("Lag1","Lag2","Lag3","Lag4","Lag5")]
test.x = test.data[,c("Lag1","Lag2","Lag3","Lag4","Lag5")]


# form the RESPONSE for the training; and for testing:
train.y = train.data[,c("Direction")]
test.y = test.data[,c("Direction")]



###################################  FORMING MODEL = FORMING THE CLASSIFIER

set.seed(1)
knn.pred = knn(train.x,test.x,train.y,k=1)  # KNN with k = 1
knn.pred
class(knn.pred)
data.frame(test.y,knn.pred)
############ THE CLASSIFER FORMED BY KNN WAS CREATED, named knn.pred

############ TO CHECK HOW GOOD THE CLASSIFER ABOVE IS, WE MAY USE ACCURACY:

confusion.matrix=table(knn.pred, test.y)
confusion.matrix 
sum(diag(confusion.matrix))/sum(confusion.matrix) # 0.515873
# (55+75)/252 ~ 51.59% of the observations are correctly predicted


############ FORM ANOTHER CLASSIFIER BY KNN BUT WITH K = 10:

knn.pred = knn(train.x,test.x,train.y,k=10)  # KNN with k = 10

confusion.matrix=table(knn.pred, test.y)
confusion.matrix
sum(diag(confusion.matrix))/sum(confusion.matrix) # 0.5357143




########################## N-FOLD CROSS VALIDATION 
#sample(vector,number of terms to sample)
sample(1:12,3)
#default no. of terms sampled is everything
sample(1:12)

#  A small example on dividing whole data set into n folds  #################
n_folds=3
Number_of_datapoints=12 # sample size
index=rep(1:n_folds,length.out = Number_of_datapoints)
index
s = sample(index); s #sample() -> randomly select
table(s) 
cbind(1:12,s) 
# dataset of 12 points is devided into 3 folds randomly, each fold has 4 points.
# the 4 points for each of 3 folds are selected from the dataset following s. For example,
# s = 3 1 1 3 2 2 2 2 1 3 1 3
# then, the first data point belongs to 3rd fold. The next 2 points belong to 1st fold, etc.
##################################################

## 5-fold Cross-Validation for KNN with k=1, 5, 10, etc. for the data set Smarket.csv

X=market[,c("Lag1","Lag2","Lag3","Lag4","Lag5")] # columns of explanatories/features
Y=market[,c("Direction")] # response variable Y

dim(market) # 1250 data points/observations
dim(X)
length(Y)


n_folds=20

folds_j <- sample(rep(1:n_folds, length.out = dim(market)[1] )) 

table(folds_j)

err=numeric(n_folds)
acc=numeric(n_folds)

###################################################################################################
#for (j in 1:n_folds) {
#	test_j <- which(folds_j == j) # get the index of the points that will be in the test set
#	pred <- knn(train=X[ -test_j, ], test=X[test_j, ], cl=Y[-test_j ], k=25) # KNN with k = 1, 5, 10, etc
#                      #'-test_j' => everything except test_j
#	
#	err[j]=mean(Y[test_j] != pred)
#	acc[j]=mean(Y[test_j] == pred) 
#      # this acc[j] = sum(diag(confusion.matrix))/sum(confusion.matrix), where confusion.matrix=table(Y[test_j],pred)
#
#}
#err
#acc #accuracy for each fold 
#error=mean(err); error 
#accur=mean(acc); accur  #average accuracy of all N folds
#####################################################################################
k=50
error=numeric(k)
accur=numeric(k)
for (i in 1:k){
  err=0
  acc=0
for (j in 1:n_folds) {
  test_j <- which(folds_j == j) # get the index of the points that will be in the test set
  pred <- knn(train=X[ -test_j, ], test=X[test_j, ], cl=Y[-test_j ], k=i) # KNN with k = 1, 5, 10, etc
  #'-test_j' => everything except test_j
  
  err[j]=mean(Y[test_j] != pred)
  acc[j]=mean(Y[test_j] == pred) 
  # this acc[j] = sum(diag(confusion.matrix))/sum(confusion.matrix), where confusion.matrix=table(Y[test_j],pred)
  
}
err
acc #accuracy for each fold 
error[i]=mean(err)
accur[i]=mean(acc) 
}
df=data.frame(error,accur) #error rate and accuracy rate for each K
#error rate = 1 - accuracy
which(df[,2]==max(df[,2])) #which k has largest accuracy? 
#k=20
