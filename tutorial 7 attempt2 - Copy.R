setwd('C:/Users/chenj/OneDrive/Desktop/DSA1101')
install.packages('rpart')
install.packages('rpart.plot')
library('rpart')
library('rpart.plot')

#Q1(a)        
churn=read.csv('churn.csv')
head(churn)
attach(churn)
dim(churn)
summary(as.factor(Churned))
churn=churn[,-1]
churn.X=churn[,-1]
head(churn.X)
?rpart
??parms
fit = rpart(Churned ~ Age+Married+Cust_years+Churned_contacts,
method='class',
data=churn,
control=rpart.control(minsplit=1),
parms=list(split='information'))
rpart.plot(fit, type=4, extra=2, clip.right.labs=FALSE)
#Q1(b)
Age=c(26,23,56,36,45,28,22,22,60,32)
Married=c(1,1,1,1,0,0,1,0,1,0)
Cust_years=c(2,3,5,5,2,2,3,3,2,3)
Churned_contacts=c(2,3,2,2,1,2,0,2,1,1)
new=data.frame(Age,Married,Cust_years,Churned_contacts)

predictions= predict(fit, newdata=new, type= 'prob')
predictions= predict(fit, newdata=new, type= 'class')
attributes(predictions)
names(predictions)=c(2821,96,5085,758,487,987,6061,3745,4709,2769)

#Q2 (tutorial 6)
iris=read.csv('iris.csv')
head(iris)
dim(iris)

fit2 = rpart(species~.,
             method='class',
             data= iris,
             control=rpart.control(minsplit=1),
             parms=list(split='gini')  
)

rpart.plot(fit2, type=4 ,extra=2 ,clip.right.labs=FALSE)




#use code below to make prediction using decision tree
predict(fit, newdata=newdata, type= 'prob')
OR
predict(fit, newdata=newdata, type= 'prob')

#Q2 tutorial 7
n=dim(iris)[1]; n
folds_j <- sample(rep(1:n_folds, length.out = n))
n_folds=5
for (j in 1:n_folds) {
  acc=0
  test <- which(folds_j == j)
  train=iris[-c(test),]     #any rows not used for test are used for training
  fit2 = rpart(species~.,
               method='class',
               data= train,
               control=rpart.control(minsplit=1),
               parms=list(split='gini') )
  new.data=data.frame(iris[test,c(1:4)])
  ##predict label for test data based on fitted tree
  pred=predict(fit,new.data,type='class')
  acc = acc+ sum(pred=iris[test,5])/150
}
accuracy=acc/n_folds
accuracy

set.seed(555)
n=dim(iris)[1]; n
folds_j_1 <- sample(rep(1:n_folds, length.out = n/3))
folds_j_2 <- sample(rep(1:n_folds, length.out = n/3))
folds_j_3 <- sample(rep(1:n_folds, length.out = n/3))
table(folds_j_1)
attach(iris)
head(iris)
table(iris$species)
data1=iris[species=='Iris-setosa',]
data2=iris[species=='Iris-versicolor',]
data3=iris[species=='Iris-virginica',]
acc=numeric(n_folds)
acc

test1=which(folds_j_1==1)
test2=which(folds_j_2==1)
test3=which(folds_j_3==1)


train1=data1[-test1,]
train2=data2[-test2,]
train3=data3[-test3,]
train=rbind(train1,train2,train3)
fit.iris=rpart(species~.,
               method='class', 
               data=train,
               control=rpart.control(minsplit =1),
               parms=list(split='information')
)
test=rbind(data1[test1,],data2[test2,],data3[test3,])

pred= predict(fit.iris, newdata=test[,-5],type='class')
confusion.matrix = table(pred, test[,5])
confusion.matrix
acc=sum(diag(confusion.matrix)/sum(confusion.matrix))
dim(train)
for (j in 1:n_folds){
  test1=which(folds_j_1==j)
  test2=which(folds_j_2==j)
  test3=which(folds_j_3==j)
  
  train1=data1[-test1,]
  train2=data2[-test2,]
  train3=data3[-test3,]
  
  train=rbind(train1,train2,train3)
  index(train)
  attributes(train)
  as.numeric(rownames(train))
  iris[-c(as.numeric(rownames(train))),]
iris[!as.numeric(rownames(train)),]
  fit.iris=rpart(species~.,
                 method='class', 
                 data=train,
                 control=rpart.control(minsplit =1),
                 parms=list(split='information')
                 )
  
  pred= predict(fit.iris, newdata=iris[-train,1:4])
  confusion.matrix = table(pred, test[,5])
}
v1=c(1,2)
v2=c(3,4)
matrix=rbind(v1,v2)
matrix
rownames(matrix)=c('x','y')

