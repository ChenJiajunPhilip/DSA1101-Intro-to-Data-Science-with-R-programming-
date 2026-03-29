set.seed(2811)
setwd('C:/Users/user/Desktop/DSA1101')

#Q1a TRUE
#Q1b FALSE
#Q1c TRUE
#Q1d FALSE
#Q1e FALSE

#Q2a
#Answer: A
#Q2b
#Answer: B
#Q2c
#Answer: D
#Q2d
#Answer: Not pictured
#Q2e
#Answer: C

#Q3
data1=read.csv('data1-finals.csv')
head(data1)
dim(data1)
M1 = glm(Y~Duration+T , data=data1 , family=binomial(link= "logit"))
summary(M1)
#Part I
#1.
#ln(p/(1-p)) = -1.401 + 0.0682*Duration - 1.666*T
#where p = P(Y=1)
#ln is natural log
#p is the probability of success of response variable Y
#where -1.401 is the intercept,
#0.0682 is the coefficient of duration
#-1.666 is the coefficient of T 

#2
#the intercept has p value of 0.200 which is greater than 0.1, thus is is not significant

#3
#0.0682 is the coefficient of D. This means the greater the duration of the surgery,
#the greater the probability of sore throat on waking from general anesthesia,
#thus the greater the log odds of sore throat on waking from general anesthesia.

#4
#-1.666 is the coefficient of T . This means the usage of laryngeal mask airway
#decreases the probability of sore throat on waking from general anesthesia,
#and thus decreases the log odds of sore throat on waking from general anesthesia.

#5
library(ROCR)
prob=predict(M1, newdata = data1, type = 'response')
data1$Y=as.factor(data1$Y)
attach(data1)
pred = prediction(prob , Y )
roc = performance(pred , "tpr", "fpr")
auc = performance(pred , measure ="auc")
auc@y.values[[1]]
#AUC=0.868
plot(roc , col = "red", main = paste(" Area under the curve :", round(auc@y.values[[1]] ,4)))

#6
threshold <- round (as.numeric(unlist(roc@alpha.values)) ,4) #in R, alpha.values means threshold
fpr <- round(as.numeric(unlist(roc@x.values)) ,4)
tpr <- round(as.numeric(unlist(roc@y.values)) ,4)

# adjust margins and plot TPR and FPR
par(mar = c(5 ,5 ,2 ,5))
# mar = a numerical vector of the form c(bottom, left, top, right) = c(5,4,4,2)


plot(threshold ,tpr , xlab ="Threshold", xlim =c(0 ,1) ,
     ylab = "True positive rate ", type ="l", col = "blue")
par( new ="True")
plot(threshold ,fpr , xlab ="", ylab ="", axes =F, xlim =c(0 ,1) , type ="l", col = "red" )
axis(side =4) # to create an axis at the 4th side
mtext(side =4, line =3, "False positive rate")
text(0.4 ,0.3 , "FPR")
text(0.6 ,0.75 , "TPR")

#7
cbind(threshold, fpr, tpr)
#When threshold is 0.204,FPR is 0.462, while TPR is 1.000.

#8
head(data1)

df1=data.frame(Patient='A',Duration=80,T=0)
df2=data.frame(Patient='B',Duration=125,T=1)
df=data.frame(rbind(df1,df2))
ans=predict(M1, newdata = df, type = 'response')
exp(ans[1])/(1+exp(ans[1]))
#A has probability of 0.728 of sore throat after surgery
exp(ans[2])/(1+exp(ans[2]))
#B has probability of 0.730 of sore throat after surgery
#Part II
#9
library(e1071)
M2 <- naiveBayes(Y ~ Duration+T , data1) 

#10
results <- predict(M2,data1,"class")
cbind(results,data1[4])
confusion.matrix=table(results,Y)
sum(diag(confusion.matrix))/sum(confusion.matrix)
#accuracy=0.829

#11
predict(M2, df,"raw")
#probability of A having sore throat after surgery is 0.997
#probability of B having sore throat after surgery is 1.000

#Part III
#12
library('rpart')
library('rpart.plot')
M3 <- rpart(Y~ Duration+T , 
             method='class',
             data=data1,
             control=rpart.control( minsplit=4),
             parms=list(split='information')  
)

#13
rpart.plot(M3, type=4 ,extra=2 ,clip.right.labs=FALSE)
#Duration is the most important

#14
DT=predict(M3, newdata=data1, type= 'class')
Y
confmat=table(DT,Y)
sum(diag(confmat))/sum(confmat)
#accuracy=0.914

#15
predict(M3, newdata=df, type= 'class')[1]
predict(M3, newdata=df, type= 'class')[2]
#Decision tree predicts both patients A and B will have sore throat after surgery.

#Q4
#1
data2=read.csv('data2-finals.csv')
head(data2)
kout=kmeans(data2[ , c(1,2,3,4)], centers=2)
K = 10 

wss <- numeric(K)
for (k in 1:K) { 
  wss[k] <- sum(kmeans(data2[,c(1,2,3,4)],centers=k)$withinss )
}

#2
plot(1:K, wss, col = "red", type="b", xlab="Number of Clusters",  ylab="Within Sum of Squares")
#I would use k=3 as WSS is minimised while k is not too large. 
#Beyond k=3, each subsequent increase in k only leads to an insignificant decrease in WSS.

#3
kout=kmeans(data2[ , c(1,2,3,4)], centers=3)
kout$centers
#centroid-1: (5.006, 3.418, 1.464, 0.244), no. of observations=50
#centroid-2: (6.850, 3.074, 5.742, 2.071), no. of observations=38
#centroid-3: (5.902, 2.748, 4.394, 1.434), no. of observations=62
kout$size
