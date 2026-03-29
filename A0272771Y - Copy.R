set.seed(1101)
setwd('C:/Users/chenj/OneDrive/Desktop/DSA1101')
getwd()
df=read.csv('diabetes_5050.csv')
dim(df)
names(df)
attach(df)
head(df)
table(Diabetes_binary)
barplot(table(Diabetes_binary), xlab="Diabetes_binary", ylab="count")

#compare association between 2 quantitative variables BMI and Diabetes_binary
boxplot(BMI ~ Diabetes_binary)
summary(BMI[Diabetes_binary==0])
IQR(BMI[Diabetes_binary==0])
sd(BMI[Diabetes_binary==0])
summary(BMI[Diabetes_binary==1])
IQR(BMI[Diabetes_binary==1])
sd(BMI[Diabetes_binary==1])



#chi-squared test 
for (i in 2:dim(df)[2])
{x=chisq.test(df[i],Diabetes_binary)
print(names(df[i]))
print(x)}

for (i in 2:dim(df)[2])
{x=table(as.vector(df[i]),Diabetes_binary)
print(names(df[i]))
print(x)}

class(df[i])
class(as.data.frame(Diabetes_binary))
Diabetes_binary
dim(as.vector(df[2]))
length()
table(HighChol,Diabetes_binary)
table(CholCheck,Diabetes_binary)
table(Smoker,Diabetes_binary)
table(Stroke,Diabetes_binary)
table(HeartDiseaseorAttack,Diabetes_binary)
table(PhysActivity,Diabetes_binary)
table(Fruits,Diabetes_binary)
table(Veggies,Diabetes_binary)
table(HvyAlcoholConsump,Diabetes_binary)
table(AnyHealthcare,Diabetes_binary)
table(NoDocbcCost,Diabetes_binary)
table(GenHlth,Diabetes_binary)
table(DiffWalk,Diabetes_binary)
table(Sex,Diabetes_binary)
table(Age,Diabetes_binary)
table(Education,Diabetes_binary)
table(Income,Diabetes_binary)

#split data
#train data: 70692*0.8 ≈ 56554
#test data: 70692-56554=14138

df_train=df[1:56554,]
df_test=df[56555:70692,]
dim(df_train)
dim(df_test)

#decision tree
library(rpart)
library(rpart.plot)
n=dim(df)[1]; n
n_folds=5
folds_j <- sample(rep(1:n_folds, length.out = n))
# this is to randomly sample the indexes of subsets for the observation


cp=10^(-5:5); length(cp)
misC=rep(0,length(cp))     



#Use N-fold CV to find average mis-classification value for each cp

for(i in 1:length(cp)){
  
  misclass=0 #reset misclass value=0 after every loop because
  #we don't want to add up value from previous loop
  for (j in 1:n_folds) {
    test <- which(folds_j == j)
    train=df[-c(test),]     #any rows not used for test are used for training
    fit <- rpart(Diabetes_binary ~. , 
                 method="class", 
                 data=train,
                 control=rpart.control(cp=cp[i]),
                 parms=list(split='information'))
    
    new.data=data.frame(df[test,c(2:dim(df)[2])])
    ##predict label for test data based on fitted tree
    pred=predict(fit,new.data,type='class')
    misclass = misclass + sum(pred!=df[test,1])
  }
  misC[i]=misclass/n
}

plot(-log(cp,base=10),misC,type='b')

## determine the best cp in terms of
## misclassification rate



best.cp =cp[which(misC == min(misC))] ; best.cp
#best cp is 1e-04
# this is the value of cp that gives the lowest mis-classification rate

## Fit decision tree with that smallest cp
fit <- rpart(Diabetes_binary ~ ., 
             method="class", 
             data=df,
             control=rpart.control(cp=best.cp),
             parms=list(split='information'))

# to get the tree plotted:
rpart.plot(fit, type=4, extra=2, clip.right.labs=FALSE, varlen=0)
pred.fit=predict(fit,newdata=df[,2:dim(df)[2]],type="prob")
library(ROCR)

dim(df)
dim(Diab_y)
pred.fit = pred.fit[,2]
Diab_y = ifelse(Diabetes_binary == 1, 'yes', 0)
Diab_y=as.factor(Diab_y)
df$Diab_y=Diab_y
pred.dt=prediction(pred.fit,df$Diab_y)
roc_dt = performance(pred.dt, measure="tpr", x.measure="fpr")
auc2 = performance(pred.dt , measure ="auc")
auc2@y.values[[1]]

plot (roc_dt, lwd =2, main= 'Decision tree ROC curve') # lwd is to specify how thick the curve is
abline (a=0, b=1, col ="blue", lty =3) 
text(0.6,0.4, "AUC=0.8212926")

threshold <- round (as.numeric(unlist(roc_dt@alpha.values)) ,4) #in R, alpha.values means threshold
fpr <- round(as.numeric(unlist(roc_dt@x.values)) ,4)
tpr <- round(as.numeric(unlist(roc_dt@y.values)) ,4)

# adjust margins and plot TPR and FPR
par(mar = c(5 ,5 ,2 ,5))
# mar = a numerical vector of the form c(bottom, left, top, right) = c(5,4,4,2)


plot(threshold ,tpr , xlab ="Threshold", xlim =c(0 ,1) ,
     ylab = "True positive rate ", type ="l", col = "blue")
par( new ="True")
plot(threshold ,fpr , xlab ="", ylab ="", axes =F, xlim =c(0 ,1) , type ="l", col = "red",main='Decision Tree TPR vs FPR' )
axis(side =4) # to create an axis at the 4th side
mtext(side =4, line =3, "False positive rate")
text(0.4 ,0.27 , "FPR")
text(0.6 ,0.6 , "TPR")


cbind(threshold, fpr, tpr)
###best threshold, min FPR, and max TPR:
#0.5312 0.2755 0.8043


#Naive bayes
#split data
#train data: 70692*0.8 ≈ 56554
#test data: 70692-56554=14138
dim(df)
70692*0.5*0.8
0.5*70692
35346*0.8
#28276.8 approx 28277
35346-35346*0.8
#7069.2 approx 7070

df_train=rbind(df[1:28277,],df[35347:63623,])


df_test=rbind(df[28278:35346,],df[63624:70692,])
table(df_test[1])
dim(df_train)
dim(df_test)
dim(df_train)+dim(df_test)
library(e1071)
modelNB = naiveBayes(Diabetes_binary~., df_train)
resultsNB = predict(modelNB, df_test[,-1], type='raw')
table(resultsNB)
table(df_test[,1])


resultsNB <- resultsNB[, 2] #take prob = Yes
length(resultsNB)
Diab_y_NB=ifelse(df_test$Diabetes_binary == 1, 'yes', 0)
Diab_y_NB=as.factor(Diab_y_NB)
df_test$Diab_y_NB = Diab_y_NB
length(resultsNB)
length(df_test$Diab_y_NB)
table(df_test$Diab_y_NB)

pred_nb <- prediction(resultsNB, df_test$Diab_y_NB)
roc_nb = performance(pred_nb, measure="tpr", x.measure="fpr")
plot(roc_nb,lwd =2, main='Naive Bayes ROC curve')
abline (a=0, b=1, col ="blue", lty =3) 
text(0.6,0.4, "AUC=0.9762591")
auc1 <- performance(pred_nb , "auc")
auc1@y.values[[1]] #0.9762591


threshold <- round (as.numeric(unlist(roc_nb@alpha.values)) ,4) #in R, alpha.values means threshold
fpr <- round(as.numeric(unlist(roc_nb@x.values)) ,4)
tpr <- round(as.numeric(unlist(roc_nb@y.values)) ,4)

# adjust margins and plot TPR and FPR
par(mar = c(5 ,5 ,2 ,5))
# mar = a numerical vector of the form c(bottom, left, top, right) = c(5,4,4,2)


plot(threshold ,tpr , xlab ="Threshold", xlim =c(0 ,1) ,
     ylab = "True positive rate ", type ="l", col = "blue")
par( new ="True")
plot(threshold ,fpr , xlab ="", ylab ="", axes =F, xlim =c(0 ,1) , type ="l", col = "red",main='Naive Bayes TPR vs FPR' )
axis(side =4) # to create an axis at the 4th side
mtext(side =4, line =3, "False positive rate")
text(0.4 ,0.05 , "FPR")
text(0.8 ,0.85 , "TPR")


cbind(threshold, fpr, tpr)
