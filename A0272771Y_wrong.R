set.seed(1101)
setwd('C:/Users/chenj/OneDrive/Desktop/DSA1101')
diabetes=read.csv('diabetes_5050.csv')
dim(diabetes)
names(diabetes)
attach(diabetes)
head(diabetes)
table(Diabetes_binary)
barplot(table(Diabetes_binary), xlab="Diabetes_binary", ylab="count")
?barplot
HighBP=as.numeric(HighBP)
HighChol=as.numeric(HighChol)
CholCheck=as.numeric(CholCheck)
Smoker=as.numeric(Smoker)
Stroke=as.numeric(Stroke)
HeartDiseaseorAttack=as.numeric(HeartDiseaseorAttack)
PhysActivity=as.numeric(PhysActivity)
Fruits=as.numeric(Fruits)
Veggies=as.numeric(Veggies)
HvyAlcoholConsump=as.numeric(HvyAlcoholConsump)
AnyHealthcare=as.numeric(AnyHealthcare)
NoDocbcCost=as.numeric(NoDocbcCost)
DiffWalk=as.numeric(DiffWalk)
Sex=as.numeric(Sex)
GenHlth=as.numeric(GenHlth)
Age=as.numeric(Age)
Education=as.numeric(Education)
Income=as.numeric(Income)
linear_model=lm(Diabetes_binary~.,data=diabetes)
predict( linear_model , diabetes)
summary(linear_model)
table(MentHlth)
table()


#split data
#train data: 70692*0.8 ≈ 56554
#test data: 70692-56554=14138

d_train=diabetes[1:56554,]
d_test=diabetes[56555:70692,]
dim(d_train)
dim(d_test)

#Naive Bayes
library(e1071)
library(ROCR)

model <- naiveBayes(Diabetes_binary~.,data=diabetes)
summary(model)
results <- predict(model,diabetes,"class")
summary(results)

summary(BMI)
boxplot(BMI)
plot(BMI,Diabetes_binary)
cor(BMI, Diabetes_binary)
cor(HighBP, Diabetes_binary)
HighBP=as.numeric(HighBP)
cor(Diabetes_binary,Age )
Age=as.numeric(Age)
length(Age)
diabetes
Age
DiffWalk
Age=diabetes$Age

#Investigate which variable has the highest correlation to Diabetes_binary
correlation=numeric(dim(diabetes)[2]-1)
for (i in 2:dim(diabetes)[2]) {
  correlation[i]=cor(diabetes[,i],Diabetes_binary)
}
max(correlation)
names(diabetes)[which(correlation==max(correlation))]
#"GenHlth" has highest correlation with correlation of 0.4076116


for (i in 1:dim(diabetes)[2]) {
  print(summary(diabetes[,i]))
  #print(sprintf("%s : %s.", names(diabetes)[i],summary(diabetes[,i])))
}
summary(diabetes[,1])

boxplot(BMI ~ Diabetes_binary)
summary(BMI[Diabetes_binary==1])
IQR(BMI[Diabetes_binary==1])
range(BMI[Diabetes_binary==1])
summary(BMI[Diabetes_binary==0])
IQR(BMI[Diabetes_binary==0])
range(BMI[Diabetes_binary==0])

table(HighBP,Diabetes_binary)