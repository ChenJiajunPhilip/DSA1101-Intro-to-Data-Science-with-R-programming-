setwd('C:/Users/user/Desktop/DSA1101')
#############  EXAMPLE 1: CLASSIFYING FRUITS

fruit.dat= read.csv("fruit.csv")

#Long: 1 = Yes, 0 = No
#Sweet: 1 = Yes, 0 = No
#Yellow: 1 = Yes, 0 = No
fruit.dat<- data.frame(lapply(fruit.dat, as.factor)) #applies as.factor to everything
summary(fruit.dat)
head(fruit.dat)
attach(fruit.dat)

table(Long)
table(Sweet)
table(Yellow)

#Install package 'e1071' first
#install.packages("e1071")
library(e1071)

model <- naiveBayes(Fruit ~ Long+Yellow+Sweet,fruit.dat)


newdata <- data.frame(Long=1,Sweet=1, Yellow=0)
newdata <- data.frame(lapply(newdata, as.factor))

results <- predict (model,newdata,"raw")
results

results <- predict (model,newdata,"class") # default setting
results



######## EXAMPLE 2: EMPLOYEE & ONSITE EDUCALTIONAL PROGRAM


sample <- read.table("sample1.csv",header=TRUE,sep=",")
head(sample)
dim(sample)
table(sample$Desire)
table(sample$Age)
table(sample$Income)
sample
# Enrolls = RESPONSE with 2 categories
###NOTICE the last row in sample is empty for 'Enrolls', the response variable
###row 15 will be used for prediction later on

######### PART 1: MANUAL FORMING NAIVE BAYES CLASSIFIER ######

traindata <- as.data.frame(sample[1:14,])
testdata <- as.data.frame(sample[15,])
testdata

# get the probability of each categories of the response
tprior <- table(traindata$Enrolls);tprior
tprior <- tprior/sum(tprior); tprior

# Get P(X = xi|Y = yj): row-wise proportion for feature AGE
ageCounts <- table(traindata[,c("Enrolls", "Age")]);ageCounts
ageCounts <- ageCounts/rowSums(ageCounts); ageCounts
## P(Age <= 30 | Y=yes) = 2/(2+3+4) = 2/9

# Get P(X = xi|Y = yj): row-wise proportion for feature INCOME
incomeCounts <- table(traindata[,c("Enrolls", "Income")])
incomeCounts <- incomeCounts/rowSums(incomeCounts);incomeCounts
## P(income=Medium | Y=yes) = 0.44444444

# Get P(X = xi|Y = yj): row-wise proportion for feature JOBSATISFACTION
jsCounts <- table(traindata[,c("Enrolls", "JobSatisfaction")])
jsCounts <- jsCounts/rowSums(jsCounts);jsCounts
## P(job satisfaction = yes | Y=yes) = 6/9

# Get P(X = xi|Y = yj): row-wise proportion for feature DESIRE
desireCounts <- table(traindata[,c("Enrolls", "Desire")])
desireCounts <- desireCounts/rowSums(desireCounts);desireCounts
## P(desire = fair | Y=yes) = 6/9

# point 15 (test point) has:
#    Age Income JobSatisfaction Desire Enrolls
#   <=30 Medium             Yes   Fair

# Proportion that point 15 will be "Yes" for the outcome is proportional to:
prob_yes <-
ageCounts["Yes",testdata[,c("Age")]]*
incomeCounts["Yes",testdata[,c("Income")]]*
jsCounts["Yes",testdata[,c("JobSatisfaction")]]*
desireCounts["Yes",testdata[,c("Desire")]]*
tprior["Yes"]
prob_yes

# Proportion that point 15 will be "No" for the outcome is proportional to:
prob_no <-
ageCounts["No",testdata[,c("Age")]]*
incomeCounts["No",testdata[,c("Income")]]*
jsCounts["No",testdata[,c("JobSatisfaction")]]*
desireCounts["No",testdata[,c("Desire")]]*
tprior["No"]
prob_no

#MAKING DECISION:
prob_yes/prob_no #4.115226. Hence the 15th observation should be classified as YES.



######### PART 2: USE PACKAGE e1071 FORMING NAIVE BAYES CLASSIFIER ######
install.packages('e1071')
library(e1071)

model <- naiveBayes(Enrolls ~ Age+Income+JobSatisfaction+Desire, traindata)#, laplace=0)
?naiveBayes
results <- predict(model,testdata,"raw"); results 
results <- predict(model,testdata,"class"); results
#'raw' returns raw probabilities
#'class' only returns the name of the category with the highest probability
results[2]/results[1] # 4.115226


#check accuracy
results2r <- predict(model,traindata[,1:4],"raw"); results2
results2c  <- predict(model,traindata[,1:4],"class")
data.frame(results2r,results2c,traindata[,5] )
#accuracy: 13/14
#NOTICE HERE the threshold for YES is >0.5 and NO is <0.5
#But wht if you calculate the accuracy/TPR/FPR of the model over many different thresholds?
#THAT IS the purpose of ROC curve


############### BANK-SAMPLE DATA ==> ROC and AUC


banktrain <- read.csv("bank-sample.csv", header=TRUE)
dim(banktrain)
head(banktrain)

# drop a few UNNECESSARY columns for the TRAINING DATA SET
drops <- c("balance", "day", "campaign", "pdays", "previous", "month")
banktrain <- banktrain [,!(names(banktrain) %in% drops )]

# TESTING DATA SET
banktest <- read.csv("bank-sample-test.csv")
head(banktest)
banktest <- banktest[,!( names ( banktest ) %in% drops )]

library(e1071)

# build the naive Bayes classifier
nb_model <- naiveBayes( subscribed ~., data = banktrain)

# perform on the test set BUT we need to remove the response column first

head(banktest);
ncol(banktest) # number of columns = 11. Response = 11th column.

nb_prediction_r <- predict(nb_model, newdata = banktest[,-ncol(banktest)], type ='raw')
##-ncol(banktest) calculates which column it is (11), and the - removes it
##alternativey, can just write as:
##nb_prediction <- predict(nb_model, newdata = banktest[,-11], type ='raw')

# this is the predicted responses for the test set, there are 100 rows in the test set
nb_prediction_r


nb_prediction_c <- predict(nb_model, newdata = banktest[,-ncol(banktest)], type ='class')

data.frame(nb_prediction_r, nb_prediction_c, banktest[,ncol(banktest)])



# PLOT ROC CURVE FOR THE NAIVE BAYES CLASSIFIER ABOVE:
install.packages("ROCR") 
# https://cran.r-project.org/web/packages/ROCR/ROCR.pdf

library(ROCR)
score <- nb_prediction_r[, c("yes")] 
# score is the conditional prob from Naive Bayes classifier for each test point

actual_class <- banktest$subscribed == 'yes' # actual response is 0 or 1

pred <- prediction(score , actual_class) 
# this is to "format" the input so that we can use the function in ROCR to get TPR and FPR
###NOTE: prediction() is not the same as predict()
###predict() is standard R code
###prediction() is code specific to ROCR library

perf <- performance(pred , "tpr", "fpr")

plot (perf, lwd =2) # lwd is to specify how thick the curve is
abline (a=0, b=1, col ="blue", lty =3) #lty is line type (dotted, solid etc.)
?abline

# COMPUTE AUC FOR NAIVE BAYES CLASSIFIER:
auc <- performance(pred , "auc")@y.values[[1]] #double square brackets to extract value from list
#auc <- unlist(slot (auc , "y.values"))
auc
# auc is used to compare between Naive Bayes methd with other 
# methods such as linear model, logistic model, DT, etc. 
# the one with larger auc value is better.


# VISUALIZE ON HOW THE THRESHOLD CHANGES WILL CHANGE TPR AND FPR:

threshold <- round (as.numeric(unlist(perf@alpha.values)) ,4)
fpr <- round(as.numeric(unlist(perf@x.values)) ,4)
tpr <- round(as.numeric(unlist(perf@y.values)) ,4)

# adjust margins and plot TPR and FPR
par(mar = c(5 ,5 ,2 ,5))
?par
par()
# mar = a numerical vector of the form c(bottom, left, top, right) = c(5,4,4,2)
# http://127.0.0.1:14187/library/graphics/html/par.html

plot(threshold ,tpr , xlab ="Threshold", xlim =c(0 ,1) ,
     ylab = "True positive rate ", type ="l", col = "blue")
par( new ="True")
plot(threshold ,fpr , xlab ="", ylab ="", axes =F, xlim =c(0 ,1) , type ="l", col = "red" )
axis(side =4) # to create an axis at the 4th side
mtext(side =4, line =3, "False positive rate")
text(0.4 ,0.05 , "FPR")
text(0.6 ,0.35 , "TPR")

cbind(threshold, fpr, tpr)
#optimal threshold is around 0.1031 [row 20], where TPR is maximized while FPR is minimized

