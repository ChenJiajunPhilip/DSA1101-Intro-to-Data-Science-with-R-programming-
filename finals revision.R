setwd('C:/Users/user/Desktop/DSA1101')
data=read.csv('data-midterm.csv')
head(data)
##data preparation
#Q1
data=data[,-c(1,2,3)]
set.seed(1101)

#Q2
head(data)
table(data[,1])
#number of developed countries = 14

#Q3
data[,1] = ifelse(data[,1] == "Developed", 1, 0)
table(data[,1])

##Part I
#Q4
M1=lm(Status~., data=data)
summary(M1)
#R-squared = 0.300

#Q5
length(which(M1$fitted<0))
#24

#Q6
library(ROCR)
prob=predict(M1, data=data, type='response')
summary(M1)
#Step 1: extract all the ‘yes’ from the response variable in the prediction and actual data respectively
##(this is from earlier) results_dataframe <- predict(model,<name_of_test_dataframe>,"raw")
##only ‘raw’ can be used, ‘class’ cannot
##or only ‘prob’ if using decision tree
score <- <results_dataframe>[, c("yes")] 
actual_class <- banktest$subscribed == 'yes'

#Step 2: Plot ROC curve
pred <- prediction(score , actual_class) 
# this is to "format" the input so that we can use the function in ROCR to get TPR and FPR
###NOTE: prediction() is not the same as predict()
###predict() is standard R code
###prediction() is code specific to ROCR library
perf <- performance(pred , "tpr", "fpr")

plot (perf, lwd =2) # lwd is to specify how thick the curve is
abline (a=0, b=1, col ="blue", lty =3) #lty is line type (dotted, solid etc.)

#Step 3: Extract the best threshold value from ROC curve
threshold <- round (as.numeric(unlist(perf@alpha.values)) ,4) #in R, alpha.values means threshold
fpr <- round(as.numeric(unlist(perf@x.values)) ,4)
tpr <- round(as.numeric(unlist(perf@y.values)) ,4)

# adjust margins and plot TPR and FPR
par(mar = c(5 ,5 ,2 ,5))
# mar = a numerical vector of the form c(bottom, left, top, right) = c(5,4,4,2)


plot(threshold ,tpr , xlab ="Threshold", xlim =c(0 ,1) ,
     ylab = "True positive rate ", type ="l", col = "blue")
par( new ="True")
plot(threshold ,fpr , xlab ="", ylab ="", axes =F, xlim =c(0 ,1) , type ="l", col = "red" )
axis(side =4) # to create an axis at the 4th side
mtext(side =4, line =3, "False positive rate")
text(0.4 ,0.05 , "FPR")
text(0.6 ,0.35 , "TPR")

cbind(threshold, fpr, tpr)
