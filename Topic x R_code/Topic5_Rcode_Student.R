setwd('C:/Users/chenj/OneDrive/Desktop/DSA1101')

bankdata = read.csv("bank-sample.csv", header=TRUE)
head(bankdata)
head(bankdata[,2:8])
head(bankdata[,c(9,16,17)])

#### Some SUMMARIES ###
table(bankdata$job)
table(bankdata$marital)

table(bankdata$education)

table(bankdata$default)


table(bankdata$housing)

table(bankdata$loan)

table(bankdata$contact)

table(bankdata$poutcome)


#######  DECISION TREE

install.packages("rpart")
install.packages("rpart.plot")
library("rpart")
library("rpart.plot")
fit <- rpart(subscribed ~job + marital + education + default + 
housing + loan + contact + poutcome, #poutcome is the most important input variable
method="class", #subscribed -> yes or no (categorical, class label) 
#in DSA1101, 'class' is the only method used
data=bankdata, #specify name of dataframe
###control=rpart.control(minsplit=1), #optional argument. (minsplit= ) OR (maxdepth= )
#control is used to Specify how big is the tree (how many branches)
#minsplit 1 or 2 is good for small dataset (ie up to 50 data points)
#if sample size is eg. 2000, minsplit=10
#default minsplit=20
control=rpart.control(maxdepth=4), #OR
###control=rpart.control(cp=) #control parameter
parms=list(split='information') #for using information gain, 
#or use split = gini index
#information gain = entropy y - entropy y given X
)
#NOTE if using minsplit, use minsplit ALL THE WAY
#if using maxdepth, use maxdepth ALL THE WAY


# there is another argument in rpart.control, that is cp.
#smaller values of cp correspond to decision trees of larger sizes, 
#and hence more complex decision surfaces.


#method = "anova", "poisson", "class" or "exp"
# If response is a survival object, then method = "exp" is assumed, 
# if response has 2 columns then method = "poisson" is assumed, 
# if response is a factor then method = "class" is assumed, 
# otherwise method = "anova" is assumed
# minslpit = 1: a stem is created when data have at least one observation in that stem
# split = 'information' or 'gini'



# To plot the fitted tree:
rpart.plot(fit, type=4, extra=2)# can try with extra = 4 to see the difference (changes fraction to proportion)
rpart.plot(fit, type=4, extra=2, varlen=0, faclen=0, clip.right.labs=FALSE)

#varlen = length of variable's name,varlen = 0 means full name
#faclen = length of category's name, faclen = 0 means full name
#clip.right.labs: TRUE means: don't print the name of variable for the right stem
# You can try with varlen = 4 to see the difference compared to varlen = 0.




length(bankdata$poutcome)
table(bankdata$poutcome)

#### ENTROPY PLOT ####
#entropy plot of Y=1 (ie. subscribed = 'yes')
#also known as base entropy (entropy of Y without taking in any variables X)
p=seq(0,1,0.01)
p
D=-(p*log2(p)+(1-p)*log2(1-p))
plot(p,D,ylab="D", xlab="P(Y=1)", type="l")
#entropy is maximum (entropy=1) when p=0.5
#represents the maximum uncertainty, as it's 50/50 chance Y=0 or Y=1
#objective of choosing how to split X into 2 catgeories is to minimise entropy

#probability
#P(Y=yes)
#conditional probability:
#P(Y=yes|X=x1)  #probability of Y=yes given X=x1
#eg. P(Y=yes|poutcome=x1)



### Calculating conditional entropy when 'poutcome' is splitted 
# as x1 = failure, other, unknown and x2 = success

x1=which(bankdata$poutcome!="success") # index of the rows where poutcome = x1
length(x1) # 1942 rows that the value of poutcome = x1.

x2=which(bankdata$poutcome=="success") # index of the rows where poutcome = x2
length(x2) # 58 rows that the value of poutcome = x2 = success

table(bankdata$subscribed[x1]) 
# counting how many "yes" and how many "no" for Subscribed among those with poutcome = x1
# among 1942 customers with poutcome = x1, 179 subscribed (179 yes), and 1763 no.

table(bankdata$subscribed[x2]) 
# counting how many "yes" and how many "no" for Subscribed among those with poutcome = x2
# among 58 customers with poutcome = x2, 32 subscribed (32 yes), and 26 no.




### Calculating conditional entropy when 'poutcome' is splitted 
# as x1 = success, other, unknown and x2 = failure
x1=which(bankdata$poutcome!="failure")
x2=which(bankdata$poutcome=="failure")
table(bankdata$subscribed[x1])
table(bankdata$subscribed[x2])


############  PLAYING GOLF EXAMPLE

library("rpart") # load libraries
library("rpart.plot")

play_decision <- read.table("DTdata.csv",header=TRUE,sep=",")
head(play_decision)

fit <- rpart(Play ~ Outlook + Temperature + Humidity + Wind,
method="class",
data=play_decision,
control=rpart.control(maxdepth=2),
parms=list(split='information'))

rpart.plot(fit, type=4, extra=2)
#minsplit is no of observations


newdata <- data.frame(Outlook="rainy", Temperature="mild",
Humidity="high", Wind=FALSE)
newdata

predict(fit,newdata=newdata,type="prob")

predict(fit,newdata=newdata,type="class")


######


