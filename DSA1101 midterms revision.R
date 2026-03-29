setwd('C:/Users/chenj/OneDrive/Desktop/DSA1101')
getwd()
vector1=c(5,1,9,6,6,2,6)
vector1

x <- c(5:16) 
length(x) #length is 12

# defining row names and column names
rown <- c("row_1", "row_2", "row_3")
coln <- c("col_1", "col_2", "col_3", "col_4")

# creating matrix
m <- matrix(x, nrow = 3, byrow = TRUE,
            dimnames = list(rown, coln))
matrix1=matrix(x,nrow=6,byrow=TRUE)
matrix1
?matrix

m
class(m)
class(x)

v1=c(1,2,3)
v2=c(4,5,6)
mat=c(v1,v2)
mat
#create matrix with column bind (cbind) of vectors
mat2=cbind(v1,v2)
mat2
#create matrix with row bind (rbind) of vectors
mat3=rbind(v1,v2)
mat3
##############################################################
##############################################################
#Topic 2:
##############################################################
#Single Variable Exploration:
#Single quantitative variable:
sales = read.csv("yearly_sales.csv")
head(sales)
total=sales$sales_total
head(total)
#Numerical summaries:
#Summary of centre
length(total)
summary(total)
mode = function(x) {
  
  # calculate mode of marks  
  return(names(sort(-table(x)))[1])
}
mode(total) 
#Summary of the variability
range(total)
var(total)
sd(total)
IQR(total)
#-----------------------------------------------
#Graphical summaries:
#histogram
hist(total, freq=TRUE) #OR density=FALSE
#histogram with density line
hist(total, freq=FALSE) #OR density=TRUE
#histogram (full)
hist(total, freq=TRUE, main=paste('Histogram of total sales'),
     xlab='total',ylab='Frequency', col = 'blue')
#histogram with density line (full)
hist(total, freq=FALSE, main=paste('Histogram of total sales'),
     xlab='total',ylab='Probability', col = 'blue', ylim = c(0, 0.0045))
lines(density(total), col='red')
#boxplot
boxplot(total, xlab="Total Sales", col='blue')
#QQ plot (Quantile-Quantile plot)
qqnorm(total, main = 'QQ Plot', pch = 20)
qqline(total, col = 'red')
#------------------------------------------------------------
#------------------------------------------------------------
#single categorical variable
attach(sales)
table(gender)
prop.table(table(gender))
prop.table(table(gender))*100 #percentage
barplot(table(gender))
barplot(prop.table(table(gender)))
pie(table(gender))
######################################################
#Association between two variables:
#-----------------------------------------------------
#Quantitative vs quantitative:
#correlation value (R):
order=sales$num_of_orders
cor(total, order)
#scatterplot
plot(order,total, pch=20, col= 'darkblue')
#-----------------------------------------------------
#Quantitative vs categorical
#2 boxplots side by side
attach(sales)
boxplot(total ~ gender)
#-----------------------------------------------------
order.size = ifelse(order<=5, 'small', 'large')
table(order.size)
#categorical vs categorical:
#contingency table (of raw frequencies)
ctable=table(gender, order.size);ctable
#contingency table (of joint proportion)
prop.table(ctable)
#contingency table (proportion by row)
prop.table(ctable,'gender')
#contingency table (proportion by column)
prop.table(ctable,'order.size')
#------------------------------------------------------
#Odds ratio
g_ctable=prop.table(ctable,'gender');g_ctable
g_ctable[1]
#for female groups, odds of a large order
g_ctable[1]/(1-g_ctable[1])
###########################################################
#Association between THREE variables
#(2 quantitative + 1 categorical)
#Plot empty scatterplot without points
plot(order,total, type='n')
#add in points
points(order[gender=='M'],total[gender=='M'],pch=2, col='blue')
points(order[gender=='F'],total[gender=='F'],pch=20, col='red')
#add in legend
legend(1,7500,legend=c('Female','Male'), col=c('red','blue'), pch=c(20,2))
###########################################################
###########################################################
#Topic 3: 
#linear model
x=c(-1,3,5)
y=c(-1,3.5,3)
lm(y~x) #linear model where y depends (~) on x
#use linear model to predict ŷ given a value of x
df=data.frame(x=2);new
predict(lm(y~x), newdata=df) 
#predict set of values of ŷ given a set of values of x
M=lm(y~x)
df2=data.frame(x=c(1,2,3,4,5))
predict(M,df2)

resale = read.csv('hdbresale_reg.csv')
head(resale)
price = resale$resale_price
area = resale$floor_area_sqm

lm(price~area) 
lm(price~area)$coef #calls coefficients, and gives more precise value

#thus price (ŷ) = 115145.730 + 3117.212*area(x)

#Use summary to find RSE
summary(M)
M$coef
M$residuals
#another formula for RSE (more precise value)
sqrt(deviance(M)/df.residual(M))

#Derive R^2 directly
RSS= sum((y-M$fitted)^2);RSS
TSS= var(y)*(length(y)-1);TSS
R_squared= 1-RSS/TSS
R_squared
#or simply call the value of R^2
summary(M)
summary(M)$r.squared

#rnorm(n,mean=0,sd=1)
#eg. generate IQ of 100 people
set.seed(250)
rnorm(100,100,15)


#eg.
set.seed(250)
x1=rnorm(100)
x2=rnorm(100)
cbind(x1,x2)

y=1+2*x1-5*x2+rnorm(100)
cbind(y,x1,x2)

M1=lm(y~x1+x2)
summary(M1)
summary(M)

resale = read.csv('hdbresale_reg.csv')
attach(resale)
head(resale)
area=resale$floor_area_sqm
area
years_left = 2023 - resale$lease_commence_date
years_left
cbind(resale_price,area,years_left)
M3 = lm(resale_price~area+years_left)
summary(M3)
M4 = lm(resale_price~area)
summary(M4)
##############################################################
##############################################################
#Topic 4
read.csv('Smarket.csv')
install.packages("class")
library(class)

train.x=train.data[,c('Lag1','Lag2','Lag3','Lag4','Lag5')]
test.x=test.data[,c('Lag1','Lag2','Lag3','Lag4','Lag5')]

train.y=train.data[,c('Direction')]
test.y=test.data[,c('Direction')]

set.seed(1)
knn.pred=knn(train.x,test.x,train.y,k=1)