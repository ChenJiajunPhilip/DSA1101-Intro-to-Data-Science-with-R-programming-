setwd('C:/Users/chenj/OneDrive/Desktop/DSA1101')
getwd()
vector1=c(5,1,9,6,6,2,6)
vector1
#Topic 2:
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