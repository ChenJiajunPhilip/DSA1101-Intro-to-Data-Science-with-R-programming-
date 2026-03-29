pwd()
getwd()
sales=read.csv('yearly_sales.csv')
head(sales)
total=sales$sales_total;total
n=length(total);n
summary(total)
range(total)
var(total)
sd(total)
IQR(total)

hist(total,freq=FALSE,main=paste('Histogram of Total Sales'),
     xlab='total', ylab='frequency', col='blue', ylim=c(0,0.0045))
lines(density(total), col='red')

boxplot(total, xlab='Total Sales', col='blue')

qqnorm(total, main='QQ plot', pch=20)
qqline(total, col='red')

order=sales$num_of_orders
cor(total,order)
plot(order,total,pch=20)
attach(sales)
boxplot(total ~ gender)

count=table(gender)
count
barplot(count)
pie(count)
#Female is the modal category

order.size=ifelse(order<=5,'small','large')
table(order.size)
#contingency table
table=table(gender,order.size);table
prop.table(table)
prop.table(table,'gender')
prop.table(table,'order.size')