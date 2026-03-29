getwd()

fev=read.csv('FEV.csv');head(fev,10)
tail(fev,10)
names(fev)
attach(fev)
hist(FEV) 
#sample is unimodal, right skewed distribution
boxplot(FEV, ylab='FEV', main='Boxplot of FEV')
outliers=boxplot(FEV, ylab='FEV', main='Boxplot of FEV')$out
outliers
index=which(FEV %in% c(outliers));index

#info of all the outliers
fev[c(index),]

qqnorm(FEV, pch=20)
qqline(FEV, col = "red")
#not normally distributed


female=FEV[which(Sex==0)]
male=FEV[which(Sex==1)]
opar<-par(mfrow=c(1,2))
#par is a function to create layout of a plot
#mfrow for no. of figures
hist(female, col=2, freq=FALSE, main='histogram of female')
hist(male, col=3, freq=FALSE, main='histogram of male')

par(opar)

median(female)
IQR(female)
summary(female)
var(female)

median(male)
IQR(male)
summary(male)
var(male)

plot(height, FEV)

plot(height, FEV, type='n')
points(female ~ height[which(Sex==0)], col = 'red', pch = 20)
points(male ~ height[which(Sex==1)], col = 'blue', pch = 2)
legend(1.2,5, legend=c("Female", "Male"), col = c("red", 'blue'), pch = c(20,2))

cor(height, FEV)

#Qn 2
Fibo=numeric(45);Fibo
Fibo[1:2]=1
for(i in 3:45){Fibo[i]=Fibo[i-1]+Fibo[i-2]}
Fibo[40]
#the 40th term is 102334155

#Find smallest n where Fn is more than 5 mil
n = sum(Fibo<=5000000)+1;n

Fibo[n]
