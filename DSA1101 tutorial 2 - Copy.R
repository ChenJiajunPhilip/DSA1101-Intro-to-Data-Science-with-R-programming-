setwd('C:/Users/chenj/OneDrive/Desktop/DSA1101')
FEVcsv=read.csv('FEV.csv')
names(FEVcsv)
attach(FEVcsv)
#1a) FEV
#1b) 
hist(FEV, col=10, freq=FALSE)
lines(density(FEV), col = "blue")
hist(FEV, col=10, breaks = 20)
hist(FEV, col = 10, freq= FALSE)

?hist
#right-tail distribution, not normal distribution

#1c
summary(boxplot(FEV))
boxplot(FEV)$out
#there are 9 outliers
#comment on the outliers: idk?

#1d
qqnorm(FEV, main = 'QQ Plot', pch = 20)
qqline(FEV, col = 'red')
#right-tail distribution, not normal distribution

#1e
length(FEV)
length(FEVcsv)
maleFEV = FEV[Sex==1]
femaleFEV = FEV[Sex==0]
length(maleFEV)
length(femaleFEV)
maleFEV

#1f
plot(height,FEV)

#1g
cor(height,FEV)
cor(FEV,height)
#FEV and height have high positive linear correlation

matrix(nrow = 3, ncol = 3)
vector=c(1,2,3)
vector

#Q2
Fibo = numeric(45);Fibo
Fibo[1:2]=1
Fibo
for (i in 3:45) {Fibo[i] = Fibo[i-1]+Fibo[i-2]}
Fibo[40]

for (i in 1:45){
  if (Fibo[i]<5000000){print(Fibo[i])}
  i = i+1}
length(Fibo)

min(which(Fibo>5000000))
