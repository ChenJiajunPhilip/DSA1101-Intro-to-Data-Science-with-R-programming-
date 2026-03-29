setwd("C:/Users/chenj/OneDrive/Desktop/DSA1101")
data3<-read.csv("ex_1_comma.txt",sep=',', header=FALSE)
data3
#V1:Subject ID V2: Gender V3: score of CA1 V4: score of CA2 V5: grade
names(data3)
names(data3)=c('Subject','Gender','CA1','CA2','HW')
data3
attach(data3)
CA1
data3[4,4]
data3[2,]
data3[,5]
data3[Gender=='M',4]
data3[Gender=='M'&CA2>85,]
CA2
range(CA2)
cor(CA1,CA2)
which(data3$HW=='A')
s=0
for (i in 1:10){s=s+i}
s

#Find average
x=c(2,4,3,8,10);x
S=0
l=length(x)
for (i in 1:l){S=S+x[i]};S
S/l

x=c(1:100)
s=0
for (i in 1:length(x)){if (x[i]%%2==0){s=s+i} else {s=s}};s

M=numeric(10)


Gender=c(1,0,0,1,1,0)
G=ifelse(Gender==0,"Male","Female");G

x=matrix(1:4,2,2)
x
OR = function(x){
  if(any(x==0)){x=x+0.5}
  odds.ratio<-x[1,1]*x[2,2]/(x[2,1]*x[1,2])
  
  return(odds.ratio)
}

OR(x)
