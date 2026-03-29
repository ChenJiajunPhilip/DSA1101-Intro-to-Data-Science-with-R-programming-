setwd("C:/Users/chenj/OneDrive/Desktop/DSA1101")
data3<-read.csv("ex_1_comma.txt",sep=',', header=FALSE)
data3
#V1:Subject ID V2: Gender V3: score of CA1 V4: score of CA2 V5: grade
names(data3)
names(data3)=c('Subject','Gender','CA1','CA2','HW')
data3
attach(data3)
CA1
