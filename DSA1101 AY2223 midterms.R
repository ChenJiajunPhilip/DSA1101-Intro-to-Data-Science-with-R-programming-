setwd("C:/Users/chenj/OneDrive/desktop/DSA1101")
crab=read.table('data1.txt', header=TRUE)
attach(crab)
names(crab)
hist(satell, freq=FALSE, col = 'blue', ylim = c(0, 0.20))
lines(density(satell), col='red')
#Q1a
#The number of satellites follows a extreme right-tailed distribution, and is unimodal.
mode = function(satell) {
  return(names(sort(-table(satell)))[1])
}
mode(satell) 
#Has a mode of 0 satellites.

#Q1b
out = boxplot(satell)$out
out
#Yes, there are outliers.
satell

