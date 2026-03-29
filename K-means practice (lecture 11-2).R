setwd('C:/Users/user/Desktop/DSA1101')
HDB=read.csv('HDBresale_cluster.csv')
head(HDB)
set.seed(1)
kout=kmeans(HDB[ , c("floor_area_sqm","amenities")], centers=4)
plot(HDB$floor_area_sqm, HDB$amenities, col=kout$cluster)
kout$centers #a matrix of coordinates of centroids (cluster centers)
kout$size #the no. of points in each cluster
kout$cluster
kout$withinss
?kmeans
kout$tot.withinss

wss = numeric(10)
K=10
for (k in 1:K) {
  wss[k] = sum(kmeans(HDB[ , c("floor_area_sqm","amenities")], centers=k)$withinss)
}

plot(1:K,wss,col='red', type='b', xlab='Number of clusters', ylab='Within sum of squares')

grades=read.csv('grades_km_input.csv')
head(grades)
t=table(grades)

install.packages(c("rgl", "car"))
library(rgl)
library(car)
plot(grades[,2:4])
kout1=kmeans(grades[ , c("English","Math", "Science")], centers=3)
scatter3d(grades$English, grades$Math, grades$Science)
scatter3d(grades$English, grades$Math, grades$Science, col=kout1$cluster)
kout$centers #a matrix of coordinates of centroids (cluster centers)
kout$size #the no. of points in each cluster
kout$cluster
kout$withinss
?kmeans
kout$tot.withinss

wss1 = numeric(10)
K=10
for (k in 1:K) {
  wss1[k] = sum(kmeans(grades[ , c("English","Math", "Science")], centers=k)$withinss)
}

plot(1:K,wss1,col='green', type='b', xlab='Number of clusters', ylab='Within sum of squares')
