#Q1a
('C:/Users/chenj/OneDrive/Desktop/DSA1101')
crab=read.csv('crab.csv')
names(crab)
attach(crab)
plot(width,weight)
plot(width,weight, type='n')
points(width[spine=='1'],weight[spine=='1'],pch=2, col='blue')
points(width[spine=='2'],weight[spine=='2'],pch=20, col='red')
points(width[spine=='3'],weight[spine=='3'],pch=15, col='yellow')
legend(21,5,legend=c('both good','one worn','broken'), col=c('red','blue','yellow'), pch=c(20,2,15))

#Q1b
crab.model=lm(weight~width+spine, data = crab)
summary(crab.model)
#Q1c
#model has p value of p-value: < 2.2e-16, thus model is significant
#Q1d
summary(crab.model)$r.squared #0.7900003
?summary.lm
summary(crab.model)$adj.r.squared #0.7875297
#Q1e
#weight=-3.789095+ 0.240666width -0.041420spine
spine=as.factor(spine)
spine
table(spine)
str(crab.model)
crab$spine=as.numeric(crab$spine)
df=data.frame(width=27,spine="3")
df
predict(crab.model,df)

#2
q=c(0,2,0,0,-1,1)
w=c(3,0,1,1,0,1)
e=c(0,0,3,2,1,1)
df_q2=data.frame(q,w,e)
colnames(df_q2)=c('X1','X2','X3')
df_q2
rownames(df_q2)=c(1,2,3,4,5,6)
vector_try=c()
for (i in 1:6)
{vector_try=c(vector_try,sqrt((df_q2[i,1])^2+(df_q2[i,2])^2+(df_q2[i,3])^2))}
vector_try
dfz=data.frame(df_q2,vector_try)

