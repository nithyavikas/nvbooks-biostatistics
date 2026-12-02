install.packages(c("car","lmtest","sandwich","glmnet","pls"))

d<-read.csv("D:/nanditha/Day/0_MU_BMDS/classwork/sem1/biostatistics/labwork/biomedical_lab.csv")
str(d)
colSums(is.na(d))
stopifnot(nrow(d)==160)
pairs(d,pch=19,col="blue")
plot(sbp~age, data =d, pch=19, xlab="Age(years)",ylab="SBP(mmHg)")
cor(d$age,d$sbp)
cor.test(d$age,d$sbp,method="pearson")
x<-1:20
y<-x^3
plot(x,y,pch=19)
cor(x,y,method="pearson")
cor.test(x,y,method="spearman",exact=FALSE)

x<-1:5
y<-c(2,4,3,4,2)
cor(x,y)
cor(c(x,20),c(y,20))
plot(c(x,20),c(y,20))
with(iris, cor(Petal.Length, Petal.Width))
sapply(split(iris, iris$Species), function(z) cor(z$Petal.Length,z$Petal.Width))
plot(Petal.Width~Petal.Length, data=iris, col=as.integer((Species),pch=19))



v<-c("age","bmi","waist","exercise","sbp")
cc <- d[complete.cases(d[v]),v]
round(cor(cc),2)
p<-sapply(v[1:4], function(x) cor.test(cc[[x]], cc$sbp)$p.value)
p.adjust(p,method="holm")


#Linear regression
m1<- lm(sbp~age,data=d)
summary(m1)
confint(m1)
plot(sbp~age,data=d,pch=19)
abline(m1,col="red",lwd=2)


new<-data.frame(age=c(30,50,70))
predict(m1,newdata=new,interval = "confidence")
predict(m1,newdata=new,interval = "prediction")


op<-par(mfrow=c(2,2))
plot(m1)
par(op)
#each panel asks a different question


set.seed(12)
q<-data.frame(dose=seq(-3,3,length.out=80))
q$response<-5+2*q$dose^2+rnorm(80)
q1<-lm(response~dose,data=q)
q2<-lm(response~dose+I(dose^2),data=q)
anova(q1,q2)
plot(q2,which=1)

#Fitting an adjusted biomedical model
#
m2<-lm(sbp~age+bmi+exercise,data=d)
summary(m2)
confint(m2)
predict(m2,data.frame(age=50, bmi=27, exercise=3), interval="prediction")



#prediction needs evaluation on unseen data
set.seed(42)
idx<-sample(seq_len(nrow(d)),floor(0.75*nrow(d)))
train<-d[idx,];test<-d[-idx,]
mt<-lm(sbp~age+bmi+exercise,data=train)
pred<- predict(mt,newdata=test)
rmse<-function(y,p) sqrt(mean((y-p)^2))
c(RMSE=rmse(test$sbp,pred), MAE=mean(abs(test$sbp-pred)))
