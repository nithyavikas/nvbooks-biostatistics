#Hypothesis Test One Sample t-test
CO2$conc
t.test(CO2$conc, mu=550,conf.level = 0.99)
t.test(CO2$conc, mu=550,alternative = c("less"),conf.level = 0.99)
t.test(CO2$conc, mu=550,alternative = c("greater"),conf.level = 0.99)


#Hypothesis Test Two Sample t-test
plot(uptake ~Treatment, data=CO2)
t.test(uptake ~Treatment, data=CO2)
t.test(uptake ~Treatment, data=CO2,var.equal=TRUE)

a=CO2
t.test(a$uptake[a$Treatment=="chilled"],a$uptake[a$Treatment=="nonchilled"], var.equal = TRUE)

#Paired T test

t.test(a$uptake ~ a$Treatment, paired = TRUE, data = CO2)
t.test(uptake ~Type, paired =TRUE,data=CO2)

##above 2 not working check again 2 lines
set.seed(125)
group<-c(rnorm(100,mean=24,sd=3))
group2=c(rnorm(100,mean=43,sd=2.4))

t.test(group,group2)
#############################################one sample t-test
data("mtcars")
t_test_results<-t.test(mtcars$mpg,mu = 20)
t_test_results
head(t_test_results)
#Assignment display Carb-> 4, 1
data(iris)
head(iris)
#Extract sepal length of two species
sepal_length_setosa<-iris$Sepal.Length[iris$Species=='setosa']
sepal_length_versicolor<-iris$Sepal.Length[iris$Species=='versicolor']
t_test_results <- t.test(sepal_length_setosa,sepal_length_versicolor)
t_test_results
#plot(t_test_results)


#Paired t-test

data("airquality")
#Assuming ozone before and after treatment
before<-  airquality$Ozone[1:50] #Example subset for 'before' treatment
after<-  airquality$Ozone[51:100] #Example subset for 'after' treatment

#Perform a paired t- test
t_test_results<-t.test(before,after,paired = TRUE)
t_test_results


data("ChickWeight")
#Assuming ozone before and after treatment
diet1_weights <- subset(ChickWeight, Diet == 1)$weight
diet2_weights <- subset(ChickWeight, Diet == 2)$weight

#Perform a paired t- test
t_test_results<-t.test(diet1_weights,  diet2_weights)
t_test_results


#########################################################
#Z test
library(bsda)

