#Scatter Plot
a<-mtcars
plot(a$mpg, a$disp) # here mpg will be on X-axis and disp will be on Y-axis


#Histogram
hist(a$mpg) # plots histogram for variable data mpg.

#Boxplot

as.factor(a$cyl) # to make that variable as factor..make sure it is a categorical data rathe than continuous data
b<-table(a$cyl)
barplot(b)
boxplot(a$mpg)
a$cyl


a<-mtcars
plot(a$disp~a$mpg)

boxplot(a$disp~a$cyl)
plot(a$mpg,a$disp)

c<-lm(a$disp~a$mpg)
summary(c)
abline(c)


#--------------------------lab3

