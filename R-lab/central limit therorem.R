#Demonstration of central limit therorem

set.seed(123)
#Generate a Possion population

lambda <-4
population_size<-100000
population <- rpois(n=population_size, lambda = lambda)

#Take samples from the population
num_samples<-10000
num_samples1<-100
sample_size<-50
sample_means<-replicate(num_samples, mean(sample(population,sample_size)))
sample_means1<-replicate(num_samples1, mean(sample(population,sample_size)))
#Display 3 plots in one row
par(mfrow = c(1,3))
# Plot1 : Poisson population
hist(population, breaks = seq( min(population)-0.5, max(population)+0.5, by= 1), main="Possion Population (lambda=4)", xlab="Values", ylab="Probability", col="lightblue", probability=TRUE)

#Theoretical Poisson Probabilities
x_values=min(population):max(population)
points(x_values,dpois(x_values,lambda=lambda), type="h", col="red", lwd=2)

# Plot2 : Distribution of 10,000 sample means
hist(sample_means, breaks=30, probability=TRUE, main="10,000 Sample Means", xlab="Sample Mean" , col="lightgreen")
curve(dnorm(x, mean=lambda, sd=sqrt(lambda/sample_size)), add=TRUE, col="red" , lwd=2)

# Plot2 : Distribution of 100 sample means
hist(sample_means1, breaks=15, probability=TRUE, main="100 Sample Means", xlab="Sample Mean" , col="lightyellow")
curve(dnorm(x, mean=lambda, sd=sqrt(lambda/sample_size)), add=TRUE, col="red" , lwd=2)

ks_test=ks.test(sample_means,sample_means1)
print(ks_test)

