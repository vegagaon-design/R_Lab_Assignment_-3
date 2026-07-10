##################### CE 372 LAB 4: Creating distributions, parametric tests ##################
### Marisol Vega-Gaona
### 181474617

## Remove variables from Environment ##
rm(list=ls())   

## Clear console (ctrl+L)##
cat("\f") 

###### Close all open devices (plots) #######
if(!is.null(dev.list())) dev.off()

## get the current working directly ##
getwd()  

## to set a directory to current working directly ##
setwd("C:/Users/vegagaon/Downloads/R_Lab_3")

series1=seq(0,1,0.02)       ## create sequence of numbers
series1
plot(series1)

series2=linspace(-10,10,20)  ## Create a sequence of numbers in linear scale

install.packages("pracma") 

library("pracma")

series2=linspace(-10,10,20)   ## Create a sequence of numbers in linear scale
series2
plot(series2)

series3=logspace(1,100,10)    ## Create a sequence of numbers in log-linearly spaced
series3
plot(series3,log="xy")

series4=logseq(1,100,10)     ## Create a sequence of numbers in log-linearly spaced
series4
plot(series4)

random_no=sample(1:10,5,replace=T)  ## random number with/without replacement
random_no
plot(random_no)

random_b=rbinom(5,size=5,prob=0.5) ## random binomial distribution
random_b
plot(random_b)
hist(random_b)

dbinom(1,size=3,prob=0.5)      ## Probability of number of success

################ Question 1: Binomial Earthquake Survival Probabilities####################

# Given:
# n = 15 bridges
# p = 0.4 probability of survival
n <- 15
p <- 0.4

############################################################
# 1(a) Probability AT LEAST 10 bridges survive
############################################################
prob_1a <- sum(dbinom(10:15, size = n, prob = p))
prob_1a

############################################################
# 1(b) Probability BETWEEN 3 AND 8 bridges survive
############################################################
prob_1b <- sum(dbinom(3:8, size = n, prob = p))
prob_1b

############################################################
# 1(c) Probability EXACTLY 5 bridges survive
############################################################
prob_1c <- dbinom(5, size = n, prob = p)
prob_1c

############## End of Question 1 #################

random_p=rpois(5,lambda=2)   ## random poisson's distribution
random_p
plot(random_p)
hist(random_p)

dpois(1,lambda=0.1)          ## Probability of number of success
plot(dpois(0:100,lambda=2))

############################################################
# Question 2: Poisson Tanker Arrival Capacity Problem
# (Insert after your Poisson distribution section)
############################################################

# Given:
# Average number of tankers arriving per day = lambda = 10
# Port capacity = 15 tankers per day
# We want: Probability that MORE THAN 15 arrive (i.e., tankers turned away)

lambda <- 10   # mean arrivals per day

############################################################
# 2) Probability tankers must be turned away
#    = P(X > 15) for X ~ Poisson(lambda = 10)
############################################################

# Compute probability:
prob_2 <- sum(dpois(16:100, lambda = lambda))  
# (We sum from 16 to a large number because Poisson is unbounded)

prob_2

############## End of Question 2 ##########################

############################################################
# Question 3: Z-distribution vs T-distribution PDF Comparison
# Insert after Question 2
############################################################

# Step 1: Generate random numbers
z_vals <- rnorm(10000, mean = 0, sd = 1)   # Standard normal
df_list <- c(1, 2, 4, 10, 100)             # Degrees of freedom for t-distribution

# Generate t-distribution random numbers
t_vals_list <- lapply(df_list, function(df) rt(10000, df = df))

# Step 2: Compute PDFs
z_sorted <- sort(z_vals)
z_pdf <- dnorm(z_sorted)

t_pdf_list <- lapply(df_list, function(df) dt(z_sorted, df = df))

# Step 3: Plot all PDFs on the same graph
# Set consistent x and y limits
xlim_vals <- range(z_sorted)
ylim_vals <- range(z_pdf)

# First plot (normal distribution)
plot(z_sorted, z_pdf, type = "l", lwd = 2, col = "black",
     main = "PDF Comparison: Standard Normal vs T-Distributions",
     xlab = "Random Variable Value",
     ylab = "Probability Density Function (PDF)",
     xlim = xlim_vals,
     ylim = ylim_vals)

# Add t-distribution curves using par(new=T)
colors <- c("red", "blue", "green", "purple", "orange")

for (i in 1:length(df_list)) {
  par(new = TRUE)
  plot(z_sorted, t_pdf_list[[i]], type = "l", lwd = 2,
       col = colors[i], xlab = "", ylab = "", axes = FALSE,
       xlim = xlim_vals, ylim = ylim_vals)
}

# Add legend
legend("topright",
       legend = c("Z-distribution",
                  paste("t-distribution df =", df_list)),
       col = c("black", colors),
       lwd = 2)

############################################################
# COMMENT FOR LAB REPORT:
# As degrees of freedom increase, the t-distribution becomes
# less heavy-tailed and approaches the standard normal curve.
# df = 1 is very wide with heavy tails.
# df = 2, 4 begin narrowing.
# df = 10 is close to normal.
# df = 100 is nearly identical to the standard normal.
############################################################

########## End of Question 3 ####################

############################################################
# Question 4: Solve P(k < Z < -0.18) = 0.4197
# Insert after Question 3
############################################################

# Step 1: Area to the left of -0.18
area_left_neg018 <- pnorm(-0.18)

# Step 2: Subtract 0.4197 to find area to the left of k
area_left_k <- area_left_neg018 - 0.4197

# Step 3: Find k using qnorm
k_value <- qnorm(area_left_k)

k_value

############################################################
# COMMENT FOR LAB REPORT:
# We compute the area to the left of -0.18, subtract 0.4197,
# and then find the z-value (k) that corresponds to this area.
# This gives the lower bound k such that the probability
# between k and -0.18 is exactly 0.4197.
############################################################

####### End of Question 4

############################################################
# Question 5: Effect of Solvent on CO₂ Concentration
# Insert immediately after Question 4
############################################################

# Given data from the table
without_solvent <- c(2.76, 5.18, 2.68, 3.05, 4.1, 7.05, 6.6, 4.79, 7.39, 7.3,
                     11.78, 3.9, 26, 67.48, 17.04)

with_solvent <- c(7.02, 3.1, 5.44, 3.99, 5.21, 10.26, 13.91, 18.53, 7.91, 4.85,
                  11.1, 3.74, 94.03, 94.03, 41.7)

# Compute differences (paired data)
difference <- with_solvent - without_solvent

# -------------------------------
# T-TEST: Test difference in means
# -------------------------------
t_test_result <- t.test(with_solvent, without_solvent,
                        paired = TRUE,
                        alternative = "two.sided",
                        conf.level = 0.95)

t_test_result

# -------------------------------
# F-TEST: Test difference in variances
# -------------------------------
f_test_result <- var.test(with_solvent, without_solvent,
                          alternative = "two.sided",
                          conf.level = 0.95)

f_test_result

############################################################
# COMMENT FOR LAB REPORT:
# T-test:
# The paired t-test checks whether the mean CO₂ concentration
# changes after adding the solvent. A very small p-value means
# the solvent significantly alters the mean concentration.

# F-test:
# The F-test checks whether the variability (variance) changes.
# A small p-value indicates the solvent changes the spread of
# CO₂ concentrations.

# Based on the data, both the mean and variability increase
# substantially when the solvent is added, especially due to
# large jumps in samples 13–15.
############################################################

#### End Of Question 5 #############

random_u=runif(100,0,1)    ## random uniform distribution 
random_u
plot(random_u)             ## try dunif, punif, qunif
hist(random_u)

random_n=rnorm(100)     ## generating normally distributed random no. 
random_n
plot(random_n)           ## try dnorm, pnorm, qnorm
hist(random_n)

random_n=rnorm(100,mean=10,sd=10)  ## generating normally distributed random no. with
hist(random_n)                      ## user defined mean and SD
random_n_sort=sort(random_n)
density_n=dnorm(random_n_sort,mean=10,sd=10)
density_n
plot(random_n_sort,density_n)
prob_n=pnorm(random_n_sort,mean=10,sd=10)
plot(random_n_sort,prob_n)
quant_n=qnorm(0.5,mean=10,sd=10)
quant_n


###### Paramteric tests ######

install.packages("BSDA") 

library("BSDA")

zvalue=qnorm(p=0.05,mean=0,sd=1,lower.tail=T) # estimate z critical value
zvalue

ztest=z.test(random_n, mu=10,sigma.x=10)      ## z-test


ztest=z.test(random_n, mu=10,sigma.x=10)      ## z-test
ztest

fvalue=qf(p=0.05, df1=6, df2=8, lower.tail=F) # estimate f critical
fvalue                                        #try df,pf,rf

Fseries1=rnorm(10000,mean=10,sd=8)
Fseries2=rnorm(10000,mean=10,sd=8)
Ftest=var.test(Fseries1,Fseries2,
               alternative="two.sided",conf.level=0.90)  ## f-test
Ftest

Tseries1=rnorm(1000,mean=100,sd=10)
Tseries2=rnorm(1000,mean=10,sd=10)

ttest=t.test(Tseries1,Tseries2,                ## paired t-test
             alternative="two.sided",conf.level=0.90)
ttest
