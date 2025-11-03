#####HOMEWORK 9#####
#Name: Joseph Munoz
#Date: 10/30/2025

#OBJECTIVE 1
#Set randomization seed for reproducibility
set.seed(123)

#Load necessary libraries
library(tidyverse)

#Define parameters and equation
deviation <- c(1, 10, 25)
x_i <- runif(100, min = 0, max = 10)
epsilon_i <- rnorm(100, mean = 0, sd = deviation)
alpha <- 2
beta <- 3
y_i <- alpha + beta * x_i + epsilon_i
y_i

#Generate data frame for plotting
data <- data.frame(
  x_i = rep(x_i, times = length(deviation)),
  y_i = as.vector(sapply(deviation, function(sd)
    alpha + beta * x_i + rnorm(100, mean = 0, sd = sd))),
  sigma = factor(rep(deviation, each = 100))
)

#Plot the data with facets for each sigma value
ggplot(data, aes(x = x_i, y = y_i)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm", se = FALSE, color = "red") +
  facet_wrap(~ sigma, nrow = 1) +
  theme_minimal() +
  labs(
    title = "Effect of σ on Relationship Between x and y",
    x = "x",
    y = "y"
  )

#OBJECTIVE 2
#Set values
set.seed(123)
ps <- c(0.55, 0.6, 0.65)
n <- 1:20
sims <- 100

#Create analysis function
detect <- function(p)
  sapply(n, \(i)
         mean(replicate(sims,
                        binom.test(rbinom(1, i, p), i, 0.5)$p.value < 0.05
         )) * 100)

res <- lapply(ps, detect)

#Plot lines, create legend
plot(n, res[[1]], type="o", col="darkgreen", ylim=c(0,100),
     xlab="Number of coin flips", ylab="Detection rate (%)",
     main="Power to Detect an Unfair Coin")
lines(n, res[[2]], type="o", col="blue")
lines(n, res[[3]], type="o", col="red")
legend("top", legend=paste0("p = ", ps),
       col=c("darkgreen","blue","red"), pch=16, lty=1)

