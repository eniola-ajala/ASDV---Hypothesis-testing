install.packages("datarium")
install.packages("qqplotr")
install.packages("ggplot2")

#call libraries
library(datarium)
library(ggplot2)
library(qqplotr)


ggplot(mapping=aes(sample=mice2$before)) +
  stat_qq_point(size=2, color="blue") + 
  stat_qq_line(color="orange") +
  xlab("Theoretical") + ylab("Sample")

# for larger sample
random_sample <- rnorm(500,0,1)
ggplot(mapping = aes(sample = random_sample)) + 
  stat_qq_point(size=2, color="blue") +
  stat_qq_line(color="orange") + 
  xlab("Theoretical") +ylab("Sample")
random_sample

#Compare this to a Normal probability plot for data from an exponential distribution
random_sample2 <- rexp(500)
ggplot(mapping = aes(sample = random_sample2)) +
  stat_qq_point(size = 2, color ="blue") +
  stat_qq_line(color="orange") +
  xlab("Theoretical") + ylab("Sample")

#Shapiro-Wilk test
set.seed(10)
# Test 1
#cxreate data that follows a normal distribution
normal_data <- rnorm(200)

#perform shapiro-wilk test
shapiro.test(normal_data)

#Test 2
#create a data that follows an exponential distribution
non_normal_data <- rexp(200, rate=3)

#perform shapiro-wilk test
shapiro.test(non_normal_data)

#Kolomogorov -smirnov test
set.seed(10)
#Test1

#create data that follows a normal distribution
normal_data <- rnorm(200)

#perform test
ks.test(normal_data, "pnorm")
0.2356 > 0.05

#test 2
#create data that follows a normal distribution
non_normal_data <- rexp(200, rate = 3)
ks.test(non_normal_data, "pnorm")

#If a variable is not normally distributed, you can apply one of the following

#exponentially distributed data
df <- data.frame(y = rexp(100, rate = 0.1))
#visualize
hist(df$y, main = "Histogram of skewed 'y'", xlab = "y", col="lightblue", border ="black")

# Apply log transformation to reduce right skewnwss
df$log_y <- log(df$y)

#visua;ize the log-transformed data
hist(df$log_y, main = "Histogram of the log-transformed 'y'", xlab = "log(y)", col="lightblue", border="black")

#square transformation
df$sqrt_y <- sqrt(df$y)
#visualize
hist(df$sqrt_y, main="Histogram of square root transformed 'y'", xlab="sqrt(y)", col = "lightpink", border = "black")

#cube root transformation
df$cube_root_y <- df$y^(1/3)
#visualize
hist(df$cube_root_y, main = "Histogram of cube root transformed 'y'", xlab = "y^(1/3)", col="lightyellow",border = "black")

#performing normality test
ks.test(df, "pnorm")
ks.test(df$log_y, "pnorm")
ks.test(df$sqrt_y, "pnorm")
ks.test(df$cube_root_y, "pnorm")

#Work on chocolate data
choc_weight <-read.csv("chocolate_weights.csv", header=TRUE, row.names=1)
head(choc_weight)
summary(choc_weight)
dim(choc_weight)

#plot the distribution of chocolate bars
hist(choc_weight$chocolate_data)

#more EDA
mean(choc_weight$chocolate_data)
sd(choc_weight$chocolate_data)

#setting the null and alternative hypothesis
t.test(choc_weight$chocolate_data, mu=18, alternative = "less")

#Independent Two Sample T-Test
data("mtcars")
head(mtcars)
summary(mtcars)

#convert am col into factor
mtcars$am <- as.factor(mtcars$am)

#use box plot to compare automatic and manual
boxplot(mpg ~ am, data=mtcars, names=c("Automatic", "Manual"),
        xlab = "Automatic or Manual", ylab = "Miles per gallon",
        main = "Miles per gallon for automatic and manual cars")

#test
t.test(mpg ~ am, mtcars)
t.test(mpg ~ am, mtcars, alternative = "less")

#using mice data
data("mice2")
head(mice2)
summary(mice2)

#using boxplot to compare
boxplot(mice2$before, mice2$after, names = c("Before", "After"),
        xlab="Before & After Treatment", ylab = "Weight",
        main = "MIce weigjhts before and after treatment")

#t-test
t.test(mice2$before, mice2$after, paired = TRUE)

#chi test
set.seed(42)
colour <- sample(c("red", "green", "blue"), replace = TRUE, 50)
size <- sample(c("big", "small"), replace=TRUE,50)

colour <- as.factor(colour)
size <- as.factor(size)
table(colour, size)

#test
chisq.test(colour, size)

#properties data
data("properties")
head(properties)
contingency_table <- table(properties$property_type, properties$buyer_type)
print(contingency_table)

#plot
ggplot(properties) +
  aes(x=buyer_type, fill = property_type) +
  geom_bar() +
  labs(title = "Number of properties purchased by buyer and property type",
       x = "Type of buyer", y = "count of properties by type")







