#==================================================================#
# DSCI 1411 - Final Project
# Abdullah Bin Kahail, Ahmed Alsaqa, Hamza Hamza, Hazem Ibrahim, Khaled Abdelrashid
# Research question: Is a car's country of origin associated with its price, 
# reliability and fuel efficiency?
# Data: cu.summary, 117 cars, Consumer Reports (April 1990)
#==================================================================#

library(ggplot2); library(dplyr); library(DescTools)

cars <- read.csv("cu.summary.csv")
dim(cars)
names(cars)
str(cars)
head(cars)

#==================================================================#
# 1) DATA PREPARATION
#==================================================================#

names(cars)[1] <- "Model"

# missing values
cars$Reliability[cars$Reliability == ""] <- NA   # empty cells -> NA
any(is.na(cars))
apply(is.na(cars), 2, sum)                       # NAs per variable
apply(is.na(cars), 2, sum) / nrow(cars) * 100    # % NAs

# recoding Reliability + ordered factor
cars$Reliability <- recode(cars$Reliability, "better" = "Better",
                           "worse" = "Worse", "average" = "Average")
cars$Reliability <- factor(cars$Reliability,
                           levels = c("Much worse", "Worse", "Average", "Better", "Much better"),
                           ordered = TRUE)
table(cars$Reliability)

# recoding Country into 5 origin groups
table(cars$Country)
cars$Origin <- case_when(cars$Country == "USA" ~ "USA",
                         cars$Country == "Japan" ~ "Japan",
                         cars$Country == "Japan/USA" ~ "Japan/USA",
                         cars$Country == "Germany" ~ "Germany",
                         TRUE ~ "Other")
cars$Origin <- factor(cars$Origin, levels = c("USA", "Japan", "Japan/USA", "Germany", "Other"))
table(cars$Origin)

cars$Type <- factor(cars$Type, levels = c("Small", "Compact", "Medium", "Large", "Sporty", "Van"))

# categorizing Price
cars$Price_Band <- cut(cars$Price, breaks = c(0, 10000, 15000, 20000, Inf),
                       labels = c("Under 10k", "10k-15k", "15k-20k", "Over 20k"), right = FALSE)
table(cars$Price_Band)

# impute or not? mean imputation shrinks the sd, so we don't impute
mpg_imp <- ifelse(is.na(cars$Mileage), mean(cars$Mileage, na.rm = T), cars$Mileage)
sd(cars$Mileage, na.rm = T); sd(mpg_imp)

cars_mpg <- cars[!is.na(cars$Mileage), ]       # 60 cars with mileage (57 NA)
cars_rel <- cars[!is.na(cars$Reliability), ]   # 85 rated cars (32 NA)
nrow(cars_mpg); nrow(cars_rel)

#==================================================================#
# 2) TABLES
#==================================================================#

# one qualitative variable
t_origin <- table(cars$Origin); t_origin
round(prop.table(t_origin) * 100, 1)
which.max(t_origin)                 # mode

t_type <- table(cars$Type); t_type
round(prop.table(t_type) * 100, 1)

# cross-tabulations: compare ROW percentages
tt1 <- table(cars$Origin, cars$Reliability); tt1
round(prop.table(tt1, 1) * 100, 1)

tt2 <- table(cars$Origin, cars$Price_Band); tt2
round(prop.table(tt2, 1) * 100, 1)

tt3 <- table(cars$Origin, cars$Type); tt3
round(prop.table(tt3, 1) * 100, 1)

#==================================================================#
# 3) NUMERICAL MEASURES
#==================================================================#

# all measures for one quantitative variable
describe <- function(x) {
  x <- x[!is.na(x)]
  print(summary(x))
  cat("Trimmed mean:", round(mean(x, trim = 0.1), 2), "\n")
  cat("IQR:", round(IQR(x), 2), "\n")
  cat("Variance:", round(var(x), 2), "\n")
  cat("SD:", round(sd(x), 2), "\n")
  cat("CV %:", round(sd(x) / mean(x) * 100, 2), "\n")
}

describe(cars$Price)
describe(cars$Mileage)
Mode(cars$Price)              # 9995, only 3 times: not useful

# measures by origin (for loop)
o <- c("USA", "Japan", "Japan/USA", "Germany", "Other")
n_p <- {}; mean_p <- {}; med_p <- {}; sd_p <- {}; iqr_p <- {}
n_m <- {}; mean_m <- {}; med_m <- {}; sd_m <- {}
for (i in 1:length(o)) {
  p <- cars$Price[cars$Origin == o[i]]
  m <- cars_mpg$Mileage[cars_mpg$Origin == o[i]]
  n_p[i] <- length(p); mean_p[i] <- mean(p); med_p[i] <- median(p)
  sd_p[i] <- sd(p); iqr_p[i] <- IQR(p)
  n_m[i] <- length(m); mean_m[i] <- mean(m); med_m[i] <- median(m); sd_m[i] <- sd(m)
}
price_by_origin <- data.frame(Origin = o, n = n_p, Mean = round(mean_p), Median = med_p,
                              SD = round(sd_p), IQR = iqr_p, CV = round(sd_p / mean_p * 100, 1))
price_by_origin
mileage_by_origin <- data.frame(Origin = o, n = n_m, Mean = round(mean_m, 1),
                                Median = med_m, SD = round(sd_m, 1))
mileage_by_origin

# outliers: box plot fences
fences <- function(x) {
  q1 <- quantile(x, 0.25)[[1]]; q3 <- quantile(x, 0.75)[[1]]; iqr <- q3 - q1
  ll <- max(min(x), q1 - 1.5 * iqr)
  ul <- min(max(x), q3 + 1.5 * iqr)
  c(LL = ll, UL = ul)
}
f <- fences(cars$Price); f
cars[cars$Price > f[2], c("Model", "Price", "Origin")]
f2 <- fences(cars_mpg$Mileage); f2
cars_mpg[cars_mpg$Mileage > f2[2], c("Model", "Mileage", "Origin")]

# z-scores
cars$z_price <- (cars$Price - mean(cars$Price)) / sd(cars$Price)
cars[abs(cars$z_price) > 2, c("Model", "Price", "Origin", "z_price")]

# 5 most expensive cars
sorted <- cars[order(cars$Price, decreasing = TRUE), ]
head(sorted[, c("Model", "Price", "Origin")], 5)

# correlation: price vs mileage
cor(cars_mpg$Price, cars_mpg$Mileage)   # -0.65: moderate-strong negative

#==================================================================#
# 4) VISUALIZATION
#==================================================================#

# one qualitative variable
barplot(table(cars$Origin), col = "steelblue", main = "Cars by Origin",
        xlab = "Origin", ylab = "Count")

# two qualitative variables: origin vs reliability / type
ggplot(cars_rel, aes(Origin)) + geom_bar(aes(fill = Reliability), position = "dodge") +
  labs(title = "Reliability by Origin (clustered)", x = "Origin", y = "Count") + theme_minimal()
ggplot(cars, aes(Origin)) + geom_bar(aes(fill = Type)) +
  labs(title = "Car type by Origin (stacked)", x = "Origin", y = "Count") + theme_minimal()

# one quantitative variable
hist(cars$Price, col = "darkred", main = "Histogram for Price",
     xlab = "Price ($)", ylab = "Frequency", breaks = seq(5000, 42500, 2500))

# qualitative + quantitative: multiple box plots
ggplot(cars, aes(y = Origin, x = Price)) + geom_boxplot(fill = "royalblue") +
  labs(title = "Price by Origin") + theme_minimal()
ggplot(cars_mpg, aes(y = Origin, x = Mileage)) + geom_boxplot(fill = "darkgreen") +
  labs(title = "Mileage by Origin") + theme_minimal()

# two quantitative variables: scatter
ggplot(cars_mpg, aes(Mileage, Price)) + geom_point(aes(color = Origin)) +
  labs(title = "Price vs Mileage") + theme_bw()
