library(dplyr)
library(readxl)
library(compiler)
set.seed(429)

# Filter for training data only and desired IMD Decile
data_female <- merged_female
data_female_2 <- data_female %>%
  filter(Year < 2017, Source == 6) %>%
  mutate(Lograte = log(deathrate),
         Exposure = Population / 10000,
         Totaldeaths = Totaldeaths / 10000)
#Exposure and Death Scaled to Improve Optimisation


# Define Age and Period Ranges
age_max <- max(as.numeric(data_female_2$Age))
age_min <- min(as.numeric(data_female_2$Age))
period_max <- max(as.numeric(data_female_2$Year))
period_min <- min(as.numeric(data_female_2$Year))

age_number <- age_max - age_min + 1
period_number <- period_max - period_min + 1


# Estimate alpha(x) for group
alpha <- sapply(age_min:age_max, function(x) {
  mean(data_female_2$Lograte[data_female_2$Age == x])
})

# Define age effects (See Dissertation for details)
ages <- age_min:age_max
#Quadratic centred at 75
beta_2 <- -(ages - 75)^2 + 75
beta_2 <- -0.01 * beta_2 / mean(beta_2) + 0.05
# Cubic
beta_1 <- 0.001 * (0.2 * (ages - 75)^3 + 6 * (ages - 75)^2 + 4 * (ages - 75))
beta_1 <- 0.1 * beta_1 / mean(beta_1)
beta_1 <- 4 * beta_1

# Period effects for kappas

copy <- c(-3,-3,10,5,4,2,5,-9,3,-4,9,2,-5,9,10,6)
kappa_2 <- sample(-10:10, period_number, replace = TRUE) / 2
kappa_1 <- copy[1:period_number] / (period_number^2)

# Define Poisson Functions
theta <- c(beta_1, beta_2, kappa_1, kappa_2)

# Poisson MLE function
Poisson_theta_group2 <- function(theta) {
  beta_1 <- theta[1:age_number]
  beta_2 <- theta[(age_number + 1):(2 * age_number)]
  kappa_1 <- theta[(2 * age_number + 1):(2 * age_number + period_number)]
  kappa_2 <- theta[(2 * age_number + period_number + 1):(2 * age_number + 2 * period_number)]
  
  s <- rep(0, age_number)
  for (x in 1:age_number) {
    age_val <- x + age_min - 1
    deaths <- data_female_2$Totaldeaths[data_female_2$Age == age_val]
    exposure <- data_female_2$Exposure[data_female_2$Age == age_val]
    alpha_x <- alpha[x]
    kappa_1_vec <- kappa_1
    kappa_2_vec <- kappa_2
    
    linear_pred <- alpha_x + beta_1[x] * kappa_1_vec + beta_2[x] * kappa_2_vec
    s[x] <- deaths %*% linear_pred - exposure %*% exp(linear_pred)
  }
  return(-sum(s)) #Returns Negative log-likelihood
}

# Optimise Parameters
opt <- optim(theta, fn = Poisson_theta_group2, method = "BFGS", control = list(abstol = 0.0001, maxit = 860, trace = TRUE))
theta_new <- opt$par

# Extract and normalise parameters (furthe details in paper)
beta_1 <- theta_new[1:age_number]
beta_2 <- theta_new[(age_number + 1):(2 * age_number)]
kappa_1 <- theta_new[(2 * age_number + 1):(2 * age_number + period_number)]
kappa_2 <- theta_new[(2 * age_number + period_number + 1):(2 * age_number + 2 * period_number)]

# Apply identifiability constraints

# Center kappa to have mean zero
kappa_1 <- kappa_1 - mean(kappa_1) 
kappa_2 <- kappa_2 - mean(kappa_2)

# Normalize beta to have sum 1
beta_1 <- beta_1 / sum(beta_1)
beta_2 <- beta_2 / sum(beta_2)

# Adjust alpha to absorb the removed mean effects
alpha <- alpha + beta_1 * mean(kappa_1) + beta_2 * mean(kappa_2)



# Compute Fitted values
data_female_2$FittedLog <- 0
for (x in 1:age_number) {
  for (t in 1:period_number) {
    age_val <- x + age_min - 1
    year_val <- t + period_min - 1
    idx <- data_female_2$Year == year_val & data_female_2$Age == age_val
    data_female_2$FittedLog[idx] <- alpha[x] + beta_1[x] * kappa_1[t] + beta_2[x] * kappa_2[t]
  }
}


#---------------------------------------------------------------------------------
library(dplyr)
library(forecast)

# Filter for Desired Group only
data_female <- merged_female %>%
  mutate(Lograte = log(deathrate),
         Exposure = Population / 10000,
         Group_number = as.numeric(Source)) %>%
         filter(Group_number == 6)

# Setup
age_max <- max(as.numeric(data_female$Age))
age_min <- min(as.numeric(data_female$Age))
period_max <- 2019
period_min <- 2017
ObsYear <- 2016
age_number <- age_max - age_min + 1
period_number <- period_max - period_min + 1
group_number <- 1 # number of deprivation groups
groups <- c("g6")
groups_numbers <- c(6)

#Forecast Kappa Using ARIMA Time Series

years_train <- period_min:period_max
timeseries_2 <- expand.grid(Time = years_train, Group_number = 1:group_number)
timeseries_2$kappa_2 <- as.vector(kappa_2[1:nrow(timeseries_2)])

# forecast kappa 1
forecast_kappa_2 <- array(NA, dim = c(length(groups_numbers), 4, 5))
model_type_kappa_2 <- list()
model_coef_kappa_2 <- list()
model_summary_kappa_2 <- list()

fit <- auto.arima(ts(timeseries_2$kappa_2))
fc <- forecast(fit,h=4)
  model_type_kappa_2[[1]] <- fc$method
  model_coef_kappa_2[[1]] <- fc$model$coef
  model_summary_kappa_2[[1]] <- summary(fc)
  forecast_kappa_2 <- list(
    mean = fc$mean,
    lo80 = fc$lower[,1],
    lo95 = fc$lower[,2],
    hi80 = fc$upper[,1],
    hi95 = fc$upper[,2] )
  
  
#Forecast Kappa 1
timeseries_1 <- expand.grid(Time = years_train, Group_number = 1:group_number)
timeseries_1$kappa_1 <- as.vector(kappa_1[1:nrow(timeseries_1)])
forecast_kappa_1 <- array(NA, dim = c(length(groups_numbers), 4, 5)) # same structure as forecast_kappa_2
model_type_kappa_1 <- list()
model_coef_kappa_1 <- list()
model_summary_kappa_1 <- list()
fit_k1 <- auto.arima(ts(timeseries_1$kappa_1))
fc <- forecast(fit_k1, h = 4)
  
  model_type_kappa_1[[1]] <- fc$method
  model_coef_kappa_1[[1]] <- fc$model$coef
  model_summary_kappa_1[[1]] <- summary(fc)
  
  forecast_kappa_1 <- list(
    mean = fc$mean,
    lo80 = fc$lower[,1],
    lo95 = fc$lower[,2],
    hi80 = fc$upper[,1],
    hi95 = fc$upper[,2] )

#Import parameters for Likelihood Estimation & Forecasting
  
alpha_KL <- as.data.frame(as.table(alpha))
colnames(alpha_KL) <- c("Age", "Alpha")
alpha_KL$Age <- as.numeric(alpha_KL$Age) + age_min - 1
beta_1_df <- data.frame(Age = age_min:age_max, Beta_1 = beta_1)
beta_2_df <- data.frame(Age = age_min:age_max, Beta_2 = beta_2)

beta_1 <- beta_1_df
beta_2 <- beta_2_df

# transform parameters into matrices and extract respective values
alpha_KL <- matrix(alpha_KL$Alpha, nrow  = age_number, ncol = group_number)
beta_1 <- beta_1$Beta_1
beta_2 <- beta_2$Beta_2


#Forecast Fitted Rates for 2017-2019
for (x in 1:age_number){ # index x age
  for (t in 1:period_number){ # index t period
      data_female$FittedLog[data_female$Year == t+ObsYear & data_female$Age == x+age_min-1 ] <-
        alpha_KL[x]+beta_1[x]*forecast_kappa_1$mean[t]+beta_2[x]*forecast_kappa_2$mean[t]
      data_female$Lo_80_FittedRate[data_female$Year == t+ObsYear & data_female$Age == x+age_min-1] <-
        alpha_KL[x]+beta_1[x]*forecast_kappa_1$lo80[t]+beta_2[x]*forecast_kappa_2$lo80[t]
      data_female$Lo_95_FittedRate[data_female$Year == t+ObsYear & data_female$Age == x+age_min-1] <-
        alpha_KL[x]+beta_1[x]*forecast_kappa_1$lo95[t]+beta_2[x]*forecast_kappa_2$lo95[t]
      data_female$Hi_80_FittedRate[data_female$Year == t+ObsYear & data_female$Age == x+age_min-1] <-
        alpha_KL[x]+beta_1[x]*forecast_kappa_1$hi80[t]+beta_2[x]*forecast_kappa_2$hi80[t]
      data_female$Hi_95_FittedRate[data_female$Year == t+ObsYear & data_female$Age == x+age_min-1] <-
        alpha_KL[x]+beta_1[x]*forecast_kappa_1$hi95[t]+beta_2[x]*forecast_kappa_2$hi95[t]
    }
  }


# Loop over age, time, and group in-sample
for (x in 1:age_number) {
  for (t in 1:16) {
    year <- 2001 + t - 1
      age <- age_min + x - 1
      selector <- data_female$Year == year &
        data_female$Age == age
      if (any(selector)) {
        data_female$FittedLog[selector] <- 
          alpha_KL[x] + 
          beta_1[x] * kappa_1[t] + 
          beta_2[x] * kappa_2[t]
      }
    }
  }


# Transform fitted log-rate to rate
data_female <- data_female %>% 
  mutate(FittedRate = exp(FittedLog) * 1000)

# Extract Training Fitted Rates
data_female_is6<- data_female %>% 
  filter(Year<2017) %>% 
  mutate(FittedRate=exp(FittedLog),
         Lo_80_FittedRate = exp(Lo_80_FittedRate),
         Hi_80_FittedRate = exp(Hi_80_FittedRate),
         Lo_95_FittedRate = exp(Lo_95_FittedRate),
         Hi_95_FittedRate = exp(Hi_95_FittedRate) ) 

#Extract Forecasted Fitted Rates
data_female_selected6 <- data_female %>% 
  filter(Year>=2017 & Year<= 2019) %>% 
  mutate(FittedRate=exp(FittedLog),
         Lo_80_FittedRate = exp(Lo_80_FittedRate) ,
         Hi_80_FittedRate = exp(Hi_80_FittedRate),
         Lo_95_FittedRate = exp(Lo_95_FittedRate) ,
         Hi_95_FittedRate = exp(Hi_95_FittedRate) ) 

#Store required data
save.image("Kleinow_femaledata6.RData")

