library(StMoMo)
library(tibble)

# load data---------------------------------------------------------------------
data_male<- merged_male
data_female<- merged_female
ages <- 50:89
#-------------------------------------------------------------------------------

#set-up Lee-Carter function ----------------------------------------------------
run_lc_analysis <- function(data_male, data_female, source_group, age_range = 50:89, years_range = 2001:2016, nsim = 500) {
  # Filter data per decile
  male_group <- data_male %>%
    filter(Source == source_group, Year %in% years_range, Age %in% age_range)
  female_group <- data_female %>%
    filter(Source == source_group, Year %in% years_range, Age %in% age_range)
  # Calculate exposure & log mortality
  male_group <- male_group %>%
    mutate(exposure = Totaldeaths / deathrate)
  m_log <- log(male_group$deathrate)
  # Format as matrix
  m_mat <- matrix(m_log, nrow = length(age_range), ncol = length(years_range))
  
  # Calculate parameters using SVD decomposition
  a_age <- rowMeans(m_mat)
  m_centered <- t(m_mat) - matrix(a_age, nrow = length(years_range), ncol = length(age_range), byrow = TRUE)
  svd_ <- svd(m_centered)
  b <- svd_$v / sum(svd_$v)
  k <- svd_$u * sum(svd_$v) * svd_$d[1]
  
  # Build matrices for StMoMo
  build_matrix <- function(data, col_name) {
    data %>%
     dplyr:: select(Year, Age, all_of(col_name)) %>%
      pivot_wider(names_from = Year, values_from = all_of(col_name)) %>%
      arrange(Age) %>%
      column_to_rownames("Age") %>%
      as.matrix()
  }
  
  D_m <- build_matrix(male_group, "Totaldeaths")
  E_m <- build_matrix(male_group, "Population")
  D_f <- build_matrix(female_group, "Totaldeaths")
  E_f <- build_matrix(female_group, "Population")
  
  # Clean and prepare StMoMoData
  make_stmomo_data <- function(death, exposure) {
    list(Dxt = death, Ext = exposure, ages = age_range, years = years_range, type = "central") %>%
      `class<-`("StMoMoData")
  }
  
  data_m <- make_stmomo_data(D_m, E_m)
  data_f <- make_stmomo_data(D_f, E_f)
  
  # Fit the model to the training years
  LC1 <- lc(link = "logit")
  fit_m <- fit(LC1, data = data_m, ages.fit = age_range, wxt = genWeightMat(age_range, years_range, clip = 1))
  fit_f <- fit(LC1, data = data_f, ages.fit = age_range, wxt = genWeightMat(age_range, years_range, clip = 1))
  
  # Simulate forecasts for years past
  sim_m <- simulate(fit_m, nsim = nsim, h = 3)
  sim_f <- simulate(fit_f, nsim = nsim, h = 3)
  
  # Create data list with fits and forecasts
  return(list(fit_male = fit_m, fit_female = fit_f, sim_male = sim_m, sim_female = sim_f))
}

 # Generate results for each group and store------------------------------------

results1<- run_lc_analysis(data_male, data_female, 1)
results2<- run_lc_analysis(data_male, data_female, 2)
results3<- run_lc_analysis(data_male, data_female, 3)
results4<- run_lc_analysis(data_male, data_female, 4)
results5<- run_lc_analysis(data_male, data_female, 5)
results6<- run_lc_analysis(data_male, data_female, 6)
results7<- run_lc_analysis(data_male, data_female, 7)
results8<- run_lc_analysis(data_male, data_female, 8)
results9<- run_lc_analysis(data_male, data_female, 9)
results10<- run_lc_analysis(data_male, data_female, 10)
results_list <- list(results1, results2, results3, results4, results5, results6, results7, results8, results9, results10)

#--------------------------------------------------------------------------------



# Calculate BIC-------------------------------------------------------------------
compute_bic <- function(fit_obj) {
  loglik <- logLik(fit_obj)
  k <- attr(loglik, "df")  # number of parameters
  n <- length(fit_obj$Dxt) # number of observations
  bic <- -2 * as.numeric(loglik) + k * log(n)
  return(bic)
}

bic_table <- tibble(
  Decile = 1:10,
  BIC_Male = sapply(results_list, function(x) compute_bic(x$fit_male)),
  BIC_Female = sapply(results_list, function(x) compute_bic(x$fit_female))
)
#--------------------------------------------------------------------------------


# Calculate AIC-------------------------------------------------------------------
compute_aic <- function(fit_obj) {
  loglik <- logLik(fit_obj)
  k <- attr(loglik, "df")  # number of parameters
  n <- length(fit_obj$Dxt) # number of observations
  aic <- -2 * as.numeric(loglik) + k *2
  return(aic)
}

aic_table <- tibble(
  Decile = 1:10,
  AIC_Male = sapply(results_list, function(x) compute_aic(x$fit_male)),
  AIC_Female = sapply(results_list, function(x) compute_aic(x$fit_female))
)

print(aic_table)
#------------------------------------------------------------------------------



#extract forecast statistics ---------------------------------------------------

extract_forecast_stats <- function(sim_obj, year_indices) {
  age_range <- dim(sim_obj$rates)[1]
  n_years <- length(year_indices)
  avg_forecast <- matrix(NA, nrow = age_range, ncol = n_years)
  lower <- matrix(NA, nrow = age_range, ncol = n_years)
  upper <- matrix(NA, nrow = age_range, ncol = n_years)
  
  for (i in seq_along(year_indices)) {
    rates_i <- sim_obj$rates[, year_indices[i], ]
    avg_forecast[, i] <- rowMeans(rates_i)
    lower[, i] <- apply(rates_i, 1, quantile, probs = 0.05)
    upper[, i] <- apply(rates_i, 1, quantile, probs = 0.95)
  }
  
  return(list(mean = avg_forecast, lower = lower, upper = upper))
}
forecast_list <- lapply(results_list, function(res) {
  list(
    male = extract_forecast_stats(res$sim_male, 1:3),
    female = extract_forecast_stats(res$sim_female, 1:3)
  )
})
#------------------------------------------------------------------------------


#extract observed and fitted statistics ---------------------------------------------------

actual_rates_by_group <- function(data, source_group, age_range = 50:89, years_range = 2017:2019) {
  group_data <- data %>%
    filter(Source == source_group, Year %in% years_range, Age %in% age_range) %>%
    mutate(log_mortality = log(Totaldeaths / Population)) %>%
    select(Year, Age, log_mortality)
  return(group_data)
}
actual_male <- lapply(1:10, function(i) actual_rates_by_group(data_male, i))
actual_female <- lapply(1:10, function(i) actual_rates_by_group(data_female, i))

extract_log_forecast <- function(sim_obj, year_indices) {
  log_rates <- log(sim_obj$rates[, year_indices, ])
  mean_forecast <- apply(log_rates, c(1,2), mean)
  lower_bound <- apply(log_rates, c(1,2), quantile, probs = 0.05)
  upper_bound <- apply(log_rates, c(1,2), quantile, probs = 0.95)
  return(list(mean = mean_forecast, lower = lower_bound, upper = upper_bound))
}

forecast_log_list <- lapply(results_list, function(res) {
  list(    male = extract_log_forecast(res$sim_male, 1:3),
    female = extract_log_forecast(res$sim_female, 1:3) )})
#-------------------------------------------------------------------------------

#calculate in-sample MAE and MSE------------------------------------------------

calc_insample_errors <- function(fit_obj, actual_data) {
  fitted_rates <- exp(fitted(fit_obj)) 
  actual_rates <- actual_data$Dxt / actual_data$Ext 
  
  mse <- mean((fitted_rates - actual_rates)^2, na.rm = TRUE)
  mae <- mean(abs(fitted_rates - actual_rates), na.rm = TRUE)
  
  return(list(MSE = mse, MAE = mae))
}
insample_errors <- tibble(
  Decile = 1:10,
  MSE_Male = sapply(results_list, function(x) calc_insample_errors(x$fit_male, x$fit_male$data)$MSE),
  MAE_Male = sapply(results_list, function(x) calc_insample_errors(x$fit_male, x$fit_male$data)$MAE),
  MSE_Female = sapply(results_list, function(x) calc_insample_errors(x$fit_female, x$fit_female$data)$MSE),
  MAE_Female = sapply(results_list, function(x) calc_insample_errors(x$fit_female, x$fit_female$data)$MAE)
)


#calculate out-of-sample MSE ---------------------------------------------------

oos_rate_errors <- tibble(
  Decile = 1:10,
  MSE_Female_Rate = sapply(1:10, function(i) {
    actual <- exp(actual_female[[i]]$log_mortality)
    forecast <- exp(forecast_log_list[[i]]$female$mean)
    mean((forecast - actual)^2, na.rm = TRUE)
  }),
  MAE_Female_Rate = sapply(1:10, function(i) {
    actual <- exp(actual_female[[i]]$log_mortality)
    forecast <- exp(forecast_log_list[[i]]$female$mean)
    mean(abs(forecast - actual), na.rm = TRUE)
  }), 
  MSE_Male_Rate = sapply(1:10, function(i) {
    actual <- exp(actual_male[[i]]$log_mortality)
    forecast <- exp(forecast_log_list[[i]]$male$mean)
    mean((forecast - actual)^2, na.rm = TRUE)}),
    MAE_Male_Rate = sapply(1:10, function(i) {
      actual <- exp(actual_male[[i]]$log_mortality)
      forecast <- exp(forecast_log_list[[i]]$male$mean)
      mean(abs(forecast - actual), na.rm = TRUE)
    }))


# Extract Forecasted Residuals For Men

extract_forecast_residuals <- function(results_list, data_male, age_range = 50:89, forecast_years = 2017:2019) {
  res_list <- lapply(seq_along(results_list), function(i) {
    sim <- results_list[[i]]$sim_male 
    # Filter observed data for forecast years
    observed <- data_male %>%
      filter(Source == i, Year %in% forecast_years, Age %in% age_range) %>%
      arrange(Year, Age)
    observed_mortality <- observed$deathrate/1000
    # Simulated mortality matrix: mean across simulations
    sim_mean <- apply(sim$rates, c(1,2), mean)
    # Flatten to vector (ages per year, column-wise)
    sim_vector <- as.vector(sim_mean)
    # Compute residuals
    residuals <- observed_mortality -sim_vector
    # Build dataset
    tibble(      Age = rep(age_range, times = length(forecast_years)),
      Year = rep(forecast_years, each = length(age_range)),
      Residual = residuals,
      Decile = i)}) 
  bind_rows(res_list)}

# Extract Forecasted Residuals For Women

extract_forecast_residuals_female<- function(results_list, data_female, age_range = 50:89, forecast_years = 2017:2019) {
  res_list <- lapply(seq_along(results_list), function(i) {
    sim <- results_list[[i]]$sim_female 
    # Filter observed data for forecast years
    observed <- data_female %>%
      filter(Source == i, Year %in% forecast_years, Age %in% age_range) %>%
      arrange(Year, Age)
    observed_mortality <- observed$deathrate/1000
    # Simulated mortality matrix: mean across simulations
    sim_mean <- apply(sim$rates, c(1,2), mean)
    # Flatten to vector (ages per year, column-wise)
    sim_vector <- as.vector(sim_mean)
    # Compute residuals
    residuals <- observed_mortality - sim_vector
    # Build dataset
    tibble(      Age = rep(age_range, times = length(forecast_years)),
                 Year = rep(forecast_years, each = length(age_range)),
                 Residual = residuals,
                 Decile = i)})  
  bind_rows(res_list)}

# Compute forecasted residuals for each gender
forecast_res_male <- extract_forecast_residuals(results_list, data_male)
forecast_res_female <- extract_forecast_residuals_female(results_list, data_female)

# Average residuals across forecast years
avg_forecast_male <- forecast_res_male %>%
  group_by(Decile, Age) %>%
  summarise(Residual = mean(Residual, na.rm = TRUE), .groups = "drop")

#Calculate and Extract Group Means
residual_average_male <- forecast_res_male %>% 
  group_by(Decile) %>% 
  summarise(meanresidgroup=mean(Residual))
print(unique(residual_average_male$meanresidgroup))
avg_forecast_female <- forecast_res_female %>%
  group_by(Decile, Age) %>%
  summarise(Residual = mean(Residual, na.rm = TRUE), .groups = "drop")
residual_average_female <- forecast_res_female %>% 
  group_by(Decile) %>% 
  summarise(meanresidgroup=mean(Residual))
print(unique(residual_average_female$meanresidgroup))


# Repeat Process With Fitted Residuals
extract_all_fit_residuals <- function(results_list, gender = "male", age_range = 50:89, years_range = 2001:2016) {
  res_list <- lapply(seq_along(results_list), function(i) {
    fit <- if (gender == "male") results_list[[i]]$fit_male else results_list[[i]]$fit_female
    res <- residuals(fit)$residuals # matrix: age × year
    tibble(
      Age = rep(age_range, times = length(years_range)),
      Year = rep(years_range, each = length(age_range)),
      Residual = as.vector(res),
      Decile = i
    )
  })
  bind_rows(res_list)
}

fit_residuals_male <- extract_all_fit_residuals(results_list, gender = "male")
fit_residuals_female <- extract_all_fit_residuals(results_list, gender = "female")

#Plot Residual Scatterplots, in-sample

#Residuals for decile, over ages

ggplot(fit_residuals_male, aes(x = Age, y = Residual/1000)) +
  geom_point(alpha = 0.6, color = "darkorange") +
  geom_hline(yintercept = 0, color = "black", linetype = "solid", linewidth = 0.2)+
  facet_wrap(~ Decile, ncol = 2) +
  labs(title = "Male In-Sample Residuals by Age and Group", x = "Age", y = "Residual") +
  theme_minimal()

ggplot(fit_residuals_female, aes(x = Age, y = Residual)) +
  geom_point(alpha = 0.6, color = "darkorange") +
  geom_hline(yintercept = 0, color = "black", linetype = "solid", linewidth = 0.2)+
  facet_wrap(~ Decile, ncol = 2) +
  labs(title = "Female In-Sample Residuals by Age and Group", x = "Age", y = "Residual") +
  theme_minimal()

ggplot(forecast_res_female, aes(x = Age, y = Residual)) +
  geom_point(alpha = 0.6, color = "chartreuse4") +
  geom_hline(yintercept = 0, color = "black", linetype = "solid", linewidth = 0.2)+
  facet_wrap(~ Decile, ncol = 2) +
  labs(title = "Female Out-Of-Sample Residuals by Age and Group", x = "Age", y = "Residual") +
  theme_minimal()

ggplot(forecast_res_male, aes(x = Age, y = Residual)) +
  geom_point(alpha = 0.6, color = "chartreuse4") +
  geom_hline(yintercept = 0, color = "black", linetype = "solid", linewidth = 0.2)+
  facet_wrap(~ Decile, ncol = 2) +
  labs(title = "Male Out-Of-Sample Residuals by Age and Group", x = "Age", y = "Residual") +
  theme_minimal()


# Residuals over Time
ggplot(fit_residuals_male, aes(x = as.factor(Year), y = Residual/1000)) +
  geom_point(alpha = 0.6, color = "darkorange") +
  geom_hline(yintercept = 0, color = "black", linetype = "solid", linewidth = 0.2)+
  labs(title = "Male In-Sample Residuals Over Time", x = "Year", y = "Residual") +
  theme_minimal()

ggplot(fit_residuals_male, aes(x = as.factor(Year), y = Residual/1000)) +
  geom_point(alpha = 0.6, color = "darkorange") +
  geom_hline(yintercept = 0, color = "black", linetype = "solid", linewidth = 0.2)+
  labs(title = "Female In-Sample Residuals Over Time", x = "Year", y = "Residual") +
  theme_minimal()


ggplot(forecast_res_female, aes(x = as.factor(Year), y = Residual/1000)) +
  geom_point(size=3, alpha = 0.6, color = "chartreuse4") +
  geom_hline(yintercept = 0, color = "black", linetype = "solid", linewidth = 0.2)+
  labs(title = "Female Out-Of-Sample Residuals Over Time", x = "Year", y = "Residual") +
  theme_minimal()

ggplot(forecast_res_male, aes(x = as.factor(Year), y = Residual/1000)) +
  geom_point(size=3, alpha = 0.6, color = "chartreuse4") +
  geom_hline(yintercept = 0, color = "black", linetype = "solid", linewidth = 0.2)+
  labs(title = "Male Out-Of-Sample Residuals Over Time", x = "Year", y = "Residual") +
  theme_minimal()



  