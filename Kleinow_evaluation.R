#Kleinow Evaluation

#Load in Data and Store Log-Likelihood
load("Kleinow_maledata1.RData")
loglik1 <- -opt$value
load("Kleinow_maledata2.RData")
loglik2 <- -opt$value
load("Kleinow_maledata3.RData") 
loglik3 <- -opt$value
load("Kleinow_maledata4.RData") 
loglik4 <- -opt$value
load("Kleinow_maledata5.RData")
loglik5 <- -opt$value
load("Kleinow_maledata6.RData")
loglik6 <- -opt$value
load("Kleinow_maledata7.RData")
loglik7 <- -opt$value
load("Kleinow_maledata8.RData")
loglik8 <- -opt$value
load("Kleinow_maledata9.RData")
loglik9 <- -opt$value
load("Kleinow_maledata10.RData")
loglik10 <- -opt$value

#Load Required Libraries
library(dplyr)
library(ggplot2)

#Combine Data into one Dataset
 Kleinow_is_male <- bind_rows(data_male_is1,  data_male_is2,
                              data_male_is3,  data_male_is4,
                              data_male_is5,  data_male_is6,
                              data_male_is7,  data_male_is8,
                              data_male_is9,  data_male_is10)

 Kleinow_os_male <- bind_rows(data_male_selected1,  data_male_selected2,
                               data_male_selected3,  data_male_selected4,
                               data_male_selected5,  data_male_selected6,
                               data_male_selected7,  data_male_selected8,
                               data_male_selected9,  data_male_selected10)
 
 
#Calculate in and out-of-sample residuals
 in_sample_residuals <- Kleinow_is_male %>% 
   mutate(residual=deathrate-FittedRate) %>% 
   group_by(Group_number) %>%
   mutate(meanresids=mean(residual)) 
 print(unique(in_sample_residuals$meanresids))
 
 out_sample_residuals <- Kleinow_os_male %>% 
   mutate(residual=deathrate-FittedRate) %>% 
   group_by(Group_number) %>% 
   mutate(meanresids=mean(residual))  
 print(unique(out_sample_residuals$meanresids))
 
 
 # Number of parameters and observations (identical across groups)
 k <- length(opt$par)
 n <- nrow(data_male_2)  
 
 # Store all log-likelihoods
 logliks <- c(loglik1, loglik2, loglik3, loglik4, loglik5,
              loglik6, loglik7, loglik8, loglik9, loglik10)
 
 # Compute AIC and BIC using Poisson Log-Likelihood
 AICs <- 2 * k - 2 * logliks
 BICs <- log(n) * k - 2 * logliks
 
 # Combine into a table and print results
 results <- data.frame(
   Group = paste0("IMD_", 1:10),
   LogLikelihood = logliks,
   AIC = AICs,
   BIC = BICs)
 print(results)
 
 
 #In-Sample MSE and MAE
 errors_is <- Kleinow_is_male %>%
   group_by(Group_number) %>%
   summarise(
     MSE_is = mean((FittedRate - deathrate)^2, na.rm = TRUE)/1e6,
     MAE_is = mean(abs(FittedRate - deathrate), na.rm = TRUE)/1e3)
 
 #Out-of-Sample MSE and MAE
 errors_oos <- Kleinow_os_male %>%
   group_by(Group_number) %>%
   summarise(
     MSE_oos = mean((FittedRate - deathrate)^2, na.rm = TRUE)/1e6,
     MAE_oos = mean(abs(FittedRate - deathrate), na.rm = TRUE)/1e3)
 
 #In-Sample Residual Scatterplots
 ggplot(in_sample_residuals, aes(x = Age, y = residual/1000)) +
   geom_point(alpha = 0.6, color = "darkorange") +
   geom_hline(yintercept = 0, color = "black", linetype = "solid", linewidth = 0.2)+
   facet_wrap(~ factor(Group_number), ncol = 2) +
   labs(title = "In-Sample Residuals by Age and Group", x = "Age", y = "Residual") +
   theme_minimal()
 
 ggplot(in_sample_residuals, aes(x = Year, y = residual/1000)) +
   geom_point(alpha = 0.6, color = "darkorange") +
   geom_hline(yintercept = 0, color = "black", linetype = "solid", linewidth = 0.2)+
   labs(title = "In-Sample Residuals Over Time", x = "Year", y = "Residual") +
   theme_minimal()
 
 # Out-of-sample Residual scatterplots
 ggplot(out_sample_residuals, aes(x = Age, y = residual/1000)) +
   geom_point(alpha = 0.6, color = "chartreuse4") +
   geom_hline(yintercept = 0, color = "black", linetype = "solid", linewidth = 0.2)+
   facet_wrap(~ factor(Group_number), ncol = 2) +
   labs(title = "Out-of-Sample Residuals by Age and Group", x = "Age", y = "Residual") +
   theme_minimal()
 

 ggplot(out_sample_residuals, aes(x = Year, y = residual/1000)) +
   geom_point(size=3, alpha = 0.6, color = "chartreuse4") +
   geom_hline(yintercept = 0, color = "black", linetype = "solid", linewidth = 0.2)+
   labs(title = "Out-of-Sample Residuals Over Time", x = "Year", y = "Residual") +
   theme_minimal()