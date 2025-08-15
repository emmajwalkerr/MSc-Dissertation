# load required packages

options(keras.view_metrics = FALSE)
require(data.table)
require(dplyr)
require(ggplot2)
require(reshape2)
require(stringr)
library(keras)
library(ggplot2)
library(readxl)

# Format mortality data
female_mort <- merged_female
female_mort$Source <- as.factor(female_mort$Source) 
female_mort <- female_mort %>% 
  mutate(Lograte=log(deathrate))

# set up layers for LSTM3, including group-specific info---------------------------
LSTM2.Groups <- function(T0, tau0, tau1, tau2, y0=0, optimizer){
  Input <- layer_input(shape=c(T0,tau0), dtype='float32', name='Input') # Input layer formed by mortality rates (preprocessed in terms of dimensions)
  Groups <- layer_input(shape=c(1), dtype='float32', name='Groups') # 2nd Input layer referring to Groups
  # two lstm layers of dimensions tau1, tau2
  
   RNN = Input %>%  
    layer_lstm(units=tau1, activation='tanh', recurrent_activation='tanh',
               return_sequences=TRUE, name='LSTM1', dropout = 0.2, recurrent_dropout = 0.1) %>%
     layer_lstm(units=tau2, activation='tanh', recurrent_activation='tanh', name='LSTM2', dropout = 0.2, recurrent_dropout = 0.1)  # two lstm layers of dimensions tau1 and tau2
   # Concatenate output with group indicator
   
  Output = list(RNN, Groups) %>% 
    layer_concatenate(name="Concat")%>%                    
    layer_dense(units=1, activation=k_exp, name="Output",
                weights=list(array(0,dim=c(tau2+1,1)), array(log(y0),dim=c(1))))  # Output includes mortality rates and group affiliation
  # Compile model with MSE loss and optimiser
   model <- keras_model(inputs = list(Input, Groups), outputs = c(Output)) # model via keras package
  keras::compile(model, loss = 'mean_squared_error', optimizer = optimizer)
}
#------------------------------------------------------------------------------


# Pre-process the data to feed into networks---------------------------------------

data.preprocessing.RNNs <- function(data.raw, decile, T0, tau0, ObsYear=2016){    
  mort_rates <- data.raw[which(data.raw$Source==decile), c("Year", "Age", "Lograte")]
  # extract relevant data, for a certain group
  mort_rates <- dcast(mort_rates, Year ~ Age, value.var="Lograte") 
  # form a matrix of the logrates, each column for one age
  # selecting data
  train.rates <- as.matrix(mort_rates[which(mort_rates$Year <= ObsYear),])
  # take only observations in training set
  train.rates <- as.matrix(apply(train.rates, 2, as.numeric))
 
   # adding symmetric padding at the border
  (delta0 <- (tau0-1)/2)
  if (delta0>0){for (i in 1:delta0){
    train.rates <- as.matrix(cbind(train.rates[,1], train.rates[,2], train.rates[,-1], train.rates[,ncol(train.rates)]))
  }} # add years in the first column, the first logrates in the second, all logrates, last lograte
  train.rates <- train.rates[,-1] # take only logrates and eliminate years at the beginning
  (t1 <- nrow(train.rates)-(T0-1)-1) # years for which prediction will be done, see thesis
  (a1 <- ncol(train.rates)-(tau0-1)) #ages for which prediction will be done, since moving over tau0 many ages a time, see thesis
  (n.train <- t1 * a1) # number of training samples
  xt.train <- array(NA, c(n.train, T0, tau0)) # tau0 many matrices of (n.train x T0)
  YT.train <- array(NA, c(n.train)) # only vector for predicted logrates
  for (t0 in (1:t1)){
    for (a0 in (1:a1)){
      xt.train[(t0-1)*a1+a0,,] <- train.rates[t0:(t0+T0-1), a0:(a0+tau0-1)] # fill in matrices with data, rowwise a vector of dimension T0
      YT.train[(t0-1)*a1+a0] <-   train.rates[t0+T0, a0+delta0] # fill in vector with data, take "middle" age x
    }}
  list(xt.train, YT.train) # output training set
}

# choice of parameters
T0 <- 5 # look-back period
tau0 <- 3 # ages which are used to model lograte for one specific age, smoothing input
ObsYear <- 2016 # limit for training-test split

for (i in 1:10) {
  assign(paste0("data", i), data.preprocessing.RNNs(female_mort, i, T0, tau0, ObsYear))
}

# Set-up Training Arrays and Populate
xx <- dim(data1[[1]])[1] # number of rows of training rates
x.train <- array(NA, dim=c(10*xx, dim(data1[[1]])[c(2,3)])) 
y.train <- array(NA, dim=c(10*xx)) 
group.indicator <- rep(c(1,2,3,4,5,6,7,8,9,10), xx)


data_list <- lapply(1:10, function(i) {
  data.preprocessing.RNNs(female_mort, i, T0, tau0, ObsYear)
})

for (l in 1:xx) {
  for (g in 1:10) {
    idx <- (l - 1) * 10 + g
    x.train[idx,,] <- as.numeric(data_list[[g]][[1]][l,,])
    y.train[idx] <- as.numeric(data_list[[g]][[2]][l])
  }
}

# Use min-max scaler to restrict values to [-1,1]
x.min <- min(as.numeric(x.train))
x.max <- max(as.numeric(x.train))
x.scaled <- 2 * (x.train - x.min) / (x.max - x.min) - 1

# Final Training Input ------------------------------------------------------
x.train <- list(x.scaled, group.indicator)
y0 <- mean(y.train)
#-----------------------------------------------------------------------------

# Test data for each group -----------------------------------------------------------------------------    

female_mort2.group1 <- female_mort[which((female_mort$Year > (ObsYear-T0))&(female_mort$Source==1)),] # test data, where 10-year look-back period is needed for recursive prediction, see later
female_mortT.group1 <- female_mort2.group1
test.Y.group1 <- female_mortT.group1[which(female_mortT.group1$Year > ObsYear),]

female_mort2.group2 <- female_mort[which((female_mort$Year > (ObsYear-T0))&(female_mort$Source==2)),]
female_mortT.group2 <- female_mort2.group2
test.Y.group2 <- female_mortT.group2[which(female_mortT.group2$Year > ObsYear),]

female_mort2.group3 <- female_mort[which((female_mort$Year > (ObsYear-T0))&(female_mort$Source==3)),]
female_mortT.group3 <- female_mort2.group3
test.Y.group3 <- female_mortT.group3[which(female_mortT.group3$Year > ObsYear),]

female_mort2.group4 <- female_mort[which((female_mort$Year > (ObsYear-T0))&(female_mort$Source==4)),]
female_mortT.group4 <- female_mort2.group4
test.Y.group4 <- female_mortT.group4[which(female_mortT.group4$Year > ObsYear),]

female_mort2.group5 <- female_mort[which((female_mort$Year > (ObsYear-T0))&(female_mort$Source==5)),]
female_mortT.group5 <- female_mort2.group5
test.Y.group5 <- female_mortT.group5[which(female_mortT.group5$Year > ObsYear),]

female_mort2.group6 <- female_mort[which((female_mort$Year > (ObsYear-T0))&(female_mort$Source==6)),]
female_mortT.group6 <- female_mort2.group6
test.Y.group6 <- female_mortT.group6[which(female_mortT.group6$Year > ObsYear),]

female_mort2.group7 <- female_mort[which((female_mort$Year > (ObsYear-T0))&(female_mort$Source==7)),]
female_mortT.group7 <- female_mort2.group7
test.Y.group7 <- female_mortT.group7[which(female_mortT.group7$Year > ObsYear),]

female_mort2.group8 <- female_mort[which((female_mort$Year > (ObsYear-T0))&(female_mort$Source==8)),]
female_mortT.group8 <- female_mort2.group8
test.Y.group8 <- female_mortT.group8[which(female_mortT.group8$Year > ObsYear),]

female_mort2.group9 <- female_mort[which((female_mort$Year > (ObsYear-T0))&(female_mort$Source==9)),]
female_mortT.group9 <- female_mort2.group9
test.Y.group9 <- female_mortT.group9[which(female_mortT.group9$Year > ObsYear),]

female_mort2.group10 <- female_mort[which((female_mort$Year > (ObsYear-T0))&(female_mort$Source==10)),]
female_mortT.group10 <- female_mort2.group10
test.Y.group10 <- female_mortT.group10[which(female_mortT.group10$Year > ObsYear),]
#----------------------------------------------------------------------------------


# Set up recursive forecasting function-------------------------------------------------

recursive.prediction.Group <- function(ObsYear, all_mort2, group, T0, tau0, x.min, x.max, model.p){       
  single.years <- array(NA, c(2019-ObsYear))
  # recursive prediction
  for (ObsYear1 in ((ObsYear+1):2019)){
    data2 <- data.preprocessing.RNNs(all_mort2[which(all_mort2$Year >= (ObsYear1-T0)),], group, T0, tau0, ObsYear1)
    # MinMaxScaler (with minimum and maximum from above)
    x.test <- array(2*(data2[[1]]-x.min)/(x.max-x.min)-1, dim(data2[[1]]))
    x.test <- list(x.test, rep(group, dim(x.test)[1])) # add group-indicator
    y.test <- -data2[[2]] #positive logrates
    Yhat.test2 <- exp(-as.vector(model.p %>% predict(x.test))) # prediction of lograte of respective last year in each loop
    single.years[ObsYear1-ObsYear] <- round(10^4*mean((Yhat.test2-exp(-y.test))^2),4) # errors for single years
    predicted <- all_mort2[which(all_mort2$Year==ObsYear1),] # extract year where logrates have to be predicted
    keep <- all_mort2[which(all_mort2$Year!=ObsYear1),] # all years before respective predicted year
    predicted$Lograte <- -as.vector(model.p %>% predict(x.test)) # predict year and place it into data for later predictions
    all_mort2 <- rbind(keep,predicted) # add it on bottom of data frame
    all_mort2 <- all_mort2[order(all_mort2$Year, all_mort2$Age),] # order data
  }
  list(all_mort2, single.years)
}    
# --------------------------------------------------------------------------------------


# Set-Up Training Loops ----------------------------------------------------------------------------


number_loops <- 40 # number of performed RNN models to later take average values
pred.rates.female <- array(NA, dim=c(10*xx, number_loops)) # matrix of predicted years for several run-throughs
forecasted.rates.female <- array(NA, dim=c(10*40*3, number_loops)) # matrix of forecasted logrates, 3 years and 10 groups
in.sample.error.female <- rep(0, number_loops) # in-sample error for each loop  to be directly calculated in loop 
out.sample.error.female <- rep(0, number_loops) # out-sample error for each loop
error.female <- rep(0,10) # store out-sample errors in each loop
error.female.mae <- rep(0,10) 

# network architecture deep 2 network
tau1 <- 15
tau2 <- 10

optimizer <- 'adam' # selected optimizer

RNN.type <- "LSTM" # selected RNN-type

time_total <- proc.time() # time counter


for (i in 1:number_loops) {
  
  set.seed(i) # to generate several different starting points of network to guarantee different outcomes
  
  model <- LSTM2.Groups(T0, tau0, tau1, tau2, y0, optimizer)
  name.model <- paste(RNN.type,"2_", tau0, "_", tau1, "_", tau2, sep="")
  file.name <- paste("./CallBack/best_model_", name.model, sep="")
  #summary(model)
  
  early_stop <- callback_early_stopping(
    monitor = "val_loss",       # metric to monitor
    patience = 5,              # number of epochs with no improvement after which to stop
    restore_best_weights = TRUE # revert to best weights
  )
  
  # define callback
  CBs <- callback_model_checkpoint(file.name, monitor = "val_loss", verbose = 0,  save_best_only = TRUE, save_weights_only = TRUE)
  
  # gradient descent fitting, with validation split for training data
  {t1 <- proc.time()
    fit <- model %>% keras:: fit(x=x.train, y=y.train, validation_split=0.2,
                         batch_size=10, epochs=100, verbose=0, callbacks=list(CBs, early_stop))                                        
    proc.time()-t1}
  
  # predict rates for training data 
  pred.rates.female[,i] <- model %>%
    predict(x.train) # sorted by year, age, group
  load_model_weights_hdf5(model, file.name) # load weights of model
  in.sample.error.female[i] <- round(10^4*mean((exp(-as.vector(model %>% 
                                                                 predict(x.train)))-exp(-y.train))^2),4)
  # --------------------------------------------------------------------------------------
  
  
  # Apply Model to Each Group & Store Error --------------------------------------------------------------

  
  # Group 1
  pred.result.group1 <- recursive.prediction.Group(ObsYear, female_mort2.group1, 1, T0, tau0, x.min, x.max, model)
  test.group1 <- pred.result.group1[[1]][which(female_mort2.group1$Year > ObsYear),] # forecasted logrates
  error.female[1] <- round(10^4*mean((exp(test.group1$Lograte)-exp(-test.Y.group1$Lograte))^2),4) # out-sample error
  error.female.mae[1] <- round(10^4 * mean(abs(exp(test.group1$Lograte) - exp(-test.Y.group1$Lograte))), 4)
  
  # Group 2
  pred.result.group2 <- recursive.prediction.Group(ObsYear, female_mort2.group2, 2, T0, tau0, x.min, x.max, model)
  test.group2 <- pred.result.group2[[1]][which(female_mort2.group2$Year > ObsYear),]
  error.female[2] <- round(10^4*mean((exp(test.group2$Lograte)-exp(-test.Y.group2$Lograte))^2),4)
  error.female.mae[2] <- round(10^4 * mean(abs(exp(test.group2$Lograte) - exp(-test.Y.group2$Lograte))), 4)
  
  # Group 3
  pred.result.group3 <- recursive.prediction.Group(ObsYear, female_mort2.group3, 3, T0, tau0, x.min, x.max, model)
  test.group3 <- pred.result.group3[[1]][which(female_mort2.group3$Year > ObsYear),]
  error.female[3] <- round(10^4*mean((exp(test.group3$Lograte)-exp(-test.Y.group3$Lograte))^2),4)
  error.female.mae[3] <- round(10^4 * mean(abs(exp(test.group3$Lograte) - exp(-test.Y.group3$Lograte))), 4)
  
  # Group 4
  pred.result.group4 <- recursive.prediction.Group(ObsYear, female_mort2.group4, 4, T0, tau0, x.min, x.max, model)
  test.group4 <- pred.result.group4[[1]][which(female_mort2.group4$Year > ObsYear),]
  error.female[4] <- round(10^4*mean((exp(test.group4$Lograte)-exp(-test.Y.group4$Lograte))^2),4)
  error.female.mae[4] <- round(10^4 * mean(abs(exp(test.group4$Lograte) - exp(-test.Y.group4$Lograte))), 4)
  
  # Group 5
  pred.result.group5 <- recursive.prediction.Group(ObsYear, female_mort2.group5, 5, T0, tau0, x.min, x.max, model)
  test.group5 <- pred.result.group5[[1]][which(female_mort2.group5$Year > ObsYear),]
  error.female[5] <- round(10^4*mean((exp(test.group5$Lograte)-exp(-test.Y.group5$Lograte))^2),4)
  error.female.mae[5] <- round(10^4 * mean(abs(exp(test.group5$Lograte) - exp(-test.Y.group5$Lograte))), 4)
  
  # Group 6
  pred.result.group6 <- recursive.prediction.Group(ObsYear, female_mort2.group6, 6, T0, tau0, x.min, x.max, model)
  test.group6 <- pred.result.group6[[1]][which(female_mort2.group6$Year > ObsYear),]
  error.female[6] <- round(10^4*mean((exp(test.group6$Lograte)-exp(-test.Y.group6$Lograte))^2),4)
  error.female.mae[6] <- round(10^4 * mean(abs(exp(test.group6$Lograte) - exp(-test.Y.group6$Lograte))), 4)
  
  # Group 7
  pred.result.group7 <- recursive.prediction.Group(ObsYear, female_mort2.group7, 7, T0, tau0, x.min, x.max, model)
  test.group7 <- pred.result.group7[[1]][which(female_mort2.group7$Year > ObsYear),]
  error.female[7] <- round(10^4*mean((exp(test.group7$Lograte)-exp(-test.Y.group7$Lograte))^2),4)
  error.female.mae[7] <- round(10^4 * mean(abs(exp(test.group7$Lograte) - exp(-test.Y.group7$Lograte))), 4)
  
  
  # Group 8
  pred.result.group8 <- recursive.prediction.Group(ObsYear, female_mort2.group8, 8, T0, tau0, x.min, x.max, model)
  test.group8 <- pred.result.group8[[1]][which(female_mort2.group8$Year > ObsYear),]
  error.female[8] <- round(10^4*mean((exp(test.group8$Lograte)-exp(-test.Y.group8$Lograte))^2),4)
  error.female.mae[8] <- round(10^4 * mean(abs(exp(test.group8$Lograte) - exp(-test.Y.group8$Lograte))), 4)
  
  
  # Group 9
  pred.result.group9 <- recursive.prediction.Group(ObsYear, female_mort2.group9, 9, T0, tau0, x.min, x.max, model)
  test.group9 <- pred.result.group9[[1]][which(female_mort2.group9$Year > ObsYear),]
  error.female[9] <- round(10^4*mean((exp(test.group9$Lograte)-exp(-test.Y.group9$Lograte))^2),4)
  error.female.mae[9] <- round(10^4 * mean(abs(exp(test.group9$Lograte) - exp(-test.Y.group9$Lograte))), 4)
  
  
  # Group 10
  pred.result.group10 <- recursive.prediction.Group(ObsYear, female_mort2.group10, 10, T0, tau0, x.min, x.max, model)
  test.group10 <- pred.result.group10[[1]][which(female_mort2.group10$Year > ObsYear),]
  error.female[10] <- round(10^4*mean((exp(test.group10$Lograte)-exp(-test.Y.group10$Lograte))^2),4)
  error.female.mae[10] <- round(10^4 * mean(abs(exp(test.group10$Lograte) - exp(-test.Y.group10$Lograte))), 4)
  
  
  forecasted.rates.female[,i] <- c(test.group1$Lograte, test.group2$Lograte, test.group3$Lograte, test.group4$Lograte, test.group5$Lograte,
                                   test.group6$Lograte, test.group7$Lograte, test.group8$Lograte, test.group9$Lograte,  test.group10$Lograte) # store forecasted logrates
  out.sample.error.female[i] <- sum(error.female)
  
} # end for loop

# --------------------------------------------------------------------------------------



proc.time() - time_total # time counter second part

# Model Evalutation------------------------------------------------------------------


# Calculating Loss----------------------------------------------------------

# Model Evalutation------------------------------------------------------------------
mean.pred.rates.female <- apply(pred.rates.female, 1, mean)
mean.forecasted.rates.female <- apply(forecasted.rates.female, 1, mean)
mean.in.sample.error.female <- mean(in.sample.error.female)
mean.out.sample.error.female <- mean(out.sample.error.female)
mean.in.sample.mae <- mean(error.female.mae)

#Organize forecasted logrates using test.group1 as a basis
years_vector <- sort(unique(test.group1$Year))
ages_vector <- sort(unique(test.group1$Age))
n_years <- length(years_vector)
n_ages <- length(ages_vector)
n_groups <- 10

# Reconstruct aligned vector vectors

Year <- rep(rep(years_vector, each = n_ages), times = n_groups)
Age <- rep(ages_vector, times = n_years * n_groups)
Group <- rep(1:n_groups, each = n_years * n_ages)

# Create final sorted forecast table
sorted.forecasted.rates.female <- cbind(Year, Age, Group, Lograte = mean.forecasted.rates.female)
colnames(sorted.forecasted.rates.female) <- c("Year", "Age", "Group", "Lograte")
sorted.forecasted.rates.female <- sorted.forecasted.rates.female[
  order(sorted.forecasted.rates.female[, "Year"],
        sorted.forecasted.rates.female[, "Age"],
        sorted.forecasted.rates.female[, "Group"]), ]


#Plot validation loss and training loss
epochs <- 1:length(fit[[2]]$val_loss)
plot.data <- data.frame(
  Epoch = epochs,
  Training_Loss = fit[[2]]$loss,
  Validation_Loss = fit[[2]]$val_loss
)

library(reshape2)
plot.data.long <- melt(plot.data, id.vars = "Epoch", variable.name = "Type", value.name = "Loss")

plot.losses <- function(name.model, plot.data) {
  ggplot(plot.data, aes(x = Epoch, y = Loss, color = Type)) +
    geom_line(size = 1) +
    geom_point(size = 1.5) +
    scale_color_manual(values = c("Training_Loss" = "darkorange1", "Validation_Loss" = "chartreuse4")) +
    ggtitle(paste(RNN.type, "2_15_10")) +
    xlab("Epochs") + ylab("MSE Loss") +
    theme_minimal(base_size = 14) +
    theme(plot.title = element_text(hjust = 0.5))
}

#Produce summary statistics of val. and training loss

plot.losses(name.model, plot.data.long)
summary_stats <- plot.data.long %>%
  group_by(Type) %>%
  summarise(
    Mean_Loss   = mean(Loss),
    Median_Loss = median(Loss),
    SD_Loss     = sd(Loss),
    Min_Loss    = min(Loss),
    Max_Loss    = max(Loss),
    .groups = "drop"
  )

print(summary_stats)

#Output in- and out-of-sample error
LSTM2_female_ise<- in.sample.error.female/10^4
LSTM2_female_ose<- out.sample.error.female/10^4
# --------------------------------------------------------------------------------------


#Calculate AIC and BIC, using Poisson Log-Likelihood------------------------------------

trunc<- female_mort %>% 
  filter(Year<2017, Year>2005)

bic_vector <- numeric(10)

for (g in 1:10) {
  group_indices <- which(x.train[[2]] == g)
  exposure.g <- trunc$Population[group_indices]/1000
  x.train.g <- list(x.train[[1]][group_indices, , ], x.train[[2]][group_indices])
  y.train.g <- y.train[group_indices]
  
  yhat.g <- model %>% predict(x.train.g)  # log-rate predictions
  trainrates <- exp(-y.train.g)*exposure.g
  lambda_hat <- exp(as.vector(yhat.g))  # predicted rates
  log_likelihood <- sum(trainrates * log(lambda_hat) - lambda_hat)
  n.g <- length(group_indices)  # number of observations in group
  k.g <- sum(sapply(model$weights, function(w) prod(dim(w))))
  bic_vector[g] <- log(n.g) * k.g - 2 * log_likelihood
}

bic_table <- data.frame(Decile = 1:10, BIC = round(bic_vector, 2))
print(bic_table)

aic_vector <- numeric(10)

for (g in 1:10) {
  group_indices <- which(x.train[[2]] == g)
  exposure.g <- trunc$Population[group_indices]/1000
  x.train.g <- list(x.train[[1]][group_indices, , ], x.train[[2]][group_indices])
  y.train.g <- y.train[group_indices]  # observed counts or deaths
  yhat.g <- model %>% predict(x.train.g)  # log-rate predictions
  trainrates <- exp(-y.train.g)*exposure.g
  lambda_hat <- exp(as.vector(yhat.g))  # predicted rates
  log_likelihood <- sum(trainrates * log(lambda_hat) - lambda_hat)
  
  k.g <- sum(sapply(model$weights, function(w) prod(dim(w))))
  aic_vector[g] <- 2 * k.g - 2 * log_likelihood
}

aic_table <- data.frame(Decile = 1:10, AIC = round(aic_vector, 2))
print(aic_table)
# --------------------------------------------------------------------------------------

# Calculate MAE and MSE-------------------------------------------------------------

in.sample.mae.by.group <- numeric(10)
in.sample.error.by.group <- numeric(10)
for (g in 1:10) {
  group_indices <- which(x.train[[2]] == g)
  x.train.g <- list(
    x.train[[1]][group_indices, , ],
    x.train[[2]][group_indices] )
  
  y.train.g <- y.train[group_indices]
  yhat.train.g <- model %>% predict(x.train.g)
  
  in.sample.error.by.group[g] <- round(10^4 * mean((exp(-as.vector(yhat.train.g)) - exp(-y.train.g))^2), 4)
  in.sample.mae.by.group[g] <- round(10^4 * mean(abs(exp(-as.vector(yhat.train.g)) - exp(-y.train.g))), 4)
  }

ose_table<- data.frame( 
  Decile=1:10, OSE=c(error.female[1], error.female[2], error.female[3], error.female[4],error.female[5], error.female[6], error.female[7], error.female[8], error.female[9], error.female[10]) )


# --------------------------------------------------------------------------------------


# Calculate Residuals----------------------------------------------------------------------

#In-Sample & Out-sample Residuals Residuals

residuals_in_df <- data.frame()

   for (g in 1:10) {
         indices_g <- which(x.train[[2]] == g)
         ages_g <- rep(ages_vector, times = length(indices_g) / length(ages_vector))
         
           x_g <- x.train[[1]][indices_g, , ]
           y_g <- y.train[indices_g]
           yhat_g <- model %>% predict(list(x_g, x.train[[2]][indices_g]))
           
             residuals_g <- exp(-as.vector(yhat_g)) - exp(-y_g)
             df_g <- data.frame(Group = g, Age = ages_g, Residual = residuals_g)
             residuals_in_df <- rbind(residuals_in_df, df_g)}

residuals_out_df <- data.frame()

   for (g in 1:10) {
         mask_g <- Group == g
         residuals_g <- exp(mean.forecasted.rates.female[mask_g]) - exp(-true_logrates[mask_g])
         df_g <- data.frame(Group = g, Age = Age[mask_g], Residual = residuals_g)
         residuals_out_df <- rbind(residuals_out_df, df_g)
   }


years_vector <- rep(rep(2006:2016, each = 40), times = 10)
residuals_in_df<- residuals_in_df %>% 
  mutate(Year=years_vector)

forecastyears <- rep(rep(2017:2019, each=40), times=10)
residuals_out_df<- residuals_out_df %>% 
  mutate(Year=forecastyears)

residuals_in_df_mean<- residuals_in_df %>% 
  group_by(Group) %>% 
  mutate(meanresidual=mean(Residual))
unique(residuals_in_df_mean$meanresidual)

residuals_out_df_mean<- residuals_out_df %>% 
  group_by(Group) %>% 
  mutate(meanresidual=mean(Residual))
unique(residuals_out_df_mean$meanresidual)
# --------------------------------------------------------------------------------------

# Residual Plots ----------------------------------------------------------------------------

# In-sample scatterplots
   ggplot(residuals_in_df, aes(x = Age, y = Residual)) +
     geom_point(size=2,alpha = 0.6, color = "darkorange") +
     geom_hline(yintercept = 0, color = "black", linetype = "solid", linewidth = 0.2)+
     facet_wrap(~ Group, ncol = 2) +
     labs(title = "In-Sample Residuals by Age and Group", x = "Age", y = "Residual") +
     theme_minimal()
   
   ggplot(residuals_in_df, aes(x = Year, y = Residual/10^4)) +
     geom_point(size=2.5,alpha = 0.6, color = "darkorange") +
     geom_hline(yintercept = 0, color = "black", linetype = "solid", linewidth = 0.5)+
     labs(title = "In-Sample Residuals Over Time", x = "Year", y = "Residual") +
     theme_minimal()
   
   # Out-of-sample scatterplots
   ggplot(residuals_out_df, aes(x = Age, y = Residual)) +
     geom_point(size=2.5, alpha = 0.6, color = "chartreuse4") +
     geom_hline(yintercept = 0, color = "black", linetype = "solid", linewidth = 0.2)+
     facet_wrap(~ Group, ncol = 2) +
     labs(title = "Out-of-Sample Residuals by Age and Group", x = "Age", y = "Residual") +
     theme_minimal()
   
   ggplot(residuals_out_df, aes(x = as.factor(Year), y = Residual/10^4)) +
     geom_point(size = 2.5, alpha = 0.6, color = "chartreuse4")+
     geom_hline(yintercept = 0, color = "black", linetype = "solid", linewidth = 0.5)+
   labs(title = "Out-of-Sample Residuals Over Time", x = "Year", y = "Residual") +
     theme_minimal()
   
#Save Important Information
   
save.image(file="lstm2_female_1510n.RData")
