install.packages("tseries")
library(tseries)
library(rugarch)
library(FinTS)
library(e1071)

# Set the start and end dates
start_date <- "2006-01-01"
end_date <- "2023-03-30"

# Retrieve historical prices
ftse250_prices <- get.hist.quote(instrument = "^FTMC", 
                                 start = start_date, end = end_date, 
                                 quote = "AdjClose")

# Check the number of observations
num_observations <- nrow(ftse250_prices)

# Calculate the step size for subsetting
step_size <- ceiling(num_observations / 400)

# Subset the data
subset_ftse250_prices <- ftse250_prices[seq(1, num_observations, 
                                            by = step_size), ]
ftse_prices <- data.frame(subset_ftse250_prices)
ftse_prices

# Data preprocessing:
str(ftse_prices)

# Dimensions of the dataset
dim(ftse_prices)

# get a summary report
summary(ftse_prices)

# Visual Inspection:
plot(ftse_prices)

# 1) Handling Missing Values
# Check for missing values
missing_values <- sum(is.na(ftse_prices))
# Remove rows with missing values
ftse_prices_clean <- na.omit(ftse_prices)

# 2) Duplicates
# Check for duplicates
duplicates <- ftse_prices[duplicated(ftse_prices), ]

summary_result <- list(missing_values = missing_values, Duplicates = duplicates)
print(summary_result)

# Stationarity of the data and its transformation to achieve stationarity:
# Convert to time series object
ftse_prices_ts <- ts(ftse_prices)

# Check Stationarity of Time series data:

# 1. Augmented Dickey-Fuller (ADF) Test 
adf_test <- adf.test(ftse_prices_ts) 
print("ADF Test:") 
print(adf_test) 

# Transform data to stationarity using log transformation:
ftse_prices_ts_log = diff(log(ftse_prices_ts))
adf.test(ftse_prices_ts_log)

# 2. Kwiatkowski-Phillips-Schmidt-Shin (KPSS) Test 
kpss_test <- kpss.test(ftse_prices_ts) 
print("KPSS Test:") 
print(kpss_test) 

# volatility clustering:
plot.ts(ftse_prices_ts_log)

#To check for presence of ARCH series:   
ArchTest(ftse_prices_ts_log)

# To know the GARCH order:
garch(ftse_prices_ts_log,grad = "numerical", trace = FALSE)

# Fit GARCH model of order 1,1:

# Specifications for IGARCH model
ftse_igarch <- ugarchspec(variance.model = list(model = "iGARCH", 
                                                garchOrder = c(1, 1)), 
                            mean.model = list(armaOrder = c(1, 1)))
# Fitting IGARCH model
igarch_fit <- ugarchfit(spec = ftse_igarch, data = ftse_prices_ts_log)
ftse_igarch_fit

# Specifications for sGARCH model:
ftse_garch = ugarchspec(variance.model = list(garchorder = c(1,1)), 
                        mean.model = list(armaorder = c(1,1)))
# Fitting sGARCH model
ftse_garch_fit = ugarchfit(ftse_garch, data =ftse_prices_ts_log) 
ftse_garch_fit

# Define the specification for the FGARCH model
fgarch_spec <- ugarchspec(variance.model = list(model = "fGARCH", garchOrder = c(1,1), submodel = "GARCH"), mean.model = list(armaorder = c(1,1)))

# Fit the FIGARCH model to your data
fgarch_fit <- ugarchfit(spec = fgarch_spec, data = ftse_prices_ts_log)
fgarch_fit

# Symmetric Plot the Graphics:
news_garch = newsimpact(ftse_garch_fit)
plot(news_garch$zx, news_garch$zy, ylab = news_garch$yexpr, 
     xlab = news_garch$xexpr, main = "News Impact Curve")
# graph shows symmetric curve meaning positive and negative news have similar impact

# Forecast the volatility for next 20 days:

ftse_garch_f = ugarchforecast(ftse_garch_fit, n.ahead = 20)
ftse_garch_f

# For different plots:
plot(ftse_garch_fit)