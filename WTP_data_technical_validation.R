#######################################
## Technical validation of WTP data
#######################################

packages<-c("tidyverse", "lme4")

#Install packages
#install.packages(packages)

#require packages
lapply(packages,require,character.only=TRUE)

## Load WTP data
WTP_data <- readRDS("WTP_data.rds")

## Subset of WTP values that are negative or zero
subset_check_negative <- WTP_data[which(WTP_data$WTP_USD2024_PPP <= 0),]

## Remove negative and zero WTP values, as their log is undefined
WTP_data <- WTP_data[which(!is.na(WTP_data$WTP_USD2024_PPP)),]
WTP_data <- WTP_data[which(WTP_data$WTP_USD2024_PPP > 0),]

## Log-transform variables
WTP_data$WTP_USD2024_PPP <- log10(WTP_data$WTP_USD2024_PPP)
WTP_data$GDP_USD2024 <- log10(WTP_data$GDP_USD2024)
WTP_data$BM_g <- log10(WTP_data$BM_g)

## Fit linear mixed effect model in which WTP is a function of body mass
Model_BM <- lmer(WTP_USD2024_PPP ~ BM_g + (1|Species) + (1|Study_ID), data = WTP_data, REML = TRUE)

## Perform bootstrapping to calculate confidence intervals of predictions for each WTP value
set.seed(1)
boot_res_BM <- bootMer(Model_BM, nsim = 10^4, function(x){predict(x, newdata = WTP_data)})
WTP_data$WTP_BM_lwr <- apply(boot_res_BM$t, 2, FUN = function(x){quantile(x, 0.025)})
WTP_data$WTP_BM_upr <- apply(boot_res_BM$t, 2, FUN = function(x){quantile(x, 0.975)})

## Fit linear mixed effect model in which WTP is a function of GDP per capita
Model_GDP <- lmer(WTP_USD2024_PPP ~ GDP_USD2024 + (1|Species) + (1|Study_ID), data = WTP_data, REML = TRUE)

## Perform bootstrapping to calculate confidence intervals of predictions for each WTP value
set.seed(1)
boot_res_GDP <- bootMer(Model_GDP, nsim = 10^4, function(x){predict(x, newdata = WTP_data)})
WTP_data$WTP_GDP_lwr <- apply(boot_res_GDP$t, 2, FUN = function(x){quantile(x, 0.025)})
WTP_data$WTP_GDP_upr <- apply(boot_res_GDP$t, 2, FUN = function(x){quantile(x, 0.975)})

## Which WTP values are outside the confidence intervals of the predictions
subset_check_outlier <- WTP_data[which(WTP_data$WTP_USD2024_PPP < WTP_data$WTP_BM_lwr | WTP_data$WTP_USD2024_PPP < WTP_data$WTP_GDP_lwr | WTP_data$WTP_USD2024_PPP > WTP_data$WTP_BM_upr | WTP_data$WTP_USD2024_PPP > WTP_data$WTP_GDP_upr),]


