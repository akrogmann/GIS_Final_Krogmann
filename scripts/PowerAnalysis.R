#install.packages("unmarked")
library(unmarked)
library(tidyverse)



data(crossbill)
crossbill
head(crossbill)

data(crossbill)
str(crossbill)
glimpse(crossbill)

set.seed(123)
M <- 400                  # number of sites
J <- 2                    # number of occasions
y <- matrix(NA, M, J)     # blank y matrix
ox <- rnorm(M)          # site covariate
ox_bounded <- ox[ox >= 0 & ox <= 7]
plot(ox_bounded)

#install.library("truncnorm")
library(truncnorm)






umf <- unmarkedFrameOccu(y = y, siteCovs = data.frame(elev=elev))
head(umf)

powerAnalysis(umf, model = occu, formula = ~1~elev)
plogis(0)

ef <- list(state = c(0, -0.4), det = 0)

pa400 <- powerAnalysis(umf, model = occu, formula = ~1~elev, effects = ef)
pa400







plot(rnorm(n = 100, mean = 5, sd = 1))

plot(rpois(n = 100, lambda = 3))

vignette(package = "unmarked")

umf <- unmarkedFrameOccu(y=crossbill[,11:13], 
                         siteCovs=data.frame(elev=scale(crossbill$ele)))
(mod <- occu(~1~elev, umf))
##################################################################################
#My power analysis

set.seed(123)
M <- 100                  # number of sites
J <- 3                    # number of occasions
y <- matrix(NA, M, J)     # blank y matrix
oxy <- rtruncnorm(n = 100, a = 0, b = 7, mean = 4, sd = 1)
plot(oxy)
mean(oxy)

umf <- unmarkedFrameOccu(y = y, siteCovs = data.frame(oxy=oxy))
head(umf)

powerAnalysis(umf, model = occu, formula = ~1~oxy)
plogis(1)

ef <- list(state = c(0, 1), det = 0)

pa400 <- powerAnalysis(umf, model = occu, formula = ~1~oxy, effects = ef)
pa400

# 2. Provide the effects list using logit-scale coefficients
intercept_occupancy <- 0      # logit(0.50 probability) = 0
slope     <- 0.896   # The effect size we want to test
intercept_detection <- 2    # logit(0.55 probability) = 0.2

ef <- list(
  state = c("(Intercept)" = intercept_occupancy, "oxy" = slope),
  det   = c("(Intercept)" = intercept_detection)
)

qlogis(0.8)-qlogis(0.2)

summary(pa400)
###########################################################################


################################################################################

# Step 1: start
library(unmarked)
set.seed(123)

n_visits <- 2
# Fix: Correct double-tilde formula syntax (~ detection ~ occupancy)
design_formula <- ~ 1 ~ do

# Define effect sizes (log-odds scale)
ef <- list(
  state = c("(Intercept)" = -2.197, "do" = 0.675), 
  det   = c("(Intercept)" = 2.197)
)

# Scenarios to test
site_scenarios <- c(20, 40, 60, 80, 100)
power_results  <- numeric(length(site_scenarios))

# Step 2: Loop through scenarios efficiently
for(i in seq_along(site_scenarios)) {
  n_sites <- site_scenarios[i]
  # Generate dummy frame with simulated site covariate (Dissolved Oxygen)
  umf <- unmarkedFrameOccu(
    y = matrix(0, nrow = n_sites, ncol = n_visits),
    siteCovs = data.frame(do = rnorm(n_sites, mean = 5, sd = 1.5))
  )
  # Run power analysis (Increase nsim to 100+ for final publication)
  pa <- powerAnalysis(umf, model = occu, formula = design_formula, effects = ef, nsim = 200)
  pa_sum <- summary(pa)
  # Extract power for the "do" covariate
  power_results[i] <- pa_sum[pa_sum$Parameter == "do", "Power"]
}

# Step 3: Plot the Power Curve
plot(site_scenarios, power_results, type = "b", pch = 19, col = "darkblue",
     xlab = "Number of Sites", ylab = "Statistical Power", 
     main = "Oyster Study Power Curve", ylim = c(0, 1))

# Add 80% power target threshold
abline(h = 0.80, col = "red", lty = 2)
#########################################################
