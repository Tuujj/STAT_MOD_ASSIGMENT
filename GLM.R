# Setup
library(lmtest)
library(car)   
library(sandwich)
library(here)
library(data.table)
library(arm)
library(DHARMa)
library(splines)

train <- readRDS(here("R", "train.rds"))

# Complete cases
vars <- c("Demqol_staff", "visit", "agecat", "marital3cat",
          "npi_symptoms_0", "chc_04")

train_cc <- train[complete.cases(train[, vars]), ]

# Compute the median from the training set (used as cutoff)
med <- median(train_cc$Demqol_staff)

# Construct the data table with binary variable 
train_bin <- data.table(train_cc)

train_bin[, Demqol_staff := as.numeric(Demqol_staff >= med)] 

train_bin$Demqol_staff



# Crude model (simple regression with only visits as variable)
m_crude <- glm(Demqol_staff ~ visit, data = train_bin, family=binomial)

# Summary + confint give the beta, 95% CI and p-value we need in the report
summary(m_crude) # Uses Wald-test (valid for large sample)
confint(m_crude) # Uses profile Likelihood intervals

# Odds ratios (OR) are the more relevant quantity
exp(cbind(OR = coef(m_crude), confint(m_crude)))



# Main-effects model (all 5 covariates)
m_main <- glm(Demqol_staff ~ visit + agecat + marital3cat + npi_symptoms_0 + chc_04,
              data = train_bin, family=binomial)
summary(m_main)
confint(m_main)
exp(cbind(OR = coef(m_main), confint(m_main)))

# Drop1 does an Chi-square test per covariate (= LRT)
drop1(m_main, test = "Chisq")



# Crude vs adjusted: each column is the effect of a visit group vs "no visits",
# Once raw and once holding the other covariates constant.
# If the numbers differ => confounding
round(cbind(crude = coef(m_crude)[2:5], adjusted = coef(m_main)[2:5]), 2)

# Confounder check
# Add the covariates one at a time to the crude model
round(cbind(
  crude     = coef(m_crude)[2:5],
  plus_age  = coef(glm(Demqol_staff ~ visit + agecat,         family = binomial, data = train_bin))[2:5],
  plus_mar  = coef(glm(Demqol_staff ~ visit + marital3cat,    family = binomial, data = train_bin))[2:5],
  plus_npi  = coef(glm(Demqol_staff ~ visit + npi_symptoms_0, family = binomial, data = train_bin))[2:5],
  plus_spec = coef(glm(Demqol_staff ~ visit + chc_04,         family = binomial, data = train_bin))[2:5]
), 2)



# Interaction model
# Same final interaction as the linear model (02_model_training.R):
# visit * married (yes/no, 4 interaction terms); 
train_bin$visit_num <- as.numeric(train_bin$visit) - 1   # none=0, <=4.5=1, ..., >=13.5=4

m_int <- glm(Demqol_staff ~ visit + marital3cat + visit_num:married +
               agecat + npi_symptoms_0 + chc_04, data = train_bin, family=binomial)


# Compare main model and interaction model
anova(m_main, m_int, test = "Chisq")



# Final model
m_final <- m_int
summary(m_final)
confint(m_final)



# Assumption checks
# Independence: one row per resident, but residents are nested in care homes
# => not fully independent, handled with cluster-robust SEs below

#RESIDUALS
# Residuals vs fitted: scatter around 0 good, funnel or curve bad
# Observations are grouped, we plot the average residue per bin
# Bins => otherwise the pints will lay on two tracks (- p AND 1 - p)
# Gray lines => +- 2 . SE_b 
# SE_b = \sqrt(\frac{p_b . (1 - p_b)}{n_b})
# SE_b = SE from the average residue in bin b
# p_b = average predicted chance in bin b
# n_b = number of observations in the bin
rs <- rstudent(m_final, type = "response")
binnedplot(fitted(m_final), rs,
     xlab = "Fitted Demqol_staff", ylab = "Studentized residuals")

# Pearson dispersion estimate (should be ~1)
sum(residuals(m_final, type = "pearson")^2) / df.residual(m_final)


# CLUSTERING 
V_cl <- vcovCL(m_final, cluster = ~ center_id)
coeftest(m_final, vcov = V_cl)
coefci(m_final, vcov = V_cl)   # 95% CI with the cluster-robust SEs

# How strong is the clustering? intra-class correlation (ICC) of the residuals:
# Share of the leftover variation that lies between care homes 
a_icc <- anova(glm(resid(m_final) ~ factor(train_bin$center_id)))
k_icc <- mean(table(train_bin$center_id))                 # average residents per home
icc <- (a_icc[1, 3] - a_icc[2, 3]) / (a_icc[1, 3] + (k_icc - 1) * a_icc[2, 3])
c(ICC = icc, homes = length(unique(train_bin$center_id)), avg_per_home = k_icc)


# LINEARITY  of NPI
# p-value is too small => no strong evidence for linearity 
m_spl <- update(m_final, . ~ . - npi_symptoms_0 + ns(npi_symptoms_0, 3))
anova(m_final, m_spl, test = "Chisq")

termplot(m_spl, term = "ns(npi_symptoms_0, 3)", se = TRUE)

# MULTICOLLINEARITY
# (generalized) VIF on the main-effects model.
# Not on m_final => interaction is correlated with its own main effects
vif(m_main)


# INFLUENTIAL POINTS
# Studentized residuals beyond +/- 3
# Show unexpected outcomes, it does not need to be an influencial point
rs[abs(rs) > 3]

# Leverage, compare with 2 * average
h <- hatvalues(m_final)
2 * mean(h)
sort(h, decreasing = TRUE)[1:5]

# Cook's distance, compare with 4/N
cd <- cooks.distance(m_final)
plot(cd, type = "h", ylab = "Cook's distance")
round(sort(cd, decreasing = TRUE)[1:5], 3)
sum(cd > 4 / nobs(m_final))

# Do they matter? refit without the worst point and compare the visit effects
i_max <- which.max(cd)
m_no <- update(m_final, data = train_bin[-i_max, ])
round(cbind(all = coef(m_final)[2:5], drop_one = coef(m_no)[2:5]), 2)

# Influencial homes
homes <- unique(train_bin$center_id)
est <- t(sapply(homes, function(h) {
  m_h <- update(m_final, data = train_bin[center_id != h])
  coef(m_h)[2:5]
}))
apply(est, 2, range) # Maximal change in coefficients


# DFBETAS: how much one resident shifts each coefficient
# Coefficients of interest: the visit effects and the interaction
dfb <- dfbetas(m_final)
key <- c(grep("^visit", colnames(dfb), value = TRUE))
cut_dfb <- 2 / sqrt(nobs(m_final))
cut_dfb
colSums(abs(dfb[, key]) > cut_dfb)        # number of flagged residents per coefficient
round(apply(abs(dfb[, key]), 2, max), 2)  # largest shift per coefficient

# Refit without all residents flagged on any key coefficient
flag_dfb <- rowSums(abs(dfb[, key]) > cut_dfb) > 0
sum(flag_dfb)
m_no_dfb <- update(m_final, data = train_bin[!flag_dfb, ])
round(cbind(all = coef(m_final)[key], without_flagged = coef(m_no_dfb)[key]), 2)


# TEST DATA
# Hold-out set (20%): same cleaning and same model
test <- readRDS(here("R", "test.rds"))
test_cc <- test[complete.cases(test[, vars]), ]

# Construct the data table with binary variable 
test_bin <- data.table(test_cc)
test_bin[, Demqol_staff := as.numeric(Demqol_staff >= med)] 
test_bin$Demqol_staff

# Making widowed the reference level
test_cc$marital3cat <- relevel(test_cc$marital3cat, ref = "widowed")

# Putting scores to the number of visits
test_bin$visit_num <- as.numeric(test_bin$visit) - 1   # same visit score as in train_cc

# Test
m_test <- update(m_final, data = test_bin) # Refitting (now to the test data)
# Coefficients (original vs on test data)
round(cbind(train = coef(m_final), test = coef(m_test)), 2)
# SDs
round(cbind(train = summary(m_final)$coefficients[, 2],
            test  = summary(m_test)$coefficients[, 2]), 2)

# Correlation and error with predicted values
pred <- predict(m_final, newdata = test_bin, type="response")

class(m_final)
family(m_final)

c(RMSE = sqrt(mean((test_bin$Demqol_staff - pred)^2)),
  R2_test = cor(test_bin$Demqol_staff, pred)^2)

# Results
s <- summary(m_final)
ct_cl <- coeftest(m_final, vcov = V_cl)
results <- list(
  model    = m_final,
  coefs    = cbind(s$coefficients, confint(m_final)),          # model-based: beta, SE, t, p, 95% CI
  coefs_cl = cbind(ct_cl[, 1:4], coefci(m_final, vcov = V_cl)), # cluster-robust (use these in the report)
  fit      = c(n = nobs(m_final), R2 = s$r.squared, adjR2 = s$adj.r.squared,
               sigma = s$sigma, s$fstatistic, ICC = icc),
  test     = c(n = nrow(test_cc),
               RMSE = sqrt(mean((test_cc$Demqol_staff - pred)^2)),
               R2_test = cor(test_cc$Demqol_staff, pred)^2)
)

saveRDS(m_final, here("R", "m_final_glm.rds"))
saveRDS(results, here("R", "results_glm.rds"))

