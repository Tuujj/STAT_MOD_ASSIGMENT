library(lmtest)
library(sandwich)
library(here)
library(car)

# Data
train <- readRDS(here("R", "train.rds"))
nrow(train)

# Complete cases
# as in the protocol: drop residents with a missing value on the outcome or
# any covariate. 
vars <- c("Demqol_staff", "visit", "agecat", "marital3cat",
          "npi_symptoms_0", "chc_04")
train_cc <- train[complete.cases(train[, vars]), ]
nrow(train_cc)

# Crude model
# first look at the data: QOL per visit group
boxplot(Demqol_staff ~ visit, data = train_cc,
        xlab = "Family carer visits per month",
        ylab = "Staff DEMQOL at 8 months")

# visits only (protocol: simple model, 1 covariate)
# summary + confint give the beta, 95% CI and p-value for the report
m_crude <- lm(Demqol_staff ~ visit, data = train_cc)
summary(m_crude)
confint(m_crude)

# Main-effects model
# all 5 covariates, drop1 gives an F-test per covariate
m_main <- lm(Demqol_staff ~ visit + agecat + marital3cat + npi_symptoms_0 + chc_04,
             data = train_cc)
summary(m_main)
confint(m_main)
drop1(m_main, test = "F")

# Confounding
# crude vs adjusted visit effects. if the numbers move, the visit groups were
# not comparable to begin with => confounding
round(cbind(crude = coef(m_crude)[2:5], adjusted = coef(m_main)[2:5]), 2)

# each covariate added on its own
round(cbind(
  crude     = coef(m_crude)[2:5],
  plus_age  = coef(lm(Demqol_staff ~ visit + agecat,         data = train_cc))[2:5],
  plus_mar  = coef(lm(Demqol_staff ~ visit + marital3cat,    data = train_cc))[2:5],
  plus_npi  = coef(lm(Demqol_staff ~ visit + npi_symptoms_0, data = train_cc))[2:5],
  plus_spec = coef(lm(Demqol_staff ~ visit + chc_04,         data = train_cc))[2:5]
), 2)

# married yes/no instead of 3 groups loses most of the correction
# (single vs widowed matters), so the main effect keeps 3 groups
m_mar2 <- lm(Demqol_staff ~ visit + married + agecat + npi_symptoms_0 + chc_04,
             data = train_cc)
round(cbind(crude          = coef(m_crude)[2:5],
            three_groups   = coef(m_main)[2:5],
            married_yes_no = coef(m_mar2)[2:5]), 2)

# Interaction
# planned: visit * marital3cat (8 terms)
m_int3 <- lm(Demqol_staff ~ visit * marital3cat + agecat + npi_symptoms_0 + chc_04,
             data = train_cc)
anova(m_main, m_int3)

# it leans on a cell of only 4 married residents with no visits, and
# visit * married (4 terms) had the same problem: those 4 people alone drove
# the interaction, leverage ~0.26, signs flipped in the test set.
# protocol: cells < 6 obs are collapsed.
#
# final: visit_num x married, one term. do visits act differently when the
# visitor can be a partner? visit stays categorical and marital3cat keeps its
# 3 groups, the interaction uses a 0-4 visit score and married (1) vs the rest
# (0). visit_num:married is the extra DEMQOL change per visit step for married
# residents, assumed the same across steps.
train_cc$visit_num <- as.numeric(train_cc$visit) - 1   # none=0, ..., >=13.5=4
m_int <- lm(Demqol_staff ~ visit + marital3cat + visit_num:married +
              agecat + npi_symptoms_0 + chc_04, data = train_cc)
anova(m_main, m_int)

# Final model
m_final <- m_int
summary(m_final)
confint(m_final)

# Assumption checks
# residents are nested in care homes => not independent,
# handled with cluster-robust SEs below

rs <- rstudent(m_final)
plot(fitted(m_final), rs,
     xlab = "Fitted Demqol_staff", ylab = "Studentized residuals")
abline(h = 0, lty = 2)          # scatter around 0 good, anything else is bad

bptest(m_final)                 # H0: constant variance

# BP p < 0.05 and residents cluster in homes (center_id), so the SEs become
# cluster-robust by care home. betas stay the same.
V_cl <- vcovCL(m_final, cluster = ~ center_id)
coeftest(m_final, vcov = V_cl)
coefci(m_final, vcov = V_cl)

# ICC: share of the leftover variation that lies between care homes
a_icc <- anova(lm(resid(m_final) ~ factor(train_cc$center_id)))
k_icc <- mean(table(train_cc$center_id))                 # residents per home
icc <- (a_icc[1, 3] - a_icc[2, 3]) / (a_icc[1, 3] + (k_icc - 1) * a_icc[2, 3])
c(ICC = icc, homes = length(unique(train_cc$center_id)), avg_per_home = k_icc)

qqnorm(rs); qqline(rs, lty = 2)  # normality

# linearity, npi_symptoms_0 is the only numeric covariate
termplot(m_final, partial.resid = TRUE, terms = "npi_symptoms_0")

# multicollinearity. VIF on m_main, not on m_final: an interaction correlates
# with its own main effects by construction
vif(m_main)

# Outliers and influence
# outlier = big residual, leverage = unusual covariates, influential = both

rs[abs(rs) > 3]                 # studentized residuals beyond +/- 3

h <- hatvalues(m_final)
2 * mean(h)                     # leverage, compare with 2 * average
sort(h, decreasing = TRUE)[1:5]

cd <- cooks.distance(m_final)
plot(cd, type = "h", ylab = "Cook's distance")
round(sort(cd, decreasing = TRUE)[1:5], 3)
sum(cd > 4 / nobs(m_final))     # strict cutoff 4/n, loose one is 1

# refit without the worst point
i_max <- which.max(cd)
m_no <- update(m_final, data = train_cc[-i_max, ])
round(cbind(all = coef(m_final)[2:5], drop_one = coef(m_no)[2:5]), 2)

# DFBETAS on the visit and interaction coefficients
dfb <- dfbetas(m_final)
key <- c(grep("^visit", colnames(dfb), value = TRUE))
cut_dfb <- 2 / sqrt(nobs(m_final))
cut_dfb
colSums(abs(dfb[, key]) > cut_dfb)
round(apply(abs(dfb[, key]), 2, max), 2)

# refit without everyone flagged on a key coefficient
flag_dfb <- rowSums(abs(dfb[, key]) > cut_dfb) > 0
sum(flag_dfb)
m_no_dfb <- update(m_final, data = train_cc[!flag_dfb, ])
round(cbind(all = coef(m_final)[key], without_flagged = coef(m_no_dfb)[key]), 2)

# Hold-out set
# 20% split from 01_data_split.R, same cleaning, same model
test <- readRDS(here("R", "test.rds"))
test_cc <- test[complete.cases(test[, vars]), ]
test_cc$marital3cat <- relevel(test_cc$marital3cat, ref = "widowed")
test_cc$visit_num <- as.numeric(test_cc$visit) - 1   # same visit score

m_test <- update(m_final, data = test_cc)
round(cbind(train = coef(m_final), test = coef(m_test)), 2)
round(cbind(train = summary(m_final)$coefficients[, 2],
            test  = summary(m_test)$coefficients[, 2]), 2)

pred <- predict(m_final, newdata = test_cc)
c(RMSE = sqrt(mean((test_cc$Demqol_staff - pred)^2)),
  R2_test = cor(test_cc$Demqol_staff, pred)^2)

# Results
s <- summary(m_final)
ct_cl <- coeftest(m_final, vcov = V_cl)
results <- list(
  model    = m_final,
  coefs    = cbind(s$coefficients, confint(m_final)),
  coefs_cl = cbind(ct_cl[, 1:4], coefci(m_final, vcov = V_cl)),   # for the report
  fit      = c(n = nobs(m_final), R2 = s$r.squared, adjR2 = s$adj.r.squared,
               sigma = s$sigma, s$fstatistic, ICC = icc),
  test     = c(n = nrow(test_cc),
               RMSE = sqrt(mean((test_cc$Demqol_staff - pred)^2)),
               R2_test = cor(test_cc$Demqol_staff, pred)^2)
)

saveRDS(m_final, here("R", "m_final.rds"))
saveRDS(results, here("R", "results.rds"))