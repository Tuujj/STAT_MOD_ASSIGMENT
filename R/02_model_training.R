# Setup
library(lmtest)
library(sandwich)
library(here)

# complete case analysis as agreed in the protocol: drop residents with any missing value, done here because you can change vars easily
train <- readRDS(here("R", "train.rds"))
nrow(train)


# Complete cases
# outcome + the 5 covariates from our protocol
vars <- c("Demqol_staff", "visit", "agecat", "marital3cat",
          "npi_symptoms_0", "chc_04")
train_cc <- train[complete.cases(train[, vars]), ]
nrow(train_cc)


# Crude model
# first look at the data: QOL per visit group
boxplot(Demqol_staff ~ visit, data = train_cc,
        xlab = "Family carer visits per month",
        ylab = "Staff DEMQOL at 8 months")

#simple regression with only visits (protocol: simple model, 1 covariate)
#summary + confint give the beta, 95% CI and p-value we need in the report
m_crude <- lm(Demqol_staff ~ visit, data = train_cc)
summary(m_crude)
confint(m_crude)



# Main-effects model
# multivariable model with all 5 covariates
# drop1 does an F-test per covariate
m_main <- lm(Demqol_staff ~ visit + agecat + marital3cat + npi_symptoms_0 + chc_04,
             data = train_cc)
summary(m_main)
confint(m_main)
drop1(m_main, test = "F")



# crude vs adjusted: each column is the effect of a visit group vs "no visits",
# once raw and once holding the other covariates constant.
# if the numbers differ, the groups were not comparable to begin with => confounding
round(cbind(crude = coef(m_crude)[2:5], adjusted = coef(m_main)[2:5]), 2)

#confounder check
# add the covariates one at a time to the crude model
round(cbind(
  crude     = coef(m_crude)[2:5],
  plus_age  = coef(lm(Demqol_staff ~ visit + agecat,         data = train_cc))[2:5],
  plus_mar  = coef(lm(Demqol_staff ~ visit + marital3cat,    data = train_cc))[2:5],
  plus_npi  = coef(lm(Demqol_staff ~ visit + npi_symptoms_0, data = train_cc))[2:5],
  plus_spec = coef(lm(Demqol_staff ~ visit + chc_04,         data = train_cc))[2:5]
), 2)

# 3 marital groups vs married yes/no as main effect:
# collapsing loses most of the confounding correction (single vs widowed matters),
# so the main effect keeps 3 groups
m_mar2 <- lm(Demqol_staff ~ visit + married + agecat + npi_symptoms_0 + chc_04,
             data = train_cc)
round(cbind(crude          = coef(m_crude)[2:5],
            three_groups   = coef(m_main)[2:5],
            married_yes_no = coef(m_mar2)[2:5]), 2)



# Interaction model
# First attempt: visit * marital3cat (3 groups, 8 interaction terms)
m_int3 <- lm(Demqol_staff ~ visit * marital3cat + agecat + npi_symptoms_0 + chc_04,
             data = train_cc)
anova(m_main, m_int3)

# Final interaction: visit * married (yes/no, 4 interaction terms)
# question: do visits act differently when the visitor can be a partner?
# for that only partner vs no partner matters, so single + widowed together.
# married + single together = the 3 marital groups (widowed = both 0),
# so the main effect still has 3 groups and the confounding correction stays.
m_int <- lm(Demqol_staff ~ visit * married + single + agecat + npi_symptoms_0 + chc_04,
            data = train_cc)
anova(m_main, m_int)



# Final model
m_final <- m_int
summary(m_final)
confint(m_final)






# Assumption checks
# independence: one row per resident, cross-sectional => assumed

# residuals vs fitted: scatter around 0 good, funnel or curve bad
rs <- rstudent(m_final)
plot(fitted(m_final), rs,
     xlab = "Fitted Demqol_staff", ylab = "Studentized residuals")
abline(h = 0, lty = 2)

# H0: constant variance
bptest(m_final)

# BP p < 0.05 => report the robust (HC1) SEs instead, betas unchanged
coeftest(m_final, vcov = vcovHC(m_final, type = "HC1"))

# normality: points close to the line
qqnorm(rs); qqline(rs, lty = 2)

# linearity of npi_symptoms_0, the only numeric covariate
termplot(m_final, partial.resid = TRUE, terms = "npi_symptoms_0")

# Outliers and influential points
# outlier = big residual, leverage = unusual covariates, influential = both

# studentized residuals beyond +/- 3
rs[abs(rs) > 3]

# leverage, compare with 2 * average
h <- hatvalues(m_final)
2 * mean(h)
sort(h, decreasing = TRUE)[1:5]

# Cook's distance, compare with 1 (4/n is the strict version)
cd <- cooks.distance(m_final)
plot(cd, type = "h", ylab = "Cook's distance")
round(sort(cd, decreasing = TRUE)[1:5], 3)
sum(cd > 4 / nobs(m_final))

# do they matter? refit without the worst point and compare the visit effects
i_max <- which.max(cd)
m_no <- update(m_final, data = train_cc[-i_max, ])
round(cbind(all = coef(m_final)[2:5], drop_one = coef(m_no)[2:5]), 2)


# Test data
# Hold-out set (20%): same cleaning and same model
test <- readRDS(here("R", "test.rds"))
test_cc <- test[complete.cases(test[, vars]), ]
test_cc$marital3cat <- relevel(test_cc$marital3cat, ref = "widowed")

m_test <- update(m_final, data = test_cc)
round(cbind(train = coef(m_final), test = coef(m_test)), 2)
round(cbind(train = summary(m_final)$coefficients[, 2],
            test  = summary(m_test)$coefficients[, 2]), 2)

pred <- predict(m_final, newdata = test_cc)
c(RMSE = sqrt(mean((test_cc$Demqol_staff - pred)^2)),
  R2_test = cor(test_cc$Demqol_staff, pred)^2)

# Results
s <- summary(m_final)
results <- list(
  model = m_final,
  coefs = cbind(s$coefficients, confint(m_final)),   # beta, SE, t, p, 95% CI
  fit   = c(n = nobs(m_final), R2 = s$r.squared, adjR2 = s$adj.r.squared,
            sigma = s$sigma, s$fstatistic)
)

saveRDS(m_final, here("R", "m_final.rds"))
saveRDS(results, here("R", "results.rds"))
