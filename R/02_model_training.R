# Setup
library(lmtest)
library(sandwich)
library(here)
library(car)       # vif(); install once with install.packages("car")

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

# Previous version: visit * married (4 interaction terms), dropped because of a tiny cell.
# Only 4 residents in train_cc are married with no visits. That cell alone fixes the
# 'married' main effect, and every visit:married term is compared against it, so all
# 4 interaction terms just mirrored those 4 people (married = -9.6, interactions = +9 to +12,
# leverage ~0.26, all signs flipped in the test set). Protocol: cells < 6 obs are collapsed.
#
# Final interaction: visit_num x married (1 interaction term)
# question: do visits act differently when the visitor can be a partner?
# - main effects: visit stays categorical (5 groups) and marital3cat keeps all 3 groups,
#   so the confounding correction from the main-effects model stays the same.
# - interaction: only partner vs no partner matters here, so married (1) vs
#   widowed + single together (0), using visits as a score 0-4.
# - visit_num:married = extra change in DEMQOL per step up in visit category for
#   married residents, compared with non-married residents. 
# Assumes this difference grows evenly per visit category.
train_cc$visit_num <- as.numeric(train_cc$visit) - 1   # none=0, <=4.5=1, ..., >=13.5=4
m_int <- lm(Demqol_staff ~ visit + marital3cat + visit_num:married +
              agecat + npi_symptoms_0 + chc_04, data = train_cc)
anova(m_main, m_int)



# Final model
m_final <- m_int
summary(m_final)
confint(m_final)






# Assumption checks
# independence: one row per resident, but residents are nested in care homes
# => not fully independent, handled with cluster-robust SEs below

# residuals vs fitted: scatter around 0 good, funnel or curve bad
rs <- rstudent(m_final)
plot(fitted(m_final), rs,
     xlab = "Fitted Demqol_staff", ylab = "Studentized residuals")
abline(h = 0, lty = 2)

# H0: constant variance
bptest(m_final)

# BP p < 0.05 => robust SEs needed, betas unchanged.
# Residents are also nested in care homes (center_id), so they are not independent.
# Cluster-robust SEs (by care home) handle both unequal variance and clustering.
V_cl <- vcovCL(m_final, cluster = ~ center_id)
coeftest(m_final, vcov = V_cl)
coefci(m_final, vcov = V_cl)   # 95% CI with the cluster-robust SEs

# how strong is the clustering? intra-class correlation (ICC) of the residuals:
# share of the leftover variation that lies between care homes (one-way ANOVA estimator)
a_icc <- anova(lm(resid(m_final) ~ factor(train_cc$center_id)))
k_icc <- mean(table(train_cc$center_id))                 # average residents per home
icc <- (a_icc[1, 3] - a_icc[2, 3]) / (a_icc[1, 3] + (k_icc - 1) * a_icc[2, 3])
c(ICC = icc, homes = length(unique(train_cc$center_id)), avg_per_home = k_icc)

# normality: points close to the line
qqnorm(rs); qqline(rs, lty = 2)

# linearity of npi_symptoms_0, the only numeric covariate
termplot(m_final, partial.resid = TRUE, terms = "npi_symptoms_0")

# multicollinearity: (generalized) VIF on the main-effects model.
# for factors use GVIF^(1/(2*Df)), comparable to sqrt(VIF); > sqrt(5) ~ 2.2 is a concern.
# not on m_final: an interaction is correlated with its own main effects by construction
vif(m_main)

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

# DFBETAS: how much one resident shifts each coefficient (in SE units), cut-off 2/sqrt(n).
# we look at the coefficients of interest: the visit effects and the interaction
dfb <- dfbetas(m_final)
key <- c(grep("^visit", colnames(dfb), value = TRUE))
cut_dfb <- 2 / sqrt(nobs(m_final))
cut_dfb
colSums(abs(dfb[, key]) > cut_dfb)        # number of flagged residents per coefficient
round(apply(abs(dfb[, key]), 2, max), 2)  # largest shift per coefficient

# refit without all residents flagged on any key coefficient; do the conclusions change?
flag_dfb <- rowSums(abs(dfb[, key]) > cut_dfb) > 0
sum(flag_dfb)
m_no_dfb <- update(m_final, data = train_cc[!flag_dfb, ])
round(cbind(all = coef(m_final)[key], without_flagged = coef(m_no_dfb)[key]), 2)


# Test data
# Hold-out set (20%): same cleaning and same model
test <- readRDS(here("R", "test.rds"))
test_cc <- test[complete.cases(test[, vars]), ]
test_cc$marital3cat <- relevel(test_cc$marital3cat, ref = "widowed")
test_cc$visit_num <- as.numeric(test_cc$visit) - 1   # same visit score as in train_cc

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
  coefs    = cbind(s$coefficients, confint(m_final)),          # model-based: beta, SE, t, p, 95% CI
  coefs_cl = cbind(ct_cl[, 1:4], coefci(m_final, vcov = V_cl)), # cluster-robust (use these in the report)
  fit      = c(n = nobs(m_final), R2 = s$r.squared, adjR2 = s$adj.r.squared,
               sigma = s$sigma, s$fstatistic, ICC = icc),
  test     = c(n = nrow(test_cc),
               RMSE = sqrt(mean((test_cc$Demqol_staff - pred)^2)),
               R2_test = cor(test_cc$Demqol_staff, pred)^2)
)

saveRDS(m_final, here("R", "m_final.rds"))
saveRDS(results, here("R", "results.rds"))
