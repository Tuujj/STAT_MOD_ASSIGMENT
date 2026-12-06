library(lmtest)
library(sandwich)
library(here)
library(car)

# Data: complete cases on outcome and covariates (protocol)
vars <- c("Demqol_staff", "visit", "agecat", "marital3cat",
          "npi_symptoms_0", "chc_04")
train <- readRDS(here("R", "train.rds"))
train_cc <- train[complete.cases(train[, vars]), ]

# Crude model: visits only
m_crude <- lm(Demqol_staff ~ visit, data = train_cc)
summary(m_crude)
confint(m_crude)

# Main-effects model: all 5 covariates, F-test per covariate
m_main <- lm(Demqol_staff ~ visit + agecat + marital3cat + npi_symptoms_0 + chc_04,
             data = train_cc)
summary(m_main)
confint(m_main)
drop1(m_main, test = "F")

# Confounding: visit effects when each covariate is added on its own.
# If they move away from crude, the visit groups were not comparable.
covs <- c("agecat", "marital3cat", "npi_symptoms_0", "chc_04")
round(cbind(crude = coef(m_crude)[2:5],
            sapply(covs, \(v) coef(lm(reformulate(c("visit", v), "Demqol_staff"),
                                      data = train_cc))[2:5]),
            adjusted = coef(m_main)[2:5]), 2)

# married yes/no instead of 3 groups loses most of the correction
# (single vs widowed matters), so the main effect keeps 3 groups
m_mar2 <- update(m_main, . ~ . - marital3cat + married)
round(cbind(three_groups = coef(m_main)[2:5], married_yes_no = coef(m_mar2)[2:5]), 2)

# Interaction
# Planned: visit * marital3cat (8 terms)
m_int3 <- lm(Demqol_staff ~ visit * marital3cat + agecat + npi_symptoms_0 + chc_04,
             data = train_cc)
anova(m_main, m_int3)

# Rejected: it rests on a cell of 4 married residents with no visits
# (protocol collapses cells < 6). visit * married had the same problem: those
# 4 drove it (married -9.6, interactions +9 to +12, leverage ~0.26).
# Final: one term, visit_num (0-4 visit score) x married. It is the extra
# DEMQOL change per visit step for married residents.
train_cc$visit_num <- as.numeric(train_cc$visit) - 1
m_int <- lm(Demqol_staff ~ visit + marital3cat + visit_num:married +
              agecat + npi_symptoms_0 + chc_04, data = train_cc)
anova(m_main, m_int)

# Final model
m_final <- m_int
s <- summary(m_final)
s
s$sigma^2
confint(m_final)

# Assumptions
rs <- rstudent(m_final)
plot(fitted(m_final), rs, xlab = "Fitted Demqol_staff", ylab = "Studentized residuals")
abline(h = 0, lty = 2)
qqnorm(rs); qqline(rs, lty = 2)
termplot(m_final, partial.resid = TRUE, terms = "npi_symptoms_0")  # only numeric covariate
vif(m_main)  # not m_final: an interaction correlates with its own main effects

# Heteroscedasticity (BP p < 0.05) and residents nested in care homes:
# cluster-robust SEs by center_id. Betas stay the same.
bptest(m_final)
V_cl <- vcovCL(m_final, cluster = ~ center_id)
ct_cl <- coeftest(m_final, vcov = V_cl)
ct_cl
ci_cl <- coefci(m_final, vcov = V_cl)
ci_cl

# ICC: share of residual variance between care homes
a_icc <- anova(lm(resid(m_final) ~ factor(train_cc$center_id)))
k_icc <- mean(table(train_cc$center_id))
icc <- (a_icc[1, 3] - a_icc[2, 3]) / (a_icc[1, 3] + (k_icc - 1) * a_icc[2, 3])
c(ICC = icc, homes = length(unique(train_cc$center_id)), avg_per_home = k_icc)

# Outliers and influence
rs[abs(rs) > 3]
h <- hatvalues(m_final)
c(cutoff = 2 * mean(h), sort(h, decreasing = TRUE)[1:5])
cd <- cooks.distance(m_final)
plot(cd, type = "h", ylab = "Cook's distance")
round(sort(cd, decreasing = TRUE)[1:5], 3)
sum(cd > 4 / nobs(m_final))  # protocol cutoff 4/n
m_no <- update(m_final, data = train_cc[-which.max(cd), ])
round(cbind(all = coef(m_final)[2:5], drop_worst = coef(m_no)[2:5]), 2)

# DFBETAS (> 2/sqrt(n), protocol) on visit and interaction terms; refit without everyone flagged
dfb <- dfbetas(m_final)
key <- grep("^visit", colnames(dfb), value = TRUE)
flag <- abs(dfb[, key]) > 2 / sqrt(nobs(m_final))
colSums(flag)
m_no_dfb <- update(m_final, data = train_cc[rowSums(flag) == 0, ])
round(cbind(all = coef(m_final)[key], without_flagged = coef(m_no_dfb)[key]), 2)

# Hold-out set (20% from 01_data_split.R), same cleaning.
# Assignment: compare the coefficients and their SEs with the training fit.
test <- readRDS(here("R", "test.rds"))
test_cc <- test[complete.cases(test[, vars]), ]
test_cc$visit_num <- as.numeric(test_cc$visit) - 1
m_test <- update(m_final, data = test_cc)
round(cbind(train = coef(m_final), test = coef(m_test),
            se_train = s$coefficients[, 2],
            se_test = summary(m_test)$coefficients[, 2]), 2)

pred <- predict(m_final, newdata = test_cc)
test_fit <- c(n = nrow(test_cc),
              RMSE = sqrt(mean((test_cc$Demqol_staff - pred)^2)),
              R2_test = cor(test_cc$Demqol_staff, pred)^2)
test_fit

# Results: coefs_cl = cluster-robust SEs (to report), coefs = model-based SEs
results <- list(
  model    = m_final,
  coefs    = cbind(s$coefficients, confint(m_final)),
  coefs_cl = cbind(ct_cl[, 1:4], ci_cl),
  fit      = c(n = nobs(m_final), R2 = s$r.squared, adjR2 = s$adj.r.squared,
               sigma = s$sigma, s$fstatistic, ICC = icc),
  test     = test_fit
)
saveRDS(m_final, here("R", "m_final.rds"))
saveRDS(results, here("R", "results.rds"))