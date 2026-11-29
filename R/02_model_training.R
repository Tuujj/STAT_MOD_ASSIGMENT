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
#NOT DONE YET

# Outliers and influential points
#NOT DONE YET

# Test data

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
