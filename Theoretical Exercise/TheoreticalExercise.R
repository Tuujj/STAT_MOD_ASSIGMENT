# Question 1
x <- c(0, 1, 2, 3)
N <- c(2843, 1776, 1496, 819)
y_mean <- c(15.5, 13.4, 13.1, 12.6)
y_SD <- c(18.3, 17.8, 16.2, 17)

y_sum <- N*y_mean
y_total <- sum(y_sum)

N_total <- sum(N)

x_sum <- N*x
x_total <- sum(x_sum)

x_total_mean <- x_total/N_total

x2 <- x^2
x2_sum <- N*x2
x2_total <- sum(x2_sum)

xy_sum <- x_sum*y_mean
xy_total <- sum(xy_sum)

y2_sum <- (N-1)*y_SD^2+N*y_mean^2
y2_total <- sum(y2_sum)

SS_xx <- x2_total - (x_total^2)/N_total
SS_xy <- xy_total - x_total*y_total/N_total

b_1 <-SS_xy/SS_xx

y_total_mean <- y_total/N_total

b_0 <- y_total_mean - b_1*x_total_mean

SS_yy <- y2_total - (y_total^2)/N_total

SSE <- SS_yy - (b_1^2)*SS_xx

var <- SSE/(N_total - 2)

sd <- sqrt(var)

# Question 2
## Model A

N_nhs <- N
y_nhs_mean <- y_mean
y_nhs_sd <- y_SD

N_hpfs <- c(1627, 1058, 1338, 400)
y_hpfs_mean <- c(20.6, 19.2, 18.8, 19.7)
y_hpfs_sd <- c(28.6, 23.8, 27.0, 27.7)

N_groups <- c(N_nhs, N_hpfs)
y_groups_mean <- c(y_nhs_mean, y_hpfs_mean)
y_groups_sd <- c(y_nhs_sd, y_hpfs_sd)

n_total <- sum(N_groups)

# one row per group
X_A <- matrix(c(1, 0, 0,
                1, 1, 0,
                1, 2, 0,
                1, 3, 0,
                1, 0, 1,
                1, 1, 1,
                1, 2, 1,
                1, 3, 1), ncol = 3, byrow = TRUE)

# weights
W <- diag(N_groups)

XTX_A <- t(X_A) %*% W %*% X_A
XTY_A <- t(X_A) %*% W %*% y_groups_mean

est_beta_A <- solve(XTX_A) %*% XTY_A


YTY <- sum((N_groups - 1) * y_groups_sd^2 + N_groups * y_groups_mean^2)

SSE_A <- YTY - t(est_beta_A) %*% XTY_A
MSE_A <- as.numeric(SSE_A) / (n_total - 3)

est_var_beta_A <- MSE_A * solve(XTX_A)
se_beta_A <- sqrt(diag(est_var_beta_A))


## Model B
# columns: intercept, 3 dummies for the 4 categories, H
X_B <- matrix(c(1, 0, 0, 0, 0,
                1, 1, 0, 0, 0,
                1, 0, 1, 0, 0,
                1, 0, 0, 1, 0,
                1, 0, 0, 0, 1,
                1, 1, 0, 0, 1,
                1, 0, 1, 0, 1,
                1, 0, 0, 1, 1), ncol = 5, byrow = TRUE)

XTX_B <- t(X_B) %*% W %*% X_B
XTY_B <- t(X_B) %*% W %*% y_groups_mean

est_beta_B <- solve(XTX_B) %*% XTY_B

SSE_B <- YTY - t(est_beta_B) %*% XTY_B
MSE_B <- as.numeric(SSE_B) / (n_total - 5)

est_var_beta_B <- MSE_B * solve(XTX_B)
se_beta_B <- sqrt(diag(est_var_beta_B))

## Model C
# columns: intercept, x, H, x*H
X_C <- matrix(c(1, 0, 0, 0,
                1, 1, 0, 0,
                1, 2, 0, 0,
                1, 3, 0, 0,
                1, 0, 1, 0,
                1, 1, 1, 1,
                1, 2, 1, 2,
                1, 3, 1, 3), ncol = 4, byrow = TRUE)

XTX_C <- t(X_C) %*% W %*% X_C
XTY_C <- t(X_C) %*% W %*% y_groups_mean

est_beta_C <- solve(XTX_C) %*% XTY_C

SSE_C <- YTY - t(est_beta_C) %*% XTY_C
MSE_C <- as.numeric(SSE_C) / (n_total - 4)

est_var_beta_C <- MSE_C * solve(XTX_C)
se_beta_C <- sqrt(diag(est_var_beta_C))


se_groups_mean <- y_groups_sd / sqrt(N_groups)

# model based: fitted mean per group
fit_A <- as.numeric(X_A %*% est_beta_A)
fit_B <- as.numeric(X_B %*% est_beta_B)
fit_C <- as.numeric(X_C %*% est_beta_C)

# SE of fitted mean 
se_fit_A <- sqrt(diag(X_A %*% est_var_beta_A %*% t(X_A)))
se_fit_B <- sqrt(diag(X_B %*% est_var_beta_B %*% t(X_B)))
se_fit_C <- sqrt(diag(X_C %*% est_var_beta_C %*% t(X_C)))

# plot: black = Table 1 mean +- SE, red = model estimate +- SE
servings <- rep(x, 2)

plot_fit <- function(fit, se_fit, title) {
  plot(servings, y_groups_mean, pch = 16, xlim = c(-0.2, 3.3), ylim = c(11, 22), main = title,
       xlab = "Servings (0-3)", ylab = "Physical activity (MET-hr/wk)")
  arrows(servings, y_groups_mean - se_groups_mean, servings, y_groups_mean + se_groups_mean,
         angle = 90, code = 3, length = 0.05)
  points(servings + 0.1, fit, col = "red")
  arrows(servings + 0.1, fit - se_fit, servings + 0.1, fit + se_fit,
         angle = 90, code = 3, length = 0.05, col = "red")
}

par(mfrow = c(1, 3))
plot_fit(fit_A, se_fit_A, "Model A")
plot_fit(fit_B, se_fit_B, "Model B")
plot_fit(fit_C, se_fit_C, "Model C")


# Question 3

X_h1 <- matrix(c( 1, 3, 1, 3),
               nrow = 1)
Y_hat1 <- X_h1 %*% est_beta_C

h <- (X_h1 %*% solve(t(X_C) %*% W %*% X_C) %*% t(X_h1))

SE_pred1 <-sqrt(MSE_C *(1+h))

# Prediction intervals
tcritical <- qt(0.975, df=11353)

lower <- 
P_H1 <-c(Y_hat1 - tcritical *SE_pred1,
         Y_hat1 + tcritical *SE_pred1) 

# This prediction interval is not likely to have 95% nominal coverage. For one, the standard deviations 
#(and in effect variances) seem high and varied per cohort. This will affect the assumption of homoscedasticity. 
#Second, the data only involves group means and not individual observations. Thus, it can be expected to be less precise, 
#Because of the aforementioned, despite the intervals being wide, it seems more likely that the coverage will be 
#lower than expected.
 
# Question 4

# H_0 → Y is linear in X (model A)
# H_A → Y is not linear in X (model B)

# Extra sum of squares F-test (for nested models → model A is nested in model B)

p_A = 3 # number of parameters A
p_B = 5 # number of parameters B

F_AB <- ((SSE_A - SSE_B)/(p_B - p_A)) / (SSE_B/(n_total - p_B))

p <- pf(as.numeric(F_AB), df1 = p_B - p_A, df2 = n_total - p_B, lower.tail= FALSE)

F_AB; p

qf(0.95, 2, n_total - 5)   # critical value



# Question 5

# NHS: H = 0, so model C reduces to b0 + b1*x
cbind(Q1 = c(b_0, b_1), C = est_beta_C[1:2])

# standard errors Q1 (SLR formulas)
se_b0_Q1 <- sqrt(var * (1/N_total + x_total_mean^2/SS_xx))
se_b1_Q1 <- sqrt(var / SS_xx)

cbind(Q1 = c(se_b0_Q1, se_b1_Q1), C = se_beta_C[1:2])

# residual variance
c(Q1 = var, C = MSE_C)

# The NHS estimates are identical (intercept 15.19, slope -1.04). With H = 0 model C 
# reduces to Q1, and the interaction gives HPFS its own intercept and slope, so HPFS 
# doesn't affect the NHS line.
# The SEs are about 23% larger in model C (slope 0.249 vs 0.202), because model C pools 
# the residual variance over both cohorts (472 vs 309), and HPFS is more variable.
# So the mean model for NHS is the same, but model C also assumes equal variance in both 
# cohorts. Q1 only assumes it within NHS.


# Question 6

# variance per group
cbind(mean = y_groups_mean, sd = y_groups_sd, var = y_groups_sd^2)

# ratio largest / smallest variance
max(y_groups_sd^2) / min(y_groups_sd^2)

# mean / SD per group: if small, a normal distribution puts a lot of mass below 0
y_groups_mean / y_groups_sd
pnorm(0, mean = y_groups_mean, sd = y_groups_sd)

# No, two assumptions are clearly violated.
# - Equal variance: HPFS variances (566-818) are up to 3 times those of NHS (262-335).
#   This makes the SEs of model C unreliable.
# - Normality: the SD is larger than the mean in every group, so a normal distribution 
#   would give 20-24% of people negative activity, which is impossible. The data are 
#   right-skewed. With this n the CLT helps for the coefficients, but not for the 
#   prediction interval of Q3 (lower bound -24).
# Linearity is less of a problem: the F-test of Q4 (model A vs B) does not reject it 
# (p = 0.087). Independence is plausible but can't be checked from Table 1.
