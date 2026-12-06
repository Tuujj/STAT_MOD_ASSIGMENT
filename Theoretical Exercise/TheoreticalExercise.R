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


