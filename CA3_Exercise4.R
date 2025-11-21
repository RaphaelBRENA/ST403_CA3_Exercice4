# Question 1

df <- with(mtcars, data.frame(y=mpg, x1=disp, x2=hp, x3=wt))
df


# Question 2

nll_lm <- function(par, data) {
  beta0 <- par[1]
  beta  <- par[2:4]
  sigma <- par[5]
  y  <- data$y
  X  <- as.matrix(data[, c("x1","x2","x3")])
  mu <- beta0 + X %*% beta
  return(-sum(dnorm(y, mean = mu, sd = sigma, log = TRUE)))
}


# Question 3

start <- c(mean(df$y), 0, 0, 0, sd(df$y))
fit_optim <- optim(par = start, fn = nll_lm, data = df, method = "L-BFGS-B", lower = c(-Inf, -Inf, -Inf, -Inf, 1e-6), upper = Inf)
mle_beta <- fit_optim$par[1:4]
mle_sigma <- fit_optim$par[5]
mle_beta
mle_sigma


# Question 5

X <- cbind(1, as.matrix(df[, c("x1", "x2", "x3")]))
y <- df$y
beta_matrix <- solve(t(X) %*% X) %*% t(X) %*% y
# Beta from optim()
mle_beta
# Beta from matrix operations
as.vector(beta_matrix)


# Question 6

residuals <- y - (X %*% beta_matrix)
RSS <- sum(residuals^2)
n <- nrow(df)
p <- ncol(X)
matrix_sigma <- sqrt(RSS / (n - p))
# Sigma from optim()
mle_sigma
# Sigma from matrix operations
matrix_sigma


# Question 8

fit_optim <- optim(par = start, fn = nll_lm, data = df, method = "L-BFGS-B", lower = c(-Inf, -Inf, -Inf, -Inf, 1e-6), upper = Inf, hessian = TRUE)
fisher_info <- solve(fit_optim$hessian)

std_errors <- sqrt(diag(fisher_info))

beta_se <- std_errors[1:4]

names(beta_se) <- c("Intercept", "disp", "hp", "wt")
beta_se

# Exercice 4

fit_lm <- lm(y ~ x1 + x2 + x3, data = df)
beta_hat_lm <- coef(fit_lm)
beta_hat_lm
sigma_hat_lm <- sigma(fit_lm)
sigma_hat_lm

