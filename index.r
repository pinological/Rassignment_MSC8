library(ggplot2)
library(tidyr)
library(ggExtra)

#Setup
large_text_theme <- theme_bw() +
  theme(
    plot.title = element_text(face = "bold", size = 18, hjust = 0.5),
    axis.title = element_text(size = 16, face = "bold"),
    axis.text = element_text(size = 14),
    strip.text = element_text(size = 14, face = "bold"),
    legend.text = element_text(size = 14, face = "bold"),
    legend.title = element_text(size = 16, face = "bold"),
    legend.key.width = unit(2, "cm"),
    legend.key.size = unit(1.5, "cm"),
    panel.grid.minor = element_blank()
  )

FIG_WIDTH_IN  <- 12.8
FIG_HEIGHT_IN <- 7.2
FIG_DPI       <- 100
FIG_DIR       <- "figures"
if (!dir.exists(FIG_DIR)) dir.create(FIG_DIR)

save_fig <- function(plot_obj, filename) {
  ggsave(file.path(FIG_DIR, filename), plot = plot_obj,
         width = FIG_WIDTH_IN, height = FIG_HEIGHT_IN,
         units = "in", dpi = FIG_DPI, bg = "white")
  print(plot_obj)
}

signal_colors <- c(X1 = "#FF0000", X2 = "#FFA500", X3 = "#008000", X4 = "#DC143C")
y_color    <- "#800080"
teal_color <- "#008080"
model_colors <- c("Model 1" = "steelblue", "Model 2" = "darkorange",
                  "Model 3" = "forestgreen", "Model 4" = "red", "Model 5" = "mediumpurple")

#Task 1
time_df <- read.csv("time_1673241270748.csv", header = FALSE)
X_df    <- read.csv("X_1673241366257.csv", header = FALSE)
y_df    <- read.csv("y_1673241374123.csv", header = FALSE)

colnames(time_df) <- "time"
colnames(X_df) <- c("X1", "X2", "X3", "X4")
colnames(y_df) <- "y"

df <- cbind(time_df, X_df, y_df)
n  <- nrow(df)

df_long <- pivot_longer(df, cols = c("X1", "X2", "X3", "X4"),
                        names_to = "signal", values_to = "value")

#Figure 1 - overlaid input signals
p1 <- ggplot(df_long, aes(x = time, y = value, color = signal)) +
  geom_line(linewidth = 1, alpha = 0.8) +
  scale_color_manual(values = signal_colors) +
  labs(title = "Overlaid Input EEG Signals (X1-X4)", x = "Time (seconds)",
       y = "Amplitude (\u00B5V)", color = "Sensor:") +
  large_text_theme + theme(legend.position = "bottom")
save_fig(p1, "Figure1_Overlaid_Input_Signals.png")

#Figure 2 - input signals separately
p2 <- ggplot(df_long, aes(x = time, y = value, color = signal)) +
  geom_line(linewidth = 1, alpha = 0.9) +
  scale_color_manual(values = signal_colors) +
  labs(title = "Time series plot of X inputs separately", x = "Time (seconds)", y = "Amplitude (\u00B5V)") +
  facet_wrap(~signal, ncol = 1) +
  large_text_theme + theme(legend.position = "none")
save_fig(p2, "Figure2_X_Inputs_Separately.png")

#Figure 3 - output signal
p3 <- ggplot(df, aes(x = time, y = y)) +
  geom_line(linewidth = 1.2, color = y_color) +
  labs(title = "Time series plot for Y output", x = "Time (seconds)", y = "Amplitude (\u00B5V)") +
  large_text_theme
save_fig(p3, "Figure3_Y_Output_TimeSeries.png")

#Figure 4 - overlaid distributions
p4 <- ggplot(df_long, aes(x = value, fill = signal)) +
  geom_density(alpha = 0.5) +
  scale_fill_manual(values = signal_colors) +
  labs(title = "Overlaid Input Signal Distributions", x = "Amplitude", y = "Density", fill = "Sensor:") +
  large_text_theme + theme(legend.position = "bottom")
save_fig(p4, "Figure4_Overlaid_Distributions.png")

#Figure 5 - individual X distributions
n_bins <- 30
density_curves_x <- do.call(rbind, lapply(split(df_long, df_long$signal), function(sub) {
  d <- density(sub$value)
  binwidth <- diff(range(sub$value)) / n_bins
  data.frame(signal = unique(sub$signal), value = d$x, y = d$y * nrow(sub) * binwidth)
}))

p5 <- ggplot(df_long, aes(x = value, fill = signal)) +
  geom_histogram(bins = n_bins, color = "white", alpha = 0.8) +
  geom_line(data = density_curves_x, aes(x = value, y = y, color = signal), inherit.aes = FALSE, linewidth = 1.2) +
  scale_fill_manual(values = signal_colors) +
  scale_color_manual(values = signal_colors) +
  facet_wrap(~signal, scales = "free_y") +
  labs(title = "Distribution of Individual X signals", x = "Amplitude", y = "Frequency") +
  large_text_theme + theme(legend.position = "none")
save_fig(p5, "Figure5_X_Distributions_KDE.png")

#Figure 6 - Y distribution
d_y <- density(df$y)
binwidth_y <- diff(range(df$y)) / n_bins
density_curve_y <- data.frame(y_val = d_y$x, y = d_y$y * nrow(df) * binwidth_y)

p6 <- ggplot(df, aes(x = y)) +
  geom_histogram(bins = n_bins, fill = y_color, color = "white", alpha = 0.8) +
  geom_line(data = density_curve_y, aes(x = y_val, y = y), inherit.aes = FALSE, color = y_color, linewidth = 1.2) +
  labs(title = "Distribution of Y Output", x = "Y Amplitude", y = "Frequency") +
  large_text_theme
save_fig(p6, "Figure6_Y_Distribution_KDE.png")

#Figure 7 - correlation scatter
p7 <- ggplot(df_long, aes(x = value, y = y, color = signal)) +
  geom_point(alpha = 0.6, size = 2) +
  scale_color_manual(values = signal_colors) +
  geom_smooth(method = "lm", color = "darkorange", linetype = "dashed", se = FALSE, linewidth = 1.2) +
  facet_wrap(~signal, scales = "free_x") +
  labs(title = "Correlation of X inputs with Y", x = "Input Amplitude (X)", y = "Output Amplitude (Y)") +
  large_text_theme + theme(legend.position = "none")
save_fig(p7, "Figure7_Correlation_X_vs_Y.png")

#Figure 8 - correlation heatmap
cor_mat <- cor(df[, c("X1", "X2", "X3", "X4", "y")])
cor_mat_long <- as.data.frame(as.table(cor_mat))
cor_min <- min(cor_mat_long$Freq)
cor_max <- max(cor_mat_long$Freq)

if (cor_min >= 0) {
  heatmap_scale <- scale_fill_gradient(low = "#FFF5F0", high = "#B40426", limits = c(cor_min, cor_max), name = "Pearson\nCorrelation")
} else {
  cor_extreme <- max(abs(cor_min), abs(cor_max))
  heatmap_scale <- scale_fill_gradient2(low = "#3B4CC0", high = "#B40426", mid = "#DDDDDD", midpoint = 0,
                                        limit = c(-cor_extreme, cor_extreme), name = "Pearson\nCorrelation")
}

p8 <- ggplot(cor_mat_long, aes(Var1, Var2, fill = Freq)) +
  geom_tile(color = "white", linewidth = 1) +
  geom_text(aes(label = sprintf("%.3f", Freq)), color = "black", size = 5, fontface = "bold") +
  heatmap_scale +
  labs(title = "Heatmap of EEG Signals", x = "", y = "") +
  large_text_theme + coord_fixed()
save_fig(p8, "Figure8_Correlation_Heatmap.png")

#Table 1 - sample data
head(df)

#Table 2 - summary statistics
summary_stats <- data.frame(
  Mean = colMeans(df), Median = apply(df, 2, median), SD = apply(df, 2, sd),
  Min = apply(df, 2, min), Max = apply(df, 2, max)
)
round(summary_stats, 4)

#Table 3 - Pearson correlation
round(cor(df), 4)

#Task 2.1
x1 <- df$X1; x2 <- df$X2; x3 <- df$X3; x4 <- df$X4; y <- df$y
bias <- rep(1, nrow(df))

models_X <- list(
  "Model 1" = cbind(x4, x1^2, x1^3, x2^4, x1^4, bias),
  "Model 2" = cbind(x4, x1^3, x3^4, bias),
  "Model 3" = cbind(x3^3, x3^4, bias),
  "Model 4" = cbind(x2, x1^3, x3^4, bias),
  "Model 5" = cbind(x4, x1^2, x1^3, x3^4, bias)
)

estimate_parameters <- function(X, y) solve(t(X) %*% X) %*% t(X) %*% y

results <- list()
residuals_df <- data.frame(row_id = 1:nrow(df))

for (name in names(models_X)) {
  theta <- estimate_parameters(models_X[[name]], y)
  results[[name]] <- theta
  preds <- models_X[[name]] %*% theta
  residuals_df[[name]] <- as.vector(y - preds)
}

#Table 4 - estimated parameters
lapply(results, function(t) round(as.vector(t), 5))

#Task 2.2
table_metrics <- data.frame(Model = names(models_X))
table_metrics$k <- sapply(models_X, ncol)
table_metrics$RSS <- sapply(names(models_X), function(m) sum(residuals_df[[m]]^2))

#Table 5 - RSS
table_metrics[, c("Model", "RSS")]

#Task 2.3
table_metrics$Variance <- table_metrics$RSS / (n - 1)
table_metrics$LogLikelihood <- sapply(1:5, function(i) {
  rss <- table_metrics$RSS[i]
  var <- table_metrics$Variance[i]
  -(n/2)*log(2*pi) - (n/2)*log(var) - (1/(2*var))*rss
})

#Table 6 - variance and log-likelihood
table_metrics[, c("Model", "Variance", "LogLikelihood")]

#Task 2.4
table_metrics$AIC <- 2*table_metrics$k - 2*table_metrics$LogLikelihood
table_metrics$BIC <- table_metrics$k*log(n) - 2*table_metrics$LogLikelihood

#Table 7 - AIC and BIC
table_metrics[, c("Model", "k", "AIC", "BIC")]

#Task 2.5
res_long <- pivot_longer(residuals_df, cols = starts_with("Model"), names_to = "Model", values_to = "Residual")

n_bins_res <- 30
density_curves_res <- do.call(rbind, lapply(split(res_long, res_long$Model), function(sub) {
  d <- density(sub$Residual)
  binwidth <- diff(range(sub$Residual)) / n_bins_res
  data.frame(Model = unique(sub$Model), Residual = d$x, y = d$y * nrow(sub) * binwidth)
}))

p9 <- ggplot(res_long, aes(x = Residual, fill = Model)) +
  geom_histogram(bins = n_bins_res, color = "white", alpha = 0.85) +
  geom_line(data = density_curves_res, aes(x = Residual, y = y), inherit.aes = FALSE, color = "black", linewidth = 1) +
  scale_fill_manual(values = model_colors) +
  facet_wrap(~Model, scales = "free_y") +
  labs(title = "Residual Histograms for All Five Models", x = "Residual Error", y = "Frequency") +
  large_text_theme + theme(legend.position = "none")
save_fig(p9, "Figure9_Residual_Histograms.png")

p10 <- ggplot(res_long, aes(sample = Residual, color = Model)) +
  stat_qq(size = 2) + stat_qq_line(color = "black", linewidth = 1) +
  scale_color_manual(values = model_colors) +
  facet_wrap(~Model) +
  labs(title = "Q-Q Plots of Model Residuals", x = "Theoretical Quantiles", y = "Sample Quantiles") +
  large_text_theme + theme(legend.position = "none")
save_fig(p10, "Figure10_QQ_Plots.png")

table_metrics$Shapiro_W <- sapply(names(models_X), function(m) shapiro.test(residuals_df[[m]])$statistic)
table_metrics$Shapiro_p <- sapply(names(models_X), function(m) shapiro.test(residuals_df[[m]])$p.value)

#Table 8 - Shapiro-Wilk test
table_metrics[, c("Model", "Shapiro_W", "Shapiro_p")]

#Task 2.6
#Table 9 - comprehensive summary, used to select the best model
table_metrics

#Task 2.7
set.seed(42)
train_idx <- sample(seq_len(n), size = floor(0.70 * n))
test_idx <- setdiff(seq_len(n), train_idx)

X_model2 <- models_X[["Model 2"]]
X_train <- X_model2[train_idx, ]
y_train <- y[train_idx]
X_test  <- X_model2[test_idx, ]
y_test  <- y[test_idx]

theta_train <- estimate_parameters(X_train, y_train)
y_pred_test <- X_test %*% theta_train

rss_train <- sum((y_train - (X_train %*% theta_train))^2)
sigma2_hat <- rss_train / (nrow(X_train) - ncol(X_train))
margin_error <- 1.96 * sqrt(sigma2_hat)

test_results_df <- data.frame(
  time = df$time[test_idx], actual = y_test, predicted = as.vector(y_pred_test),
  lwr = as.vector(y_pred_test) - margin_error, upr = as.vector(y_pred_test) + margin_error
)

p11 <- ggplot(test_results_df, aes(x = time)) +
  geom_ribbon(aes(ymin = lwr, ymax = upr), fill = "red", alpha = 0.2) +
  geom_line(aes(y = predicted, color = "Predicted"), linewidth = 1.2) +
  geom_point(aes(y = actual, color = "Actual"), size = 3) +
  scale_color_manual(values = c("Actual" = "black", "Predicted" = teal_color)) +
  labs(title = "95% Confidence Interval (Model 2 Test Data)", x = "Time (seconds)", y = "Amplitude", color = "") +
  large_text_theme + theme(legend.position = "bottom")
save_fig(p11, "Figure11_Model2_ConfidenceInterval.png")

p12 <- ggplot(test_results_df, aes(x = predicted, y = actual)) +
  geom_point(color = "darkorchid", alpha = 0.8, size = 4) +
  geom_abline(intercept = 0, slope = 1, color = "darkorange", linetype = "dashed", linewidth = 1.2) +
  labs(title = "Actual vs Predicted Values (Test Set)", x = "Predicted Values (Model 2)", y = "Actual Observed Values") +
  large_text_theme
save_fig(p12, "Figure12_Actual_vs_Predicted.png")

#Table 10 - Model 2 parameters from training data
train_params <- as.data.frame(theta_train)
colnames(train_params) <- "Estimate"
rownames(train_params) <- c("x4", "x1^3", "x3^4", "bias")
round(train_params, 5)

#Task 3
theta_m2 <- as.numeric(results[["Model 2"]])
param_names_m2 <- c("theta_x4", "theta_x1_3", "theta_x3_4", "theta_bias")
names(theta_m2) <- param_names_m2

#the 2 parameters with largest absolute value are free, the rest are fixed at their OLS estimate
free_idx  <- order(abs(theta_m2), decreasing = TRUE)[1:2]
fixed_idx <- setdiff(seq_along(theta_m2), free_idx)

theta_x4_hat   <- theta_m2["theta_x4"]
theta_bias_hat <- theta_m2["theta_bias"]
theta_x1_3_hat <- theta_m2["theta_x1_3"]
theta_x3_4_hat <- theta_m2["theta_x3_4"]

fixed_part_m2 <- theta_x1_3_hat * x1^3 + theta_x3_4_hat * x3^4
r_m2 <- y - fixed_part_m2

X_m2_full   <- models_X[["Model 2"]]
rss_m2_full <- sum((y - X_m2_full %*% results[["Model 2"]])^2)
k_m2      <- ncol(X_m2_full)
sigma2_m2 <- rss_m2_full / (n - k_m2)
cov_m2    <- sigma2_m2 * solve(t(X_m2_full) %*% X_m2_full)
se_m2     <- sqrt(diag(cov_m2))
names(se_m2) <- param_names_m2

se_x4   <- se_m2["theta_x4"]
se_bias <- se_m2["theta_bias"]

#uniform prior centred on the OLS estimate, width scaled by its standard error
prior_width_mult <- 15
x4_prior_range   <- c(theta_x4_hat   - prior_width_mult * se_x4,   theta_x4_hat   + prior_width_mult * se_x4)
bias_prior_range <- c(theta_bias_hat - prior_width_mult * se_bias, theta_bias_hat + prior_width_mult * se_bias)

set.seed(123)
N_abc <- 200000
theta_x4_prior   <- runif(N_abc, x4_prior_range[1],   x4_prior_range[2])
theta_bias_prior <- runif(N_abc, bias_prior_range[1], bias_prior_range[2])

#closed-form RSS across all prior draws (avoids looping over N_abc)
S_rr   <- sum(r_m2^2)
S_rx4  <- sum(r_m2 * x4)
S_r    <- sum(r_m2)
S_x4x4 <- sum(x4^2)
S_x4   <- sum(x4)

rss_abc <- S_rr - 2*theta_x4_prior*S_rx4 - 2*theta_bias_prior*S_r +
  theta_x4_prior^2*S_x4x4 + 2*theta_x4_prior*theta_bias_prior*S_x4 +
  theta_bias_prior^2*n

#accept top 1% closest to the observed data
acceptance_prop <- 0.01
epsilon  <- quantile(rss_abc, acceptance_prop)
accepted <- rss_abc <= epsilon

accepted_df <- data.frame(theta_bias = theta_bias_prior[accepted], theta_1 = theta_x4_prior[accepted])
sum(accepted)

p_joint <- ggplot(accepted_df, aes(x = theta_1, y = theta_bias)) +
  geom_point(alpha = 0.5, color = "mediumpurple", size = 1) +
  geom_point(aes(x = theta_x4_hat, y = theta_bias_hat), color = "red", shape = 4, size = 5, stroke = 2) +
  geom_vline(xintercept = theta_x4_hat, color = "firebrick", linetype = "dashed", linewidth = 0.5, alpha = 0.5) +
  geom_hline(yintercept = theta_bias_hat, color = "firebrick", linetype = "dashed", linewidth = 0.5, alpha = 0.5) +
  labs(title = "Joint Posterior Distribution with OLS Estimate (Red X)",
       x = bquote(theta[X4]~"Coefficient"), y = bquote(theta[bias]~"(Intercept)")) +
  large_text_theme + theme(plot.title = element_text(margin = margin(b = 15)))

p13_combined <- ggMarginal(p_joint, type = "histogram", fill = "steelblue", color = "black", bins = 40)
save_fig(p13_combined, "Figure13_Joint_Posterior.png")

p14 <- ggplot(accepted_df, aes(x = theta_bias)) +
  geom_histogram(bins = 40, fill = "turquoise", color = "darkcyan") +
  geom_vline(aes(xintercept = median(theta_bias)), color = "firebrick", linetype = "dashed", linewidth = 1.5) +
  labs(title = "Marginal Posterior Histogram for \u03B8_bias", x = bquote(theta[bias]), y = "Frequency") +
  large_text_theme
save_fig(p14, "Figure14_Marginal_Posterior.png")

prior_height_bias <- 1 / diff(bias_prior_range)
padding_bias <- diff(bias_prior_range) * 0.10
x_limits_bias <- c(bias_prior_range[1] - padding_bias, bias_prior_range[2] + padding_bias)

prior_height_x4 <- 1 / diff(x4_prior_range)
padding_x4 <- diff(x4_prior_range) * 0.10
x_limits_x4 <- c(x4_prior_range[1] - padding_x4, x4_prior_range[2] + padding_x4)

prior_df_bias <- data.frame(
  x = c(x_limits_bias[1], bias_prior_range[1], bias_prior_range[1], bias_prior_range[2], bias_prior_range[2], x_limits_bias[2]),
  y = c(0, 0, prior_height_bias, prior_height_bias, 0, 0),
  Parameter = "1. Theta Bias (Intercept)"
)

prior_df_x4 <- data.frame(
  x = c(x_limits_x4[1], x4_prior_range[1], x4_prior_range[1], x4_prior_range[2], x4_prior_range[2], x_limits_x4[2]),
  y = c(0, 0, prior_height_x4, prior_height_x4, 0, 0),
  Parameter = "2. Theta X4 (Coefficient)"
)
prior_combined <- rbind(prior_df_bias, prior_df_x4)

post_combined <- data.frame(
  value = c(accepted_df$theta_bias, accepted_df$theta_1),
  Parameter = rep(c("1. Theta Bias (Intercept)", "2. Theta X4 (Coefficient)"), each = nrow(accepted_df))
)

ols_df <- data.frame(
  Parameter = c("1. Theta Bias (Intercept)", "2. Theta X4 (Coefficient)"),
  OLS_Estimate = c(theta_bias_hat, theta_x4_hat)
)

p15 <- ggplot() +
  geom_area(data = prior_combined, aes(x = x, y = y, fill = "Prior (Uniform)"), alpha = 0.5) +
  geom_line(data = prior_combined, aes(x = x, y = y), color = "mediumseagreen", linewidth = 1) +
  geom_density(data = post_combined, aes(x = value, fill = "Posterior (ABC Rejection)"), alpha = 0.7, color = "white") +
  geom_vline(data = ols_df, aes(xintercept = OLS_Estimate, color = "OLS Estimate"), linetype = "dashed", linewidth = 1.2) +
  scale_fill_manual(values = c("Prior (Uniform)" = "mediumseagreen", "Posterior (ABC Rejection)" = "darkorchid"), name = "Distribution:") +
  scale_color_manual(values = c("OLS Estimate" = "firebrick"), name = "") +
  facet_wrap(~Parameter, scales = "free") +
  labs(title = "Figure 15: Prior vs Posterior Comparison for Both Parameters", x = "Parameter Value", y = "Density") +
  large_text_theme + theme(legend.position = "bottom", legend.box = "vertical")
save_fig(p15, "Figure15_Prior_vs_Posterior.png")

#Table 11 - ABC posterior summary
abc_summary <- data.frame(
  Parameter = c("Theta_bias", "Theta_1 (X4)"),
  Mean = c(mean(accepted_df$theta_bias), mean(accepted_df$theta_1)),
  Median = c(median(accepted_df$theta_bias), median(accepted_df$theta_1)),
  SD = c(sd(accepted_df$theta_bias), sd(accepted_df$theta_1)),
  CI_Lower_95 = c(quantile(accepted_df$theta_bias, 0.025), quantile(accepted_df$theta_1, 0.025)),
  CI_Upper_95 = c(quantile(accepted_df$theta_bias, 0.975), quantile(accepted_df$theta_1, 0.975))
)
abc_summary[, 2:6] <- round(abc_summary[, 2:6], 5)
abc_summary