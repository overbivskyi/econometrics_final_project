# =====================================================================
# Hedonic Pricing of Laptops: The Effect of Technical Characteristics on Price
# Final project, Introduction to Econometrics, Kyiv School of Economics
# Team: Yelyzaveta Sholomova, Mariia Karas, Volodymyr Komzol,
#       Vladyslav Yakovliev, Anastasiia Perunova, Oleh Verbivskyi
#
# Full R script for the report. It contains all the code from
# main_report.Rmd and the files in sections/, in the same order.
#
# How to run:
#   1. Open econometrics_final_project.Rproj in RStudio.
#   2. Open this file and click Source with Echo (Ctrl/Cmd + Shift + Enter),
#      or run it line by line. Tables and plots print in the console
#      and the Plots pane.
# Data: data/laptop_prices.csv (Kaggle "Laptop Prices").
# =====================================================================

# Packages (install once):
# install.packages(c("tidyverse", "here", "lmtest", "sandwich", "car",
#                    "modelsummary", "corrplot", "MASS"))
library(tidyverse)
library(here)
library(lmtest)
library(sandwich)
library(car)
library(modelsummary)
library(corrplot)



# =====================================================================
# Module 2. Data cleaning and descriptive statistics
# Author: Mariia Karas. Report section: 3 Data
# =====================================================================

## ----m2-load------------------------------------------------------------------
df_raw <- read.csv(here::here("data", "laptop_prices.csv"))
dim(df_raw)
str(df_raw)


## ----m2-quality---------------------------------------------------------------
clean_n_na <- sum(is.na(df_raw))
clean_n_empty <- sum(df_raw == "", na.rm = TRUE)
clean_n_dup <- sum(duplicated(df_raw))
c(missing_values = clean_n_na, empty_strings = clean_n_empty, duplicate_rows = clean_n_dup)


## ----m2-ranges----------------------------------------------------------------
clean_checks <- data.frame(
  Check = c("Price_euros <= 0",
            "Ram <= 0",
            "Inches outside 10-20",
            "Weight outside 0.5-5 kg",
            "ScreenW smaller than ScreenH",
            "CPU_freq outside 0.5-4.5 GHz"),
  Rows = c(sum(df_raw$Price_euros <= 0),
           sum(df_raw$Ram <= 0),
           sum(df_raw$Inches < 10 | df_raw$Inches > 20),
           sum(df_raw$Weight < 0.5 | df_raw$Weight > 5),
           sum(df_raw$ScreenW < df_raw$ScreenH),
           sum(df_raw$CPU_freq < 0.5 | df_raw$CPU_freq > 4.5))
)
knitr::kable(clean_checks, caption = "Checks for impossible or implausible values")
clean_n_bad <- sum(clean_checks$Rows)


## ----m2-categories------------------------------------------------------------
table(df_raw$OS)
table(df_raw$Touchscreen)
table(df_raw$IPSpanel)
sort(table(df_raw$Company), decreasing = TRUE)


## ----m2-outliers--------------------------------------------------------------
clean_iqr_flag <- function(x) {
  q <- quantile(x, c(0.25, 0.75))
  iqr <- q[2] - q[1]
  x < q[1] - 1.5 * iqr | x > q[2] + 1.5 * iqr
}
clean_out_price <- sum(clean_iqr_flag(df_raw$Price_euros))
clean_out_ln <- sum(clean_iqr_flag(log(df_raw$Price_euros)))
c(outliers_price = clean_out_price, outliers_ln_price = clean_out_ln)

head(df_raw[order(-df_raw$Price_euros), c("Company", "Product", "TypeName", "Ram", "Price_euros")], 5)
head(df_raw[order(-df_raw$Ram), c("Company", "Product", "TypeName", "Ram", "Price_euros")], 5)


## ----m2-clean-----------------------------------------------------------------
df_clean <- df_raw |>
  mutate(
    ln_price = log(Price_euros),
    OS = ifelse(OS == "Mac OS X", "macOS", OS),
    across(c(Touchscreen, IPSpanel, RetinaDisplay), ~ factor(.x)),
    across(c(Company, TypeName, OS, CPU_company, GPU_company,
             PrimaryStorageType, SecondaryStorageType),
           ~ forcats::fct_infreq(factor(.x))),
    Company_grp = forcats::fct_infreq(forcats::fct_lump_min(Company, min = 10, other_level = "Other")),
    price_outlier = clean_iqr_flag(ln_price)
  ) |>
  distinct()

dim(df_clean)


## ----m2-types-----------------------------------------------------------------
clean_type_vars <- c("Price_euros", "ln_price", "Ram", "Inches", "Weight", "ScreenW",
                     "CPU_freq", "Company_grp", "CPU_company", "TypeName",
                     "IPSpanel", "Touchscreen", "GPU_company", "PrimaryStorage",
                     "PrimaryStorageType")
clean_types <- data.frame(
  Variable = clean_type_vars,
  R_class = sapply(df_clean[clean_type_vars], function(x) class(x)[1]),
  Type = c("Continuous", "Continuous", "Discrete numeric", "Continuous", "Continuous",
           "Discrete numeric", "Continuous", "Categorical", "Categorical", "Categorical",
           "Binary", "Binary", "Categorical", "Discrete numeric", "Categorical"),
  Role = c("Dependent (levels)", "Dependent (log)", "Main regressor", "Main regressor",
           "Main regressor", "Main regressor", "Control", "Control (brand)",
           "Control (CPU brand)", "Control (segment)", "Control (screen quality)",
           "Control (screen quality)", "Control (GPU brand)", "Control (storage size)",
           "Control (storage type)")
)
knitr::kable(clean_types, row.names = FALSE, caption = "Types and roles of the main variables")


## ----m2-descriptives----------------------------------------------------------
clean_num_vars <- c("Price_euros", "ln_price", "Ram", "Inches", "Weight",
                    "ScreenW", "ScreenH", "CPU_freq", "PrimaryStorage")
clean_desc <- data.frame(
  Variable = clean_num_vars,
  N = sapply(df_clean[clean_num_vars], function(x) sum(!is.na(x))),
  Mean = sapply(df_clean[clean_num_vars], mean, na.rm = TRUE),
  SD = sapply(df_clean[clean_num_vars], sd, na.rm = TRUE),
  Median = sapply(df_clean[clean_num_vars], median, na.rm = TRUE),
  Min = sapply(df_clean[clean_num_vars], min, na.rm = TRUE),
  Max = sapply(df_clean[clean_num_vars], max, na.rm = TRUE)
)
knitr::kable(clean_desc, digits = 2, row.names = FALSE,
             caption = "Descriptive statistics of the numeric variables")

clean_bin <- data.frame(
  Variable = c("IPSpanel", "Touchscreen", "RetinaDisplay"),
  Share_yes = c(mean(df_clean$IPSpanel == "Yes"),
                mean(df_clean$Touchscreen == "Yes"),
                mean(df_clean$RetinaDisplay == "Yes"))
)
knitr::kable(clean_bin, digits = 3, row.names = FALSE,
             caption = "Share of laptops with each screen feature")



# =====================================================================
# Module 3. Visualisation and correlation analysis
# Author: Volodymyr Komzol. Report section: 4 Exploratory Data Analysis
# =====================================================================

## ----m3-price-hist------------------------------------------------------------
ggplot(df_clean, aes(x = Price_euros)) +
  geom_histogram(bins = 30, fill = "steelblue", color = "white") +
  labs(title = "Distribution of price", x = "Price, euros")

ggplot(df_clean, aes(x = ln_price)) +
  geom_histogram(bins = 30, fill = "steelblue", color = "white") +
  labs(title = "Distribution of log price", x = "ln(price)")


## ----m3-scatter---------------------------------------------------------------
ggplot(df_clean, aes(x = Ram, y = ln_price)) +
  geom_point() +
  geom_smooth(method = "lm") +
  labs(title = "ln_price vs Ram")

ggplot(df_clean, aes(x = Inches, y = ln_price)) +
  geom_point() +
  geom_smooth(method = "lm") +
  labs(title = "ln_price vs Inches")

ggplot(df_clean, aes(x = Weight, y = ln_price)) +
  geom_point() +
  geom_smooth(method = "lm") +
  labs(title = "ln_price vs Weight")

ggplot(df_clean, aes(x = ScreenW, y = ln_price)) +
  geom_point() +
  geom_smooth(method = "lm") +
  labs(title = "ln_price vs ScreenW")


## ----m3-boxplots--------------------------------------------------------------
ggplot(df_clean, aes(x = TypeName, y = ln_price)) +
  geom_boxplot() +
  coord_flip() +
  labs(title = "ln_price by laptop type")

ggplot(df_clean, aes(x = Company_grp, y = ln_price)) +
  geom_boxplot() +
  coord_flip() +
  labs(title = "ln_price by brand")


## ----m3-corr------------------------------------------------------------------
num_vars <- df_clean[, c("ln_price", "Ram", "Inches", "Weight", "ScreenW", "ScreenH")]

cor_matrix <- round(cor(num_vars), 2)
cor_matrix


corrplot(cor_matrix, method = "color", addCoef.col = "black")


## ----m3-vif-------------------------------------------------------------------
model <- lm(ln_price ~ Ram + Inches + Weight + ScreenW + ScreenH, data = df_clean)
vif(model)



# =====================================================================
# Module 4. OLS models and basic inference
# Author: Vladyslav Yakovliev. Report section: 5 Methodology, 6 Results
# =====================================================================

## ----m4-models----------------------------------------------------------------
m1_base <- lm(ln_price ~ Ram + Inches + Weight + I(ScreenW/100), data = df_clean)
m2_tech <- lm(ln_price ~ Ram + Inches + Weight + I(ScreenW/100) + 
                CPU_freq + PrimaryStorage + IPSpanel + Touchscreen + CPU_company + GPU_company + PrimaryStorageType, data = df_clean)
m3_full <- lm(ln_price ~ Ram + Inches + Weight + I(ScreenW/100) + 
              CPU_freq + PrimaryStorage + IPSpanel + Touchscreen + CPU_company + GPU_company + PrimaryStorageType +
              TypeName + Company_grp, data = df_clean)


## ----m4-table-----------------------------------------------------------------
glance_custom.lm <- function(x, ...) {
  data.frame("F_stat" = unname(summary(x)$fstatistic[1]))
}

modelsummary(list("Base" = m1_base, "Hardware Controls" = m2_tech, "Full Model" = m3_full),
             stars = TRUE, gof_map = c("nobs", "r.squared", "adj.r.squared", "F_stat"),
             title = "OLS Estimation Results: Determinants of Log Laptop Price", 
             estimate = "{estimate}{stars} ({std.error})", statistic = NULL, output = "markdown", fmt = 4)

## ----m4-f-tests---------------------------------------------------------------
ols_nested_f <- anova(m1_base, m2_tech, m3_full)
knitr::kable(
  ols_nested_f,
  digits = 4,
  caption = "Nested F-tests for Sequential Model Extensions"
)

ols_type2_f <- car::Anova(m3_full, type = 2)
knitr::kable(
  ols_type2_f,
  digits = 4,
  caption = "Joint Significance of Regressor Blocks in Full Model"
)



# =====================================================================
# Module 5. Diagnostics, robustness and simulations
# Author: Anastasiia Perunova. Report section: 7 Diagnostics, 8 Limitations
# =====================================================================

## ----m5-setup, include = FALSE------------------------------------------------
# In m3_full one laptop has leverage 1 (explained in the text below).
diag_lev1 <- which(hatvalues(m3_full) > 0.999)

# Refit m3_full without this laptop and drop empty factor levels.
if (length(diag_lev1) > 0) {
  diag_df0 <- droplevels(df_clean[-diag_lev1, ])
} else {
  diag_df0 <- droplevels(df_clean)
}
rownames(diag_df0) <- NULL   # new row numbers 1, 2, 3, ... (needed for bptest)
diag_m3 <- lm(formula(m3_full), data = diag_df0)

# Helpers for the text
diag_p <- function(p) ifelse(p < 0.001, "p < 0.001", paste0("p = ", formatC(p, format = "f", digits = 3)))
diag_pct <- function(b) round(100 * (exp(b) - 1), 1)
diag_pf <- function(p) ifelse(p < 0.001, "<0.001", formatC(p, format = "f", digits = 3))

# Usual and robust (HC3) results of the refitted model
diag_n <- nobs(diag_m3)
diag_common <- intersect(names(coef(diag_m3)), names(na.omit(coef(m3_full))))
diag_maxdiff <- max(abs(coef(diag_m3)[diag_common] - coef(m3_full)[diag_common]))
diag_vc <- sandwich::vcovHC(diag_m3, type = "HC3")
diag_rob <- lmtest::coeftest(diag_m3, vcov = diag_vc)
diag_usu <- coef(summary(diag_m3))


## ----m5-reset, fig.height = 4, fig.width = 7----------------------------------
diag_res_df <- data.frame(fitted = fitted(diag_m3), resid = resid(diag_m3))
ggplot(diag_res_df, aes(fitted, resid)) +
  geom_point(alpha = 0.3) +
  geom_smooth(method = "loess", formula = y ~ x,
              se = FALSE, colour = "red") +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(title = "Residuals vs fitted values (m3_full)",
       x = "Fitted ln(price)", y = "Residual") +
  theme_minimal(base_size = 12)

diag_reset <- lmtest::resettest(diag_m3, power = 2:3, type = "fitted")
diag_reset


## ----m5-reset-alt-------------------------------------------------------------
diag_m3_sq <- update(diag_m3, . ~ . + I(Ram^2) + I(CPU_freq^2) + I(Weight^2) +
                       I(Inches^2) + I(PrimaryStorage^2))


diag_m3_log <- update(diag_m3, . ~ . - Ram - PrimaryStorage + log(Ram)
                      + log(PrimaryStorage))

diag_alt <- list("m3_full" = diag_m3, "With squares" = diag_m3_sq,
                 "Logs of RAM and storage" = diag_m3_log)
diag_alt_reset <- lapply(diag_alt, lmtest::resettest, power = 2:3,
                         type = "fitted")
diag_alt_tab <- data.frame(
  Model = names(diag_alt),
  RESET_F = sapply(diag_alt_reset, function(r) unname(r$statistic)),
  RESET_p = diag_pf(sapply(diag_alt_reset, function(r) r$p.value)),
  Adj_R2 = sapply(diag_alt, function(m) summary(m)$adj.r.squared),
  AIC = sapply(diag_alt, AIC)
)
knitr::kable(diag_alt_tab, digits = 4, row.names = FALSE,
             caption = "RESET test and fit for three functional forms")


## ----m5-hetero----------------------------------------------------------------
diag_bp <- lmtest::bptest(diag_m3)
diag_white <- lmtest::bptest(diag_m3, ~ fitted(diag_m3)
                             + I(fitted(diag_m3)^2))

diag_het_tab <- data.frame(
  Test = c("Breusch-Pagan", "White (special form)"),
  Statistic = c(unname(diag_bp$statistic),
                unname(diag_white$statistic)),
  df = c(unname(diag_bp$parameter), unname(diag_white$parameter)),
  p_value = diag_pf(c(diag_bp$p.value, diag_white$p.value))
)
knitr::kable(diag_het_tab, digits = 4, row.names = FALSE,
             caption = "Tests for constant error variance")


## ----m5-robust-table----------------------------------------------------------
diag_main <- c("Ram", "Inches", "Weight", "I(ScreenW/100)", "CPU_freq")
diag_main_names <- c("RAM (GB)", "Screen diagonal (inch)", "Weight (kg)",
                     "Screen width (100 px)", "CPU frequency (GHz)")
diag_se_tab <- data.frame(
  Variable = diag_main_names,
  Estimate = diag_usu[diag_main, "Estimate"],
  SE_usual = diag_usu[diag_main, "Std. Error"],
  SE_HC3 = diag_rob[diag_main, "Std. Error"],
  p_usual = diag_pf(diag_usu[diag_main, "Pr(>|t|)"]),
  p_HC3 = diag_pf(diag_rob[diag_main, "Pr(>|t|)"])
)
knitr::kable(diag_se_tab, digits = 4, row.names = FALSE,
             caption = "Usual and robust (HC3) standard errors, m3_full")


## ----m5-robust-change---------------------------------------------------------
diag_change <- data.frame(
  Coefficient = rownames(diag_usu),
  p_usual = diag_usu[, "Pr(>|t|)"],
  p_HC3 = diag_rob[, "Pr(>|t|)"]
)
diag_change <- diag_change[(diag_change$p_usual < 0.05) != (diag_change$p_HC3 < 0.05), ]
if (nrow(diag_change) > 0) {
  diag_change_show <- diag_change
  diag_change_show$p_usual <- diag_pf(diag_change$p_usual)
  diag_change_show$p_HC3 <- diag_pf(diag_change$p_HC3)
  knitr::kable(diag_change_show, row.names = FALSE,
               caption = "Coefficients whose significance at 5% changes under HC3")
}


## ----m5-hypotheses------------------------------------------------------------
diag_h_vars <- c("Ram", "Inches", "Weight", "I(ScreenW/100)")
diag_h_exp <- c("+", "unclear", "-", "+")
diag_h_est <- diag_usu[diag_h_vars, "Estimate"]
diag_h_sig_u <- diag_usu[diag_h_vars, "Pr(>|t|)"] < 0.05
diag_h_sig_r <- diag_rob[diag_h_vars, "Pr(>|t|)"] < 0.05
diag_h_ok <- ifelse(diag_h_exp == "unclear", NA,
                    (diag_h_exp == "+" & diag_h_est > 0) | (diag_h_exp == "-" & diag_h_est < 0))
diag_h_tab <- data.frame(
  Hypothesis = c("H1", "H2", "H3", "H4"),
  Variable = diag_main_names[1:4],
  Expected = diag_h_exp,
  Estimate = round(diag_h_est, 4),
  Significant_usual = ifelse(diag_h_sig_u, "yes", "no"),
  Significant_HC3 = ifelse(diag_h_sig_r, "yes", "no"),
  Result = ifelse(is.na(diag_h_ok), ifelse(diag_h_est > 0, "positive", "negative"),
                  ifelse(diag_h_ok & diag_h_sig_r, "supported",
                         ifelse(!diag_h_ok & diag_h_sig_r, "opposite sign", "not significant")))
)
knitr::kable(diag_h_tab, row.names = FALSE,
             caption = "Hypotheses H1-H4 with usual and HC3 tests")


## ----m5-joint-----------------------------------------------------------------
diag_joint <- function(model, pattern, vc) {
  idx <- grep(pattern, names(coef(model)))
  L <- diag(length(coef(model)))[idx, , drop = FALSE]
  test <- car::linearHypothesis(model, hypothesis.matrix = L,
                                rhs = rep(0, length(idx)), vcov. = vc)
  data.frame(df = length(idx), F = test$F[2], p_value = test[["Pr(>F)"]][2])
}
diag_joint_tab <- rbind(
  cbind(Block = "Laptop type (TypeName)", diag_joint(diag_m3, "^TypeName", diag_vc)),
  cbind(Block = "Brand (Company_grp)", diag_joint(diag_m3, "^Company_grp", diag_vc))
)
diag_joint_show <- diag_joint_tab
diag_joint_show$p_value <- diag_pf(diag_joint_tab$p_value)
knitr::kable(diag_joint_show, digits = 2, row.names = FALSE,
             caption = "Joint tests with HC3 covariance matrix")


## ----m5-normality-vif, fig.height = 3.5, fig.width = 5,fig.show = "hold", out.width = "48%"----
diag_r <- resid(diag_m3)
diag_rz <- (diag_r - mean(diag_r)) / sd(diag_r)
diag_skew <- mean(diag_rz^3)
diag_kurt <- mean(diag_rz^4)

set.seed(2026)
diag_sw_data <- if (length(diag_r) > 5000) sample(diag_r, 5000) else diag_r
diag_sw <- shapiro.test(diag_sw_data)

ggplot(data.frame(r = diag_r), aes(r)) +
  geom_histogram(aes(y = after_stat(density)), bins = 40,
                 fill = "grey70", colour = "white") +
  stat_function(fun = dnorm, args = list(mean = mean(diag_r),
                                         sd = sd(diag_r)), colour = "red") +
  labs(title = "Residuals of m3_full", x = "Residual", y = "Density") +
  theme_minimal(base_size = 12)

ggplot(data.frame(r = diag_r), aes(sample = r)) +
  stat_qq(alpha = 0.4) + stat_qq_line(colour = "red") +
  labs(title = "Normal Q-Q plot",
       x = "Theoretical quantiles", y = "Sample quantiles") +
  theme_minimal(base_size = 12)


## ----m5-vif-------------------------------------------------------------------
# VIF for all variables (GVIF adjusted for the number of dummies)
diag_vif <- car::vif(diag_m3)
diag_vif_tab <- data.frame(
  Variable = rownames(diag_vif),
  GVIF = diag_vif[, "GVIF"],
  Df = diag_vif[, "Df"],
  VIF_adjusted = diag_vif[, "GVIF^(1/(2*Df))"]^2
)
knitr::kable(diag_vif_tab, digits = 2, row.names = FALSE,
             caption = "Variance inflation factors, m3_full")
diag_vif_high <- diag_vif_tab$Variable[diag_vif_tab$VIF_adjusted > 5]


## ----m5-influence, fig.height = 3.5, fig.width = 7----------------------------
diag_k <- length(coef(diag_m3)) - 1
diag_hat <- hatvalues(diag_m3)
diag_cook <- cooks.distance(diag_m3)
diag_hat_cut <- 2 * (diag_k + 1) / diag_n
diag_cook_cut <- 4 / diag_n
diag_idx_cook <- which(diag_cook > diag_cook_cut)

ggplot(data.frame(obs = seq_along(diag_cook), cook = diag_cook), aes(obs, cook)) +
  geom_segment(aes(xend = obs, yend = 0, colour = cook > diag_cook_cut)) +
  geom_hline(yintercept = diag_cook_cut, linetype = "dashed") +
  scale_colour_manual(values = c("grey60", "red"), guide = "none") +
  labs(title = "Cook's distance (m3_full)", x = "Laptop (row)", y = "Cook's distance") +
  theme_minimal(base_size = 12)

diag_m3_nocook <- update(diag_m3, data = droplevels(diag_df0[-diag_idx_cook, ]))
diag_m3_noout <- update(diag_m3, data = droplevels(diag_df0[!diag_df0$price_outlier, ]))

diag_inf_tab <- data.frame(
  Variable = diag_main_names[1:4],
  All_laptops = coef(diag_m3)[diag_h_vars],
  No_high_Cook = coef(diag_m3_nocook)[diag_h_vars],
  No_price_outlier = coef(diag_m3_noout)[diag_h_vars],
  p_all = diag_usu[diag_h_vars, "Pr(>|t|)"],
  p_no_Cook = coef(summary(diag_m3_nocook))[diag_h_vars, "Pr(>|t|)"],
  p_no_outlier = coef(summary(diag_m3_noout))[diag_h_vars, "Pr(>|t|)"]
)
diag_inf_show <- diag_inf_tab
diag_inf_show[, 5:7] <- lapply(diag_inf_tab[, 5:7], diag_pf)
knitr::kable(diag_inf_show, digits = 4, row.names = FALSE,
             caption = "Main coefficients: all laptops, without high Cook's distance, without price outliers")

diag_same_cook <- all(sign(diag_inf_tab$No_high_Cook) == sign(diag_inf_tab$All_laptops) &
                        (diag_inf_tab$p_no_Cook < 0.05) == (diag_inf_tab$p_all < 0.05))


## ----m5-std, fig.height = 3.5, fig.width = 7----------------------------------
diag_z <- function(x) as.numeric(scale(x))
diag_std <- diag_df0 %>%
  mutate(ln_price_z = diag_z(ln_price), Ram_z = diag_z(Ram), Inches_z = diag_z(Inches),
         Weight_z = diag_z(Weight), ScreenW_z = diag_z(ScreenW),
         CPU_freq_z = diag_z(CPU_freq), PrimaryStorage_z = diag_z(PrimaryStorage))

diag_m3_std <- lm(ln_price_z ~ Ram_z + Inches_z + Weight_z + ScreenW_z + CPU_freq_z +
                    PrimaryStorage_z + IPSpanel + Touchscreen + CPU_company + GPU_company +
                    PrimaryStorageType + TypeName + Company_grp, data = diag_std)

diag_beta_vars <- c("Ram_z", "Inches_z", "Weight_z", "ScreenW_z", "CPU_freq_z", "PrimaryStorage_z")
diag_beta_se <- sqrt(diag(sandwich::vcovHC(diag_m3_std, type = "HC3")))[diag_beta_vars]
diag_beta <- data.frame(
  Variable = c("RAM", "Screen diagonal", "Weight", "Screen width", "CPU frequency", "Storage size"),
  Beta = coef(diag_m3_std)[diag_beta_vars]
)
diag_beta$Low <- diag_beta$Beta - 1.96 * diag_beta_se
diag_beta$High <- diag_beta$Beta + 1.96 * diag_beta_se

ggplot(diag_beta, aes(x = reorder(Variable, abs(Beta)), y = Beta)) +
  geom_col(fill = "steelblue") +
  geom_errorbar(aes(ymin = Low, ymax = High), width = 0.25) +
  geom_hline(yintercept = 0) +
  coord_flip() +
  labs(title = "Standardized coefficients (95% HC3 interval)", x = NULL,
       y = "Change in ln(price), in standard deviations") +
  theme_minimal(base_size = 12)


## ----m5-interactions----------------------------------------------------------
diag_df <- diag_df0 %>%
  mutate(Ram_c = Ram - mean(Ram),
         ScreenW_c = ScreenW / 100 - mean(ScreenW / 100),
         Weight_c = Weight - mean(Weight))

m4_inter <- lm(ln_price ~ Ram_c + Inches + Weight_c + ScreenW_c + CPU_freq + PrimaryStorage +
                 IPSpanel + Touchscreen + CPU_company + GPU_company + PrimaryStorageType +
                 TypeName + Company_grp + Ram_c:ScreenW_c + Weight_c:TypeName,
               data = diag_df)

diag_vc4 <- sandwich::vcovHC(m4_inter, type = "HC3")
diag_int_tab <- rbind(
  cbind(Interaction = "RAM x screen width", diag_joint(m4_inter, "^Ram_c:ScreenW_c$", diag_vc4)),
  cbind(Interaction = "Weight x laptop type", diag_joint(m4_inter, "^Weight_c:TypeName", diag_vc4)),
  cbind(Interaction = "Both together", diag_joint(m4_inter, ":", diag_vc4))
)
diag_int_show <- diag_int_tab
diag_int_show$p_value <- diag_pf(diag_int_tab$p_value)
knitr::kable(diag_int_show, digits = 2, row.names = FALSE,
             caption = "Joint tests of the interaction terms (HC3)")

diag_int_anova <- anova(diag_m3, m4_inter)
diag_int_anova


## ----m5-marginal--------------------------------------------------------------
diag_me_lin <- function(model, g, V) {
  est <- sum(coef(model)[names(g)] * g)
  se <- sqrt(as.numeric(t(g) %*% V[names(g), names(g)] %*% g))
  c(effect = est, se = se, low = est - 1.96 * se, high = est + 1.96 * se)
}

diag_w_values <- c("HD (1366)" = 1366, "Full HD (1920)" = 1920, "QHD (2560)" = 2560, "4K (3840)" = 3840)
diag_w_c <- diag_w_values / 100 - mean(diag_df0$ScreenW / 100)
diag_me_ram <- t(sapply(diag_w_c, function(s)
  diag_me_lin(m4_inter, c("Ram_c" = 1, "Ram_c:ScreenW_c" = s), diag_vc4)))
diag_me_ram_tab <- data.frame(
  Screen = names(diag_w_values),
  Laptops = sapply(diag_w_values, function(w) sum(diag_df0$ScreenW == w)),
  Effect_pct = diag_pct(diag_me_ram[, "effect"]),
  Low_pct = diag_pct(diag_me_ram[, "low"]),
  High_pct = diag_pct(diag_me_ram[, "high"])
)
knitr::kable(diag_me_ram_tab, row.names = FALSE,
             caption = "Price effect of +1 GB RAM (%), by screen width, with 95% HC3 interval")

diag_types <- levels(diag_df0$TypeName)
diag_me_w <- t(sapply(diag_types, function(tp) {
  g <- c("Weight_c" = 1)
  if (tp != diag_types[1]) g <- c(g, setNames(1, paste0("Weight_c:TypeName", tp)))
  diag_me_lin(m4_inter, g, diag_vc4)
}))
diag_me_w_tab <- data.frame(
  Type = diag_types,
  Laptops = as.vector(table(diag_df0$TypeName)),
  Effect_pct = diag_pct(diag_me_w[, "effect"]),
  Low_pct = diag_pct(diag_me_w[, "low"]),
  High_pct = diag_pct(diag_me_w[, "high"])
)
knitr::kable(diag_me_w_tab, row.names = FALSE,
             caption = "Price effect of +1 kg weight (%), by laptop type, with 95% HC3 interval")


## ----m5-me-plot, fig.height = 3.5, fig.width = 7------------------------------
diag_w_grid <- seq(min(diag_df$ScreenW_c), max(diag_df$ScreenW_c), length.out = 100)
diag_me_curve <- as.data.frame(t(sapply(diag_w_grid, function(s)
  diag_me_lin(m4_inter, c("Ram_c" = 1, "Ram_c:ScreenW_c" = s), diag_vc4))))
diag_me_curve$ScreenW <- (diag_w_grid + mean(diag_df0$ScreenW / 100)) * 100

ggplot(diag_me_curve, aes(ScreenW, 100 * (exp(effect) - 1))) +
  geom_ribbon(aes(ymin = 100 * (exp(low) - 1), ymax = 100 * (exp(high) - 1)),
              alpha = 0.2, fill = "steelblue") +
  geom_line(colour = "steelblue", linewidth = 1) +
  geom_rug(data = diag_df0, aes(x = ScreenW), inherit.aes = FALSE, alpha = 0.2) +
  labs(title = "Price effect of +1 GB RAM by screen width",
       x = "Screen width (pixels)", y = "Effect on price (%)") +
  theme_minimal(base_size = 12)


## ----m5-compare---------------------------------------------------------------
diag_cmp <- list("m1_base" = lm(formula(m1_base), data = diag_df0),
                 "m2_tech" = lm(formula(m2_tech), data = diag_df0),
                 "m3_full" = diag_m3,
                 "m4_inter" = m4_inter)
diag_cmp_tab <- data.frame(
  Model = names(diag_cmp),
  Parameters = sapply(diag_cmp, function(m) length(coef(m))),
  Adj_R2 = sapply(diag_cmp, function(m) summary(m)$adj.r.squared),
  AIC = sapply(diag_cmp, AIC),
  BIC = sapply(diag_cmp, BIC)
)
knitr::kable(diag_cmp_tab, digits = 3, row.names = FALSE,
             caption = "Model comparison on the same laptops")

diag_cmp_anova <- anova(diag_cmp[[1]], diag_cmp[[2]], diag_cmp[[3]], diag_cmp[[4]])
knitr::kable(diag_cmp_anova, digits = 4, caption = "Nested F-tests, m1_base to m4_inter")

diag_step <- step(diag_m3, direction = "backward", trace = 0)
diag_dropped <- setdiff(attr(terms(diag_m3), "term.labels"), attr(terms(diag_step), "term.labels"))


## ----m5-simulation------------------------------------------------------------
set.seed(2026)

diag_lv <- function(var, value) factor(value, levels = levels(diag_df0[[var]]))
diag_scen <- data.frame(
  Scenario = c("Budget office", "Mid-range", "Ultrabook", "Gaming"),
  Ram = c(4, 8, 16, 16),
  Inches = c(15.6, 15.6, 13.3, 15.6),
  Weight = c(2.2, 2.0, 1.3, 2.6),
  ScreenW = c(1366, 1920, 1920, 1920),
  CPU_freq = c(2.0, 2.5, 2.7, 2.8),
  PrimaryStorage = c(500, 256, 512, 512),
  IPSpanel = diag_lv("IPSpanel", c("No", "Yes", "Yes", "Yes")),
  Touchscreen = diag_lv("Touchscreen", c("No", "No", "No", "No")),
  CPU_company = diag_lv("CPU_company", c("Intel", "Intel", "Intel", "Intel")),
  GPU_company = diag_lv("GPU_company", c("Intel", "Nvidia", "Intel", "Nvidia")),
  PrimaryStorageType = diag_lv("PrimaryStorageType", c("HDD", "SSD", "SSD", "SSD")),
  TypeName = diag_lv("TypeName", c("Notebook", "Notebook", "Ultrabook", "Gaming")),
  Company_grp = diag_lv("Company_grp", c("Dell", "Lenovo", "Dell", "Asus"))
)

diag_X <- model.matrix(delete.response(terms(diag_m3)), diag_scen)

diag_draws <- MASS::mvrnorm(5000, coef(diag_m3), diag_vc)
diag_lnp <- diag_X %*% t(diag_draws)

diag_smear <- mean(exp(resid(diag_m3)))

diag_eps <- sample(resid(diag_m3), 5000, replace = TRUE)

diag_sim_tab <- data.frame(
  Scenario = factor(diag_scen$Scenario, levels = diag_scen$Scenario),
  Expected_price = as.vector(exp(diag_X %*% coef(diag_m3))) * diag_smear,
  Avg_low = apply(exp(diag_lnp) * diag_smear, 1, quantile, 0.025),
  Avg_high = apply(exp(diag_lnp) * diag_smear, 1, quantile, 0.975),
  New_low = apply(exp(sweep(diag_lnp, 2, diag_eps, "+")), 1, quantile, 0.025),
  New_high = apply(exp(sweep(diag_lnp, 2, diag_eps, "+")), 1, quantile, 0.975)
)
knitr::kable(diag_sim_tab, digits = 0, row.names = FALSE,
             caption = "Predicted prices in euros with 95% intervals")


## ----m5-whatif----------------------------------------------------------------
set.seed(2026)

diag_scen2 <- diag_scen[c(2, 2), ]
diag_scen2$Ram <- c(8, 16)
diag_X2 <- model.matrix(delete.response(terms(diag_m3)), diag_scen2)
diag_p2 <- exp(diag_X2 %*% t(diag_draws)) * diag_smear

diag_diff_eur <- diag_p2[2, ] - diag_p2[1, ]
diag_diff_pct <- 100 * (diag_p2[2, ] / diag_p2[1, ] - 1)
diag_whatif <- data.frame(
  Measure = c("Price with 8 GB (euros)", "Price with 16 GB (euros)", "Difference (euros)", "Difference (%)"),
  Estimate = c(mean(diag_p2[1, ]), mean(diag_p2[2, ]), mean(diag_diff_eur), mean(diag_diff_pct)),
  Low = c(quantile(diag_p2[1, ], 0.025), quantile(diag_p2[2, ], 0.025),
          quantile(diag_diff_eur, 0.025), quantile(diag_diff_pct, 0.025)),
  High = c(quantile(diag_p2[1, ], 0.975), quantile(diag_p2[2, ], 0.975),
           quantile(diag_diff_eur, 0.975), quantile(diag_diff_pct, 0.975))
)
knitr::kable(diag_whatif, digits = 1, row.names = FALSE,
             caption = "What-if: mid-range laptop with 8 GB and 16 GB RAM")


## ----m5-sim-plots, fig.height = 4, fig.width = 6, fig.show = "hold", out.width = "48%"----
diag_pred_df <- data.frame(actual = diag_df0$Price_euros,
                           predicted = exp(fitted(diag_m3)) * diag_smear)
diag_worst <- which.max(diag_pred_df$predicted / diag_pred_df$actual)
ggplot(diag_pred_df, aes(predicted, actual)) +
  geom_point(alpha = 0.3) +
  geom_abline(slope = 1, intercept = 0, colour = "red") +
  labs(title = "Actual vs predicted price", x = "Predicted price (euros)", y = "Actual price (euros)") +
  theme_minimal(base_size = 12)

ggplot(diag_sim_tab, aes(x = Scenario)) +
  geom_linerange(aes(ymin = New_low, ymax = New_high), colour = "grey60", linewidth = 3) +
  geom_pointrange(aes(y = Expected_price, ymin = Avg_low, ymax = Avg_high), colour = "steelblue") +
  labs(title = "Predicted price by scenario",
       subtitle = "Blue: average laptop (95%). Grey: one new laptop (95%).",
       x = NULL, y = "Price (euros)") +
  theme_minimal(base_size = 12)


## ----m5-summary---------------------------------------------------------------
diag_sum_tab <- data.frame(
  Check = c("Functional form (RESET)", "Constant variance (Breusch-Pagan, White)",
            "Normal residuals (Shapiro-Wilk, Q-Q plot)", "Multicollinearity (VIF)",
            "Influential laptops (Cook's distance)", "Interactions"),
  Result = c(
    paste0("F = ", round(diag_reset$statistic, 1), ", ", diag_p(diag_reset$p.value)),
    paste0("BP ", diag_p(diag_bp$p.value), "; White ", diag_p(diag_white$p.value)),
    paste0("W = ", round(diag_sw$statistic, 3), ", ", diag_p(diag_sw$p.value)),
    paste0("max adjusted VIF = ", round(max(diag_vif_tab$VIF_adjusted), 1)),
    paste0(length(diag_idx_cook), " laptops above 4/N"),
    paste0("joint F = ", round(diag_int_anova$F[2], 1), ", ", diag_p(diag_int_anova[["Pr(>F)"]][2]))),
  What_we_did = c(
    "Tested squares and logs; kept m3_full as the main model",
    "Used HC3 standard errors; main conclusions checked",
    ifelse(diag_sw$p.value < 0.05, "Departure is small; large sample, no action", "No action needed"),
    "Kept Inches and Weight (main regressors)",
    "Re-estimated without them; results compared",
    "Added m4_inter; used as an extension of m3_full")
)
knitr::kable(diag_sum_tab, row.names = FALSE, caption = "Summary of diagnostic checks")



# =====================================================================
# Numbers for the Conclusion
# Author: Yelyzaveta Sholomova. Report section: 9 Conclusion
# =====================================================================

## ----m1c-numbers, include = FALSE---------------------------------------------
# robust SE (HC3) for the full model
# one laptop has leverage 1 in m3_full, so HC3 needs the model without it (same coefficients)
concl_lev1 <- which(hatvalues(m3_full) > 0.999)
concl_m3 <- lm(formula(m3_full), data = droplevels(df_clean[-concl_lev1, ]))
concl_rob <- lmtest::coeftest(concl_m3, vcov = sandwich::vcovHC(concl_m3, type = "HC3"))
concl_b <- coef(m3_full)
concl_p <- concl_rob[, 4]

# log-level model: % change in price = 100 * (exp(b) - 1)
concl_pct <- function(b) {
  round(100 * (exp(b) - 1), 1)
}

# how p-values are written in the text
concl_pv <- function(p) {
  if (p < 0.001) {
    "p < 0.001"
  } else {
    paste("p =", format(round(p, 3), nsmall = 3))
  }
}

# ScreenW is in hundreds of pixels, HD (1366) -> Full HD (1920) is 5.54 units
concl_hd_fhd <- concl_pct((1920 - 1366) / 100 * concl_b["I(ScreenW/100)"])

# full model again but without the price outliers from the Data section
concl_no_out <- lm(formula(m3_full), data = df_clean[!df_clean$price_outlier, ])
concl_b_no <- coef(concl_no_out)

# adjusted R2 of the three models
concl_r2 <- round(c(summary(m1_base)$adj.r.squared,
                    summary(m2_tech)$adj.r.squared,
                    summary(m3_full)$adj.r.squared), 2)



# =====================================================================
# Figures for the LaTeX report (report/figures/)
# Author: Oleh Verbivskyi. Same plots as above, with one common style,
# saved as PDF files for report/main.tex. Uses the objects created above.
# =====================================================================

fig_dir <- here::here("report", "figures")
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)
fig <- function(name) file.path(fig_dir, name)

fig_th <- theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold", size = 11),
        panel.grid.minor = element_blank())
fig_col <- "#2C5F8A"
fig_red <- "#C0392B"

# Figure 1. Distribution of price
ggsave(fig("price_hist_a.pdf"), width = 4, height = 3,
       ggplot(df_clean, aes(Price_euros)) +
         geom_histogram(bins = 30, fill = fig_col, colour = "white") +
         labs(title = "(a) Price, euros", x = "Price, euros", y = "Number of laptops") + fig_th)
ggsave(fig("price_hist_b.pdf"), width = 4, height = 3,
       ggplot(df_clean, aes(ln_price)) +
         geom_histogram(bins = 30, fill = fig_col, colour = "white") +
         labs(title = "(b) Log price", x = "ln(price)", y = "Number of laptops") + fig_th)

# Figure 2. Log price against the four main regressors
fig_scatter <- function(v, lab, title) {
  ggplot(df_clean, aes(.data[[v]], ln_price)) +
    geom_point(alpha = 0.25, size = 1) +
    geom_smooth(method = "lm", formula = y ~ x, colour = fig_red, linewidth = 0.8) +
    labs(title = title, x = lab, y = "ln(price)") + fig_th
}
ggsave(fig("scatter_ram.pdf"), fig_scatter("Ram", "RAM, GB", "(a) RAM"), width = 4, height = 3)
ggsave(fig("scatter_inches.pdf"), fig_scatter("Inches", "Screen diagonal, inches", "(b) Screen diagonal"), width = 4, height = 3)
ggsave(fig("scatter_weight.pdf"), fig_scatter("Weight", "Weight, kg", "(c) Weight"), width = 4, height = 3)
ggsave(fig("scatter_screenw.pdf"), fig_scatter("ScreenW", "Screen width, pixels", "(d) Screen width"), width = 4, height = 3)

# Figure 3. Log price by laptop type and brand
ggsave(fig("box_type.pdf"), width = 4, height = 3.4,
       ggplot(df_clean, aes(reorder(TypeName, ln_price, median), ln_price)) +
         geom_boxplot(fill = "#DCE6F0", outlier.size = 0.8) + coord_flip() +
         labs(title = "(a) By laptop type", x = NULL, y = "ln(price)") + fig_th)
ggsave(fig("box_brand.pdf"), width = 4, height = 3.4,
       ggplot(df_clean, aes(reorder(Company_grp, ln_price, median), ln_price)) +
         geom_boxplot(fill = "#DCE6F0", outlier.size = 0.8) + coord_flip() +
         labs(title = "(b) By brand", x = NULL, y = "ln(price)") + fig_th)

# Figure 4. Correlation matrix
pdf(fig("corrplot.pdf"), width = 5, height = 5)
corrplot(cor_matrix, method = "color", addCoef.col = "black", tl.col = "black", tl.srt = 45,
         col = colorRampPalette(c("#B2182B", "white", "#2166AC"))(200), number.cex = 0.85)
dev.off()

# Figure 5. Residuals against fitted values
ggsave(fig("resid_fitted.pdf"), width = 6.5, height = 3.2,
       ggplot(diag_res_df, aes(fitted, resid)) +
         geom_point(alpha = 0.25, size = 1) +
         geom_smooth(method = "loess", formula = y ~ x, se = FALSE, colour = fig_red) +
         geom_hline(yintercept = 0, linetype = "dashed") +
         labs(x = "Fitted ln(price)", y = "Residual") + fig_th)

# Figure 6. Residual histogram and Q-Q plot
ggsave(fig("resid_hist.pdf"), width = 4, height = 3.2,
       ggplot(data.frame(r = diag_r), aes(r)) +
         geom_histogram(aes(y = after_stat(density)), bins = 40, fill = "grey75", colour = "white") +
         stat_function(fun = dnorm, args = list(mean = mean(diag_r), sd = sd(diag_r)), colour = fig_red) +
         labs(title = "(a) Histogram of residuals", x = "Residual", y = "Density") + fig_th)
ggsave(fig("resid_qq.pdf"), width = 4, height = 3.2,
       ggplot(data.frame(r = diag_r), aes(sample = r)) +
         stat_qq(alpha = 0.35, size = 1) + stat_qq_line(colour = fig_red) +
         labs(title = "(b) Normal Q-Q plot", x = "Theoretical quantiles", y = "Sample quantiles") + fig_th)

# Figure 7. Cook's distance
ggsave(fig("cooks.pdf"), width = 6.5, height = 2.8,
       ggplot(data.frame(obs = seq_along(diag_cook), cook = diag_cook), aes(obs, cook)) +
         geom_segment(aes(xend = obs, yend = 0, colour = cook > diag_cook_cut)) +
         geom_hline(yintercept = diag_cook_cut, linetype = "dashed") +
         scale_colour_manual(values = c("grey65", fig_red), guide = "none") +
         labs(x = "Laptop (row)", y = "Cook's distance") + fig_th)

# Figure 8. Standardized coefficients
ggsave(fig("std_coefs.pdf"), width = 6.5, height = 3,
       ggplot(diag_beta, aes(reorder(Variable, abs(Beta)), Beta)) +
         geom_col(fill = fig_col, width = 0.65) +
         geom_errorbar(aes(ymin = Low, ymax = High), width = 0.25) +
         geom_hline(yintercept = 0) + coord_flip() +
         labs(x = NULL, y = "Change in ln(price), in standard deviations") + fig_th)

# Figure 9. Price effect of +1 GB RAM by screen width
ggsave(fig("me_ram.pdf"), width = 6.5, height = 3.2,
       ggplot(diag_me_curve, aes(ScreenW, 100 * (exp(effect) - 1))) +
         geom_ribbon(aes(ymin = 100 * (exp(low) - 1), ymax = 100 * (exp(high) - 1)),
                     alpha = 0.2, fill = fig_col) +
         geom_line(colour = fig_col, linewidth = 1) +
         geom_rug(data = diag_df0, aes(x = ScreenW), inherit.aes = FALSE, alpha = 0.2) +
         labs(x = "Screen width (pixels)", y = "Effect of +1 GB RAM on price (%)") + fig_th)

# Figure 10. Actual vs predicted price and price scenarios
ggsave(fig("actual_pred.pdf"), width = 4, height = 3.4,
       ggplot(diag_pred_df, aes(predicted, actual)) +
         geom_point(alpha = 0.25, size = 1) +
         geom_abline(slope = 1, intercept = 0, colour = fig_red) +
         labs(title = "(a) Actual vs predicted price", x = "Predicted price, euros",
              y = "Actual price, euros") + fig_th)
fig_sim <- diag_sim_tab
levels(fig_sim$Scenario)[levels(fig_sim$Scenario) == "Budget office"] <- "Budget\noffice"
ggsave(fig("scenarios.pdf"), width = 4, height = 3.4,
       ggplot(fig_sim, aes(x = Scenario)) +
         geom_linerange(aes(ymin = New_low, ymax = New_high), colour = "grey75", linewidth = 4) +
         geom_pointrange(aes(y = Expected_price, ymin = Avg_low, ymax = Avg_high),
                         colour = fig_col, size = 0.4, linewidth = 1) +
         labs(title = "(b) Predicted price by scenario", x = NULL, y = "Price, euros") + fig_th)
