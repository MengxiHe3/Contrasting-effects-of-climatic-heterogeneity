#===============================
# 1. Load required packages
#===============================
library(robustbase)
library(car)
library(piecewiseSEM)
library(ggplot2)
library(ggbreak)
library(openxlsx)
library(dplyr)
library(broom)
library(officer)
library(flextable)
library(lme4)
library(lmerTest)


#===============================
# 2. Data cleaning and standardization
#===============================
data_all1 <- read.xlsx("D:/SHDI-RWI(SPEI)/Regression_Q25R.xlsx", sheet = 1)
data_all1$DI <- -data_all1$DI

data_all <- data_all1 %>%
  filter(
    Rt      >= 0
  )
cols_to_scale <- 9:15
data_all[, cols_to_scale] <- scale(data_all[, cols_to_scale])

#===============================
# 3. Multivariate mixed-effects models
#===============================
fit_full_Rt <- lmer(
  log(Rt) ~ shdi + DI + TMP + PET + FCC + DEM +
    (1 | Collection_Name),
  data = data_all,
  REML = TRUE
)
summary(fit_full_Rt)

fit_full_Rs <- lmer(
  log(Rs_pnas+1) ~ shdi + DI + TMP + PET + FCC + DEM +
    (1 | Collection_Name),
  data = data_all,
  REML = TRUE
)
summary(fit_full_Rs)

summary_full_Rt_df <- as.data.frame(summary(fit_full_Rt)$coefficients)
confint_full_Rt_df <- as.data.frame(confint(fit_full_Rt, level = 0.95))
summary_full_Rs_df <- as.data.frame(summary(fit_full_Rs)$coefficients)
confint_full_Rs_df <- as.data.frame(confint(fit_full_Rs, level = 0.95))

summary_full_Rt_df[] <- lapply(summary_full_Rt_df, function(x) round(x, 10))
confint_full_Rt_df[] <- lapply(confint_full_Rt_df, function(x) round(x, 10))
summary_full_Rs_df[] <- lapply(summary_full_Rs_df, function(x) round(x, 10))
confint_full_Rs_df[] <- lapply(confint_full_Rs_df, function(x) round(x, 10))

summary_full_Rt_df$Variable <- rownames(summary_full_Rt_df)
confint_full_Rt_df$Variable <- rownames(confint_full_Rt_df)
summary_full_Rs_df$Variable <- rownames(summary_full_Rs_df)
confint_full_Rs_df$Variable <- rownames(confint_full_Rs_df)

doc <- read_docx()
doc <- doc %>%
  body_add_par("(Resistance ) All果：", style = "heading 2") %>%
  body_add_flextable(flextable(summary_full_Rt_df)) %>%
  body_add_par("95% CIs：", style = "heading 2") %>%
  body_add_flextable(flextable(confint_full_Rt_df)) %>%
  body_add_par(" (Resilience) All：", style = "heading 2") %>%
  body_add_flextable(flextable(summary_full_Rs_df)) %>%
  body_add_par("95% CIs：", style = "heading 2") %>%
  body_add_flextable(flextable(confint_full_Rs_df))

print(doc, target = "Regression_Result_Q25R.docx")