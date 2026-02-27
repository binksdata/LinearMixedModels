# PART 1

sex  <- c("female","female","female", "male","male","male")
age  <- c(21, 34, 48, 34, 38, 55)
pitch <- c(255, 247, 239, 135, 120, 105)

dat = data.frame(sex, age ,pitch)


dat.lm <- lm(pitch ~ sex, dat)
summary(dat.lm)



mean(dat[dat$sex=="female",]$pitch)

dat$sex <- factor(dat$sex, levels = c("male", "female"))

dat.lm2 <- lm(pitch ~ age, dat)
summary(dat.lm2)

dat.lm2.fit <- fitted(dat.lm2)
dat.lm2.res <- residuals(dat.lm2)

# Plot residuals vs fitted
plot(dat.lm2.fit, dat.lm2.res,
     xlab = "Fitted Values",
     ylab = "Residuals")
abline(h = 0, col = "red", lwd = 2)


qqnorm(dat.lm2.res)
qqline(dat.lm2.res, col = "red")   

plot(fitted(dat.lm2), residuals(dat.lm2))


# PART 2 - we introduce random effects
data <- read.csv("politeness.csv", header = TRUE)

# install.packages(c("ggplot2", "lme4"))
library(lme4)
library(ggplot2)


# PART 2


#  ┌───────────────────────────────────────────────────────────┐
#  │                        MIXED MODEL                        │
#  └───────────────────────────────────────────────────────────┘
#
#                           y_ijk
#                             ▲
#                             │
#                     (ε_ijk ~ N(0,σ²))
#                             │
#            ┌────────────────┴─────────────────┐
#            │                                  │
#   ┌────────┴─────────┐               ┌────────┴─────────┐
#   │  SUBJECT j       │               │  SCENARIO k      │
#   │  b0_j   b1_j     │               │  b0_k    b1_k    │
#   │  (random eff.)   │               │  (random eff.)   │
#   └────────┬─────────┘               └────────┬─────────┘
#            │                                   │
#            └───────────────┬───────────────────┘
#                            │
#                  ┌─────────▼──────────┐
#                  │     FIXED PART     │
#                  │ β0 + β1*att + β2*g │
#                  └─────────┬──────────┘
#                            │
#                 attitude, gender predictors
#
#     y_ijk = (β0 + b0_j + b0_k)
#           + (β1 + b1_j + b1_k)*attitude_ijk
#           + β2*gender_ijk
#           + ε_ijk




attach(data)

plot(frequency)
hist(frequency)
boxplot(frequency)

boxplot(frequency ~ gender)
boxplot(frequency ~ attitude)
boxplot(frequency ~ scenario)
boxplot(frequency ~ subject)
boxplot(frequency ~ attitude * gender)


qplot(attitude, frequency, facets = . ~ subject, colour = subject, geom = "boxplot", data = data) + theme_bw()

with(data, aggregate(frequency ~ subject, FUN='mean'))

data.lmm1 = lmer(frequency ~ attitude +
                          (1|subject), data=data)
summary(data.lmm1)

data.lmm2 = lmer(frequency ~ attitude + (1|subject)
                   + (1|scenario), data=data)
summary(data.lmm2)


data.lmm2null = lmer(frequency ~ attitude + (1|subject), REML = FALSE, data=data)
data.lmm2full = lmer(frequency ~ attitude + (1|subject)
                 + (1|scenario), REML = FALSE, data=data)
anova(data.lmm2null, data.lmm2full)

data.lmm3 = lmer(frequency ~ attitude + gender +(1|subject)
                 + (1|scenario), data=data)
summary(data.lmm3)



data.lmm3null = lmer(frequency ~ attitude  +(1|subject)
                 + (1|scenario), REML = FALSE, data=data)
data.lmm3full = lmer(frequency ~ attitude + gender +(1|subject)
                 + (1|scenario), REML= FALSE, data=data)
anova(data.lmm3null, data.lmm3full)

coef(data.lmm3)



# frequency_ijk = β0 * 1
#                  + β1 * attitude_ijk
#                  + β2 * gender_ijk
#                  + b0_subject(j)  * 1
#                  + b1_subject(j)  * attitude_ijk
#                  + b0_scenario(k) * 1
#                  + ε_ijk
#
# attitude_ijk : binary (e.g., 0 = informal, 1 = polite)
#
# β0 : fixed intercept (mean frequency for the reference group:
#                       attitude = 0, gender = reference level)
# β1 : fixed effect of attitude (difference in mean frequency
#                                between attitude = 1 vs 0, at reference gender)
# β2 : fixed effect of gender (difference from reference gender, at attitude = 0)
#
# b0_subject(j) : random intercept for subject j
#                 (subject j's deviation from β0; how high/low j is overall)
# b1_subject(j) : random slope for attitude for subject j
#                 (subject j's deviation from β1; how much the attitude effect
#                  differs for this subject)
#
# b0_subject(j) and b1_subject(j) typically assumed bivariate normal with
#   mean (0, 0), variances τ0_subject², τ1_subject², and covariance τ01_subject.
#
# b0_scenario(k) ~ N(0, τ_scenario²) : random intercept for scenario k
#
# ε_ijk ~ N(0, σ²), i.i.d. : residual errors are independent and identically distributed


data.lmm4b = lmer(frequency ~ attitude + gender + (1+attitude|subject)
                 + (1+attitude|scenario), data=data)
summary(data.lmm4b)

coef(data.lmm4b)


data.lmm4c = lmer(frequency ~ attitude + gender + (1|subject)
                  + (1+attitude|scenario), data=data)
summary(data.lmm4c)



data.lmm3ml <- lmer(frequency ~ attitude + gender +(1|subject)
                    + (1|scenario), REML = FALSE , data=data)
data.lmm4ml <- lmer(frequency ~ attitude + gender +(1+attitude|subject)
                    + (1+attitude|scenario), REML = FALSE , data=data)
anova(data.lmm3ml, data.lmm4ml)

# Diagnostics
res <- ranef(data.lmm4b)
res.subject <- res$subject

hist(res.subject[, "(Intercept)"],
     main = "Histogram of Subject Random Intercepts",
     xlab = "Random Intercept (Subject)")


qqnorm(res.subject[, "(Intercept)"],
       main = "QQ-Plot of Subject Random Intercepts")
qqline(res.subject[, "(Intercept)"])


hist(res.subject[, "attitudepol"],
     main = "Histogram of Subject Random Slopes (attitude)",
     xlab = "Random Slope (Subject - attitude)")


qqnorm(res.subject[, "attitudepol"],
       main = "QQ-Plot of Subject Random Slopes (attitude)")
qqline(res.subject[, "attitudepol"])

