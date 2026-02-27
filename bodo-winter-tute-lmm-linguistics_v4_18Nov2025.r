# PART 1
# PART 1 A - we enter 6 observations

# We will create a dataset consisting of 6 observations and variables. 

sex  <- c("female","female","female", "male","male","male")
age  <- c(21, 34, 48, 34, 38, 55)
pitch <- c(255, 247, 239, 135, 120, 105)

# or you can do that
#sex = c(rep("female",3),rep("male",3))

dat = data.frame(sex, age ,pitch)

dat

##summary(lm(pitch ~ sex+age, dat))

# We first examine the relationship between pitch and sex.
# The model is written as pitch ~ sex (pitch = dependent variable, sex = independent variable).
# Many other factors could influence pitch (age, personality, dialect, etc.).
# pitch ~ sex + ε.
# The ε (epsilon) represents all unmeasured or uncontrolled random influences on pitch.
# the sex here is fixed effect, systematic, and structural part of our model

# pitch_i = β0 + β1 * sex_i + ε_i
# β0 : fixed intercept (mean pitch for reference sex)
# β1 : fixed effect of sex (difference between sexes)
# ε_i ~ N(0, σ²), i.i.d. : residual error for individual i

?lm

# Let us run a Linear Model using this dataset
dat.lm <- lm(pitch ~ sex, dat)
summary(dat.lm)
#options(scipen = 3)


# residuals - if more observations, we get distribution of the residuals
#Residuals:
#         1          2          3          4          5          6 
# 8.000e+00 -5.001e-16 -8.000e+00  1.500e+01  3.881e-16 -1.500e+01 


# Multiple R-squared:  0.9767,	
# Adjusted R-squared:  0.9708 

# We say that 97.67% of the variation is explained by our model
# (variation in pitch is explained by sex variable)
# The adjusted takes into account how many variables we used, and so here it is quite close, but we use this penalise for the use of additional fixed effects/variables

# F-statistic: 167.4 on 1 and 4 DF,  p-value: 0.0002058
# depending on a significance level the model overall is significance or not, 
# we could different significance levels
# Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
# R shows several significance levels; in Intro Stats we usually use 0.05.
# A p-value is computed assuming the null hypothesis is true.
# Here the null is that sex has no effect on pitch.
# The very small p-value makes this unlikely, so we reject the null hypothesis.
# notice we have two places where p-value is
# at the bottom, for the overall model
# and next to the coefficient representing sex variable
# and because we only have one fixed effect here, those two are the same
# if we were to add more independent variables, then the model p-value would be different
# as it accounts for more variables


# Coefficients:
# Estimate Std. Error t value Pr(>|t|)    
# (Intercept)  247.000      6.940   35.59 0.00000372 ***
# sexmale     -127.000      9.815  -12.94   0.000206 ***

# Intercept is 247 Hz - if we set the other variable to zero, this is an average of pitch for females

mean(dat[dat$sex=="female",]$pitch)
#mean(dat[dat$sex=="male",]$pitch)

# sexmale is negative, if we take
247 - 127 = 120

# which is an average of pitch for males

mean(dat[dat$sex=="male",]$pitch)

# The intercept represents the estimated mean pitch for females (the reference group).
# The sexmale coefficient represents the difference between males and females.
# Moving from female to male reduces pitch from 247 to 120 Hz, a drop of 127 Hz on average.
# Here, sexmale = 0 for females and 1 for males, so one dummy variable is sufficient for two categories.
# (if our categorical variable has k outcomes, we use k-1 variables/fixed effects to model those)


# The standard error of a coefficient reflects the precision of its estimate.
# HERE: recall what is z-test, and t-test and how precision increases as the st.err decreases


# then we see t-statistics = estimate/sterr
# and from Central Limit Theorem, or type of it we know what is the sampling distribution
# so here are the p-values
# just by looking at size of those estimates (look at St.error), we don't find it surprising that the they are significant, pvalues close to zero
# HERE SLIDE ABOUT STD ERR and how it depends on sample size
# the null hypothesis here is that these are equal zero

# The intercept test checks whether it differs from zero,
# but its practical meaning aligns with the average pitch of reference group.

# Why did the model made us "sexmale" and not "sexfemale" ?
# this is based on order of alphabet, and so called reference assigned to female, and not male
# 

# let us change the reference to male
dat$sex <- factor(dat$sex, levels = c("male", "female"))

dat.lm <- lm(pitch ~ sex, dat)
summary(dat.lm)


# Coefficients:
#               Estimate  Std. Error t-value Pr(>|t|)    
#  (Intercept)  120.000      6.940   17.29 0.0000657 ***
#  sexfemale    127.000      9.815   12.94  0.000206 ***

# Now we see 'sexfemale', with 120 as the intercept, and the coefficient is positive.
# TASK: Discuss with your peer how to interpret this parameterisation.
# As sexfemale changes from 0 to 1, the pitch increases by about 127 Hz on average.
# Has anything else in the model interpretation changed?

# Let us now consider another variable, age - a continuous numerical variable


plot(dat$age, dat$pitch,
     xlab = "Age (years)",
     ylab = "Pitch (Hz)",
     main = "Scatterplot of Age vs Pitch",
     xlim = c(0, 60),
     ylim = c(100, 270))

# the model is pitch ~ age + epsilon

# pitch_i = β0 + β1 * age_i + ε_i
# β0 : fixed intercept (pitch when age = 0)
# β1 : fixed effect of age (change in pitch per unit increase in age)
# ε_i ~ N(0, σ²), i.i.d. : residual error for individual i


# we run a model
dat.lm2 <- lm(pitch ~ age, dat)
summary(dat.lm2)

# we an now add the fitted regression line
abline(dat.lm2, col = "blue")

# look at residuals
# 1      2      3      4      5      6 
# 21.28  50.95  83.51 -61.05 -64.47 -30.22 


# Coefficients:
# Estimate Std. Error t value Pr(>|t|)    
# (Intercept)  294.555    102.615   2.870   0.0454 *
# age           -2.897      2.575  -1.125   0.3235  

# the intercept here is the pitch for age = 0 (hard to interprest, as ppl with zero age do not have pitch)
# the coefficient for age is negative, and not significant

# HERE slide about the simple linear regression

# Now let's include both of the variables in the model, sex and age
# pitch ~ sex + age + epsilon

# pitch_i = β0 + β1 * sex_i + β2 * age_i + ε_i
# β0 : fixed intercept (pitch at sex = reference level and age = 0)
# β1 : fixed effect of sex (difference from reference sex)
# β2 : fixed effect of age (change in pitch per unit age)
# ε_i ~ N(0, σ²), i.i.d. : residual errors are independent and identically distributed

dat.lm3 <- lm(pitch ~ sex + age, data = dat)
summary(dat.lm3)


# Let us look at residuals

# 1       2       3       4       5       6 
# -3.5435 -0.2886  3.8321  7.7853 -3.7516 -4.0337 

# these has significantly decreased

# Coefficients:
# Estimate Std. Error t value Pr(>|t|)    
# (Intercept) 156.6505    11.3289  13.827 0.000819 ***
#  sexfemale   120.0739     5.5135  21.778 0.000212 ***
#  age          -0.8658     0.2535  -3.415 0.042006 *  

# what do you notice?

coef(dat.lm3)

# Age becomes significant once sex is included, because sex helps account
# for the two pitch clusters visible in the scatterplot.

# the intercept has changed, and it reflects predicted male pitch for age = 0




# We will elaborate more about the model assumptions

## Slide with Assumptions

# Linearity - we need to see a clear linear trend between predictor and the dependent variable
# as an example let us use numerical age

plot(dat$age, dat$pitch,
     xlab = "Age (years)",
     ylab = "Pitch (Hz)",
     main = "Scatterplot of Age vs Voice Pitch",
     xlim = c(0, 70),
     ylim = c(00, 270))   
abline(dat.lm2, col = "blue")

dat.pred <- fitted(dat.lm2)
segments(dat$age, dat$pitch, dat$age, dat.pred, col = "red")

# the red lines represent residuals, deviation from our predictions
# we often plot them differently, fitted values vs residuals

dat.lm2.fit <- fitted(dat.lm2)
dat.lm2.res <- residuals(dat.lm2)

qqnorm(residuals(dat.lm2))
qqline(residuals(dat.lm2))

# Plot residuals vs fitted
plot(dat.lm2.fit, dat.lm2.res,
     xlab = "Fitted Values",
     ylab = "Residuals",
     main = "Residuals vs Fitted")
abline(h = 0, col = "red", lwd = 2)


# or plot(age, residuals(dat.lm2))


# 2. "Normality" of residuals

# Residuals are the result of modelling the data and correspond to ε in the model
#   pitch ~ age + ε.
#
# We assume these residuals behave like white noise—randomly scattered with no pattern.
# They are modelled as normally distributed with mean 0 and constant variance:
#   ε ~ N(0, σ²).


# We use a QQ-plot to compare the empirical residual quantiles
# against the theoretical normal quantiles.

# For larger datasets, we would expect the QQ-plot to follow the line closely.
# Here we generate random numbers with mean 0 and standard deviation 1.
#par(mfrow = c(2,2))

rn <- rnorm(100)
plot(rn)

hist(rn)

qqnorm(rn)
qqline(rn)

#par(mfrow = c(1,1))


qqnorm(dat.lm2.res)
qqline(dat.lm2.res, col = "red")   

# We then examine how far the points deviate from the reference line.
# The closer they lie to the line, the closer the residuals are to a normal distribution.


# 2b. constant variance (homoskedasticity, as oppose to heteroskedasticity)

# the plot of fitted vs res would tell us if the data has a constant variance
plot(fitted(dat.lm2), residuals(dat.lm2))

# if the remaining plot shows some patterns, there are ways to handle that
# it could be we need to transform one of variables, take a log(), etc and re-run the linear model again
# we could transform one of predictors, e.g. x^2


# 3. No collinearity between predictors 
# This occurs when two predictors are correlated with each other.
# We check this by inspecting scatterplots of all predictor pairs.
# If predictors are correlated (e.g., age and reaction time),
# it becomes unclear which variable explains the change in pitch.
# Solutions include designing the study to avoid collinearity,
# dropping one predictor, or using dimension-reduction methods
# (the latter is beyond today’s workshop, and will be covered in February).

# 4. independet observations 
# that typically comes from knowlege how the sample was collected
# are these caoming from the same subject?
# were these randomised when collected? etc.
# if we have to tackle non-independence at data analysis stage,
# they mixed model may offer some solution



# 5. not an assumption, but good to check for influential points 
# these are points that influence the model, and change the coefficient significantly

dfbeta(dat.lm2)

# these shows how much we need to adjust each coefficient, if that point would be removed
# for example we need to adjust coefficient for age slope by 0.064 (would be -0.9742451), if coeff negatve these are subtracted
# and intercept by -3.36 if the first observation is removed
# how to find influencial point - any one that changes the sign of the slope
# also, look for those that are more than half of the absolute value of the slope
# (if sign of the slope changes, or it's angle, then it is changing the interpreration of the model)

# we should report results with and without influential points
# influential points can help us identifying some data entry incorrect observations





#  Mixed-effects structure 
#
#                +------------------+
#   attitude --->|  Fixed effects   |----> y
#     gender --->|  β0 β1 β2        |
#                +------------------+
#                       |
#        +--------------+--------------+
#        |                             |
#        v                             v
#  +------------+               +--------------+
#  |  Subject   |               |   Scenario   |
#  | b0_j b1_j  | ε2              | b0_k  b1_k   | ε3
#  +------------+               +--------------+
#        |                             |
#        +--------------+--------------+
#                       |
#                    ε_ijk


# PART 2 - we introduce random effects
data <- read.csv("politeness.csv", header = TRUE)

head(data)
dim(data)
summary(data)

# task 1: are there any missing values?
# remark, there is a missing value in that dataset
which(is.na(data)==T)

?is.na

# data$pitch, and we can make it easier for us, by attaching the dataset to environment

frequency

attach(data)

# now I can directly access variables by name, e.g. data$frequency

plot(frequency)
hist(frequency)
boxplot(frequency)

# we have politeness in column attitude, polite of informal
# and we have a scenario, between 1 and 7 (e.g. "asking for a favor", "excusing for coming too late", etc.)

unique(scenario)
unique(subject)

# we can see different in pitch for female vs male
boxplot(frequency ~ gender)


boxplot(frequency ~ attitude)


# we have 7 scenarios and see that medians change 
boxplot(frequency ~ scenario)


# for both gender the median in lower for polite than informal
# even though there's some overlap for politeness between female and male
boxplot(frequency ~ attitude * gender)


library(ggplot2)
# let's look at pitch of scenarios vs attitude
qplot(1, frequency, facets = attitude ~ scenario, colour = scenario,
      geom = "boxplot", data = data) +
  theme(axis.title.x = element_blank(), axis.text.x  = element_blank(),
        axis.ticks.x = element_blank()) + guides(colour = "none")


# we have multiple responses from each subject, 
# every person has a slightly different pitch
boxplot(frequency ~ subject)


qplot(attitude, frequency, facets = . ~ subject, colour = subject, geom = "boxplot", data = data) + theme_bw()
# we see a variation for subjects in pitch, and some variation depending on the attitude


# we could potentially model scenario or subject with the random effect
# the reason is that if we were to model it with fixed effects we need 6 or 5 dummy variables for those categories

with(data, aggregate(frequency ~ subject, FUN='mean'))
#we can model subject with a random intercept

# we can also investigate if a pitch for inf and pol are exhibits any pattern
pol_subj = subset(data, attitude=='pol'); head(pol_subj)
inf_subj = subset(data, attitude=='inf'); head(inf_subj)

qplot(pol_subj$frequency, inf_subj$frequency) + 
  geom_smooth(method="lm", fullrange=TRUE)
# within-subject correlation of pitches inf and pol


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


## HERE SLIDE LMM Specifications

# we are loading library for LMM in R
library(lme4)

# We model individual differences by including random intercepts for each subject,
# allowing the mixed model to estimate a unique baseline (intercept) for every individual.


# Previously we had models that included fixed effects like sex or age,
# for example: pitch ~ sex + attitude + ε.
# The random term ε captures unexplained variation.
# In a mixed model, we extend this to:
#   pitch ~ attitude + (1|subject) + ε.
# The notation (1|subject) specifies a random intercept for each subject.
# 
# This notation tells R to estimate a different intercept for each subject.
# It accounts for non-independence when multiple observations come from the same subject.

# data$attitude <- relevel(data$attitude, ref = "inf")


# frequency_ij = (β0 + b0_j) + β1 * attitude_ij + ε_ij
# β0 : fixed intercept (average baseline across subjects)
# β1 : fixed effect of attitude (diff from reference attitude)
# b0_j : random intercept for subject j (subject-specific deviation from β0)
# b0_j ~ N(0, τ²) : random intercept for subject j, (1|subject) = b0_j * 1
# ε_ij ~ N(0, σ²), i.i.d. : residual errors (conditionally independent given random effects)


# let us run this model
data.lmm1 = lmer(frequency ~ attitude + (1|subject), data=data)
summary(data.lmm1)


# let us look at the output
# first there is a information about the model that has been used, 
# and that REML methods was used - we will not elaborate on that
# (REML estimates are less biased, but it is restricted ML
# ML produced biased estimates)
# the other method is ML that we use when comparing between difference models
# more on that and Likelihood Ratio test later on

# Linear mixed model fit by REML. t-tests use Satterthwaite's method [
# lmerModLmerTest]
# Formula: frequency ~ attitude + (1 | subject)
#   Data: politeness

# then we see distribution of the scaled residuals
# we can see median relatively close to zero, to the min and max observation
# 

# then random effect:
# Random effects:
#   Groups   Name        Variance Std.Dev.
# subject  (Intercept) 3982     63.10   
# Residual              851     29.17   
# Number of obs: 83, groups:  subject, 6

boxplot(frequency ~ subject)

# we see the random intercept and it's variance/st.dev
# this is the variance reflected by differences between subjects, 
# that we saw on the boxplot
boxplot(frequency ~ subject)
# Below we see the residuals, which correspond to the ε term—
# the random deviations from predicted values that are not explained
# by subject differences (since those are captured by the random intercept).

# compare to the data
#qplot(attitude, frequency, facets = . ~ subject, colour = subject, geom = "boxplot", 
#      data = data) + theme_bw()

# Task: discuss with peer interpretation of the attitude coefficient

# the fixed effect part:
# Fixed effects:
#                Estimate  Std.Error   df    t-value Pr(>|t|)    
# (Intercept)    202.588   26.151    5.150   7.747 0.000501 ***
#   attitudepol  -19.376   6.407    76.003  -3.024 0.003399 ** 
#  ---
#  Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

# we have Intercept 202.588, that coincides with the baseline, 
# which is average of frequency for informal attitude
mean(data[data$attitude=="inf",]$frequency)

# we have frequency going down by 19.376 Hz if we move to polite attitude
# both are significant, at 0.05 sig-level

# Notice that the t-tests report fractional degrees of freedom.
# the p-value is calculated with a paramenter that has fractional df
# In a standard linear model, the degrees of 
# freedom come directly from the sample size and number of parameters. 
# In a mixed model, however, part of the variability comes from 
# random effects, which themselves must be estimated from the data


# also, similarly here the informal attitude came first, but we can change 
# the reference here by

data$attitude <- factor(data$attitude)
data$attitude <- relevel(data$attitude, ref = "pol")


# we can run the model again and see the difference in the fixed effect for attitude
data.lmm1 = lmer(frequency ~ attitude +
                   (1|subject), data=data)
summary(data.lmm1)


data$attitude <- relevel(data$attitude, ref = "inf")


# let us now include the scenario
# we see the comparative boxplots - the median pitch is changing
boxplot(frequency ~ scenario)

# The variation between scenarios is smaller than between subjects,
# but still noticeable, so we include it in the model.
# The model becomes: frequency ~ attitude + (1|subject) + (1|scenario) + ε.
# This adds scenario-specific intercepts on top of the subject-specific ones.

# frequency_ij = β0  + β1 * attitude_ij
#                 + b0_subject(j) 
#                 + b0_scenario(k) 
#                 + ε_ij
#
# β0 : fixed intercept (overall baseline)
# β1 : fixed effect of attitude (difference from reference attitude)
#
# b0_subject(j)  ~ N(0, τ_subject²)  : random intercept for subject j
# b0_scenario(k) ~ N(0, τ_scenario²) : random intercept for scenario k
#
# ε_ij ~ N(0, σ²), i.i.d. : residual errors are independent and identically distributed

# let us run this model
data.lmm2 = lmer(frequency ~ attitude + (1|subject) + (1|scenario), data=data)
summary(data.lmm2)

coef(data.lmm2)
ranef(data.lmm2)

# Random effects:
#  Groups   Name        Variance Std.Dev.
# scenario (Intercept)  219     14.80   
# subject  (Intercept) 4015     63.36   
# Residual              646     25.42   
# Number of obs: 83, groups:  scenario, 7; subject, 6

# The scenario random intercept has a smaller standard deviation than the subject intercept,
# which matches what we saw in the comparative boxplots.
# The residual variance also decreased (from 851 to 646),
# some of that variability is now explained by differences between scenarios.



# fixed effects - everything seems very similar, but slightly different
# as we now include two random effects in the model
# Fixed effects:
#  Estimate Std. Error      df t value Pr(>|t|)    
# (Intercept)  202.588     26.754   5.575   7.572 0.000389 ***
#  attitudepol  -19.695      5.585  70.022  -3.527 0.000748 ***


# Likelihood Ratio test

## HERE SLIDE LMM model selection

data.lmm2null = lmer(frequency ~ attitude + (1|subject), REML = FALSE, data=data)
data.lmm2full = lmer(frequency ~ attitude + (1|subject)
                 + (1|scenario), REML = FALSE, data=data)
anova(data.lmm2null, data.lmm2full)

# The LR test results in significant test, we reject the model with only one intercept



# Lets move add a gender as a fixed effect


# frequency_ijk = β0 * 1
#                  + β1 * attitude_ijk
#                  + β2 * gender_ijk
#                  + b0_subject(j)  * 1
#                  + b0_scenario(k) * 1
#                  + ε_ijk
#
# β0 : fixed intercept (overall baseline)
# β1 : fixed effect of attitude (average slope)
# β2 : fixed effect of gender (difference between gender levels)
#
# b0_subject(j)  ~ N(0, τ_subject²)  : random intercept for subject j
# b0_scenario(k) ~ N(0, τ_scenario²) : random intercept for scenario k
#
# ε_ijk ~ N(0, σ²), i.i.d. : residual errors are independent and identically distributed

# frequency ~ attitude + gender + (1|subject) + (1|scenario) + epsilon
data.lmm3 = lmer(frequency ~ attitude + gender +(1|subject)
                 + (1|scenario), data=data)
summary(data.lmm3)

# Random effects:
#   Groups   Name        Variance Std.Dev.
# scenario (Intercept) 219.5    14.81   
# subject  (Intercept) 615.6    24.81   
# Residual             645.9    25.41   
# Number of obs: 83, groups:  scenario, 7; subject, 6

# The variance of subjects has decreased
boxplot(frequency ~ gender)

qplot(gender, frequency, facets = . ~ subject, colour = subject, geom = "boxplot", data = data) + theme_bw()
# Notice that adding gender as a fixed effect substantially
# reduced the random subject variance.
# Previously, The variation due to gender was confounded with 
# the subject-level variation — the model could not separate gender 
# differences from individual differences. Since we included gender into the model
# the residuals have lower st.dev.


# Task: discuss with peer interpretation of the fixed coefficients

# Fixed effects:
#  Estimate Std. Error       df t value Pr(>|t|)    
# (Intercept)  256.846     16.116    5.432  15.938 9.06e-06 ***
#  attitudepol  -19.721      5.584   70.054  -3.532 0.000735 ***
#  genderM     -108.516     21.013    4.007  -5.164 0.006647 ** 

# The Intercept has changed, and now it reflect average pitch for female informal attitude
tapply(data$frequency, list(data$attitude, data$gender), mean, na.rm = TRUE)

# similarly, as in the previous model, with changing to polite attitude, 
# the pitch decreases by 19.72 Hz

# we also have gender included, and this tells us that with gender changing
# to male, the pitch decreases by 108.516 Hz


#data.lmm3na = lmer(frequency ~ attitude + gender +(1|subject) + (1|scenario), data=politeness, na.action = na.omit)
#summary(data.lmm3na)


data.lmm3null = lmer(frequency ~ attitude  +(1|subject)
                 + (1|scenario), REML = FALSE, data=data)
data.lmm3full = lmer(frequency ~ attitude + gender +(1|subject)
                 + (1|scenario), REML= FALSE, data=data)
anova(data.lmm3null, data.lmm3full)

# we reject model without gender fixed effect


# we will look now at the coefficients

coef(data.lmm3)



# we see a list of all scenarios and all subjects,
# for each a fitted value of the intercept is displayed

# Note that the fixed effects (attitude and gender) are the same 
# for all subjects and items. This is a random-intercept model - 
# we allow each subject to have a different baseline level of pitch, 
# but we assume the effect of politeness is consistent across all subjects and scenarios

# Different scenarios may naturally prompt different levels of politeness. 
# In other words, the effect of politeness isn’t necessarily the same 
# across scenarios. The same is true for people: some speakers are 
# consistently more polite, others less so, meaning the effect of 
# politeness can vary across subjects as well.
# To account for this, we use a random-slope model, where both subjects 
# and scenarios are allowed not only to have their own baseline 
# levels (intercepts) but also their own slopes for the effect of politeness 
# the effect of the attitude on pitch can differ for each subject and each scenario.

# ranef() shows BLUPs - Best Linear Unbiased Predictors
# coef() shows already added to fixed intercept

# Each group’s BLUP is a shrunk estimate of its deviation (deviation from the fixed intercept):
#  Groups with lots of data - BLUP close to their sample mean
#  Groups with little data - BLUP closer to 0 (the population mean)



# Let's look at the data, to see what slopes would we expect, 
# how pitch goes down when we move from informal to polite attitude for each subject
(ggplot(data, aes(x=attitude, y=frequency))
  +facet_wrap(~subject,scales='free')
  +geom_point()
  +stat_smooth(method='lm',aes(group=1))) # aes(..) tells to fit regression line per facet

# for scenario
(ggplot(data, aes(x=attitude, y=frequency))
  +facet_wrap(~scenario,scales='free')
  +geom_point()
  +stat_smooth(method='lm',aes(group=1))) # aes(..) tells to fit regression line per facet



# Let us consider a random slope model
# in that model the effect of attitude might be differ for different subjects
# the model will be
# pitch ~ attitude + gender + (1+attitude|subject) + (1+attitude|scenario) + epsilon
# now subjects and scenarios, apart from differing intercepts,
# can have different slopes for effect of attitude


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

data.lmm4a = lmer(frequency ~ attitude + gender + (1+attitude|subject)
                 + (1|scenario), data=data)
summary(data.lmm4a)

coef(data.lmm4a)

# notice that we have one more columns in section with random effects
# The correlation of 1.00 indicates that subjects with higher random intercepts
# tend to have proportionally higher random slopes (or vice versa).
# it may mean we are overfitting here

# we look at the coefficients
coef(data.lmm4a)

ranef(data.lmm4a)

# ranef() shows BLUPs - Best Linear Unbiased Predictors
# coef() shows already added to fixed intercept

# let us inclode a random slope for the scenario

# frequency_ijk = β0 * 1
#                  + β1 * attitude_ijk
#                  + β2 * gender_ijk
#                  + b0_subject(j)   * 1
#                  + b1_subject(j)   * attitude_ijk
#                  + b0_scenario(k)  * 1
#                  + b1_scenario(k)  * attitude_ijk
#                  + ε_ijk


data.lmm4b = lmer(frequency ~ attitude + gender + (1+attitude|subject)
                 + (1+attitude|scenario), data=data)
summary(data.lmm4b)

coef(data.lmm4b)

# let's have a look at coefficients

coef(data.lmm4b)

# we can see varying coefficients for attitude
# (we didn't include slope for the gender, so it stays the same)

# now for scenario=1 the intercept is 244.5 and the pitch decreases by 19 Hz on average
# for scenario = 2, this decrease in pitch is only by 12.88 Hz, etc
# similarly, for subject F1, the decrease in pitch is 20.5 Hz,
# and for M7 it is 31.35 Hz, on average

# there's overall consistency across all subjects or scenarios
# the pitch goes down, but for some more and some less
# for the gender the coefficient stays the same as we didn't specify any
# by-subject or by-scenario effect of the gender



# In summary:
# Random intercepts = different baselines
# - subjects or scenarios start higher/lower than the average
#	Random slopes = different reactions
# - subjects or scenarios change differently depending on attitude



# have we significantly improve the model?
# we run Likelihood Ratio test
# the null hypothesis is more restrictive model
# a special case of the alternative hypothesis
# here it is one that does not have random slope data.lmm3
data.lmm3ml <- lmer(frequency ~ attitude + gender +(1|subject)
                    + (1|scenario), REML = FALSE , data=data)
data.lmm4ml <- lmer(frequency ~ attitude + gender +(1+attitude|subject)
                    + (1+attitude|scenario), REML = FALSE , data=data)
anova(data.lmm3ml, data.lmm4ml)




# we do not reject the null hypothresis here, 
# therefore the random slopes do not add here in terms of model significance
# however, some may argue we still should use them
# see (Barr, Levy, Scheepers, & Tilly, 2013.Barr et al. argue that 
# if your design allows a random slope, you should include it, 
# even if its variance looks small.)


####
## Assumptions of the LMM

# Similarly to Linear Model we calculate residuals
# in LM it is difference between predicted values (e.g. based on regression line)
# and the actual values
# In Mixed model, we also have to calculate prediction for random effects
# these are called EBLUPS - and stand for Empirical Best Linear Unbiased Predictors
# these are the estimates for random intercepts and slopes that we see
# in the output of ranef() and coef()
# then fixed effects and random effects estimates are used to calculate 
# predicted values, and we then analyse distribution of the residuals

# In summary in LMM we check
# normality of random effects
# ranef() in lme4 returns the EBLUPs (Empirical Best Linear Unbiased Predictors) for the random effects.

# yᵢⱼ = (β₀ + b₀ᵢ) + (β₁ + b₁ᵢ) · attitudeᵢⱼ + εᵢⱼ
# β₀ – fixed intercept (average baseline across everyone)
#	b₀ᵢ – random intercept for person i
#	β₁ – fixed slope (average effect of attitude)
#	b₁ᵢ – random slope for person i
#	εᵢⱼ – residual error


# 1. for subject
res <- ranef(data.lmm4b)
res.subject <- res$subject

hist(res.subject[, "(Intercept)"],
     main = "Histogram of Subject Random Intercepts",
     xlab = "Random Intercept (Subject)")

# QQ-plot of subject random intercepts
qqnorm(res.subject[, "(Intercept)"],
       main = "QQ-Plot of Subject Random Intercepts")
qqline(res.subject[, "(Intercept)"])

# Histogram of subject random slopes for attitude
hist(res.subject[, "attitudepol"],
     main = "Histogram of Subject Random Slopes (attitude)",
     xlab = "Random Slope (Subject - attitude)")

# QQ-plot of subject random slopes
qqnorm(res.subject[, "attitudepol"],
       main = "QQ-Plot of Subject Random Slopes (attitude)")
qqline(res.subject[, "attitudepol"])

# 2. for scenario
res <- ranef(data.lmm4b)
res.scenario <- res$scenario

# Histogram of scenario random intercepts
hist(res.scenario[, "(Intercept)"],
     main = "Histogram of Scenario Random Intercepts",
     xlab = "Random Intercept (Scenario)")

# QQ-plot of scenario random intercepts
qqnorm(res.scenario[, "(Intercept)"],
       main = "QQ-Plot of Scenario Random Intercepts")
qqline(res.scenario[, "(Intercept)"])

# Histogram of scenario random slopes for attitude
hist(res.scenario[, "attitudepol"],
     main = "Histogram of Scenario Random Slopes (attitude)",
     xlab = "Random Slope (Scenario - attitude)")

# QQ-plot of scenario random slopes
qqnorm(res.scenario[, "attitudepol"],
       main = "QQ-Plot of Scenario Random Slopes (attitude)")
qqline(res.scenario[, "attitudepol"])


# 3. We check distribution of the conditional residuals

# Conditional fitted values (includes random effects)
fitted_cond <- predict(data.lmm4b)   
# Conditional residuals: y - fitted_cond
res_cond <- resid(data.lmm1)      

# Residuals vs fitted
plot(fitted_cond, res_cond,
     xlab = "Fitted values (conditional)",
     ylab = "Residuals",
     main = "Conditional residuals vs fitted")
abline(h = 0, col = "red", lwd = 2)

# QQ-plot of conditional residuals
qqnorm(res_cond,
       main = "QQ-plot of conditional residuals")
qqline(res_cond, col = "red")


########################## END #########################

