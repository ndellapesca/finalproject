# NHANES

## Introduction

Sleep trouble has been a prevalent issue in America affecting many
Americans. The CDC reports that in 2020, 14.5% of adults experienced
difficulty falling asleep most days or every day in the past 30 days.
The effects of sleep deprivation and poor sleep quality have been a
widely studied affliciton, leading to both long and short term worsening
physical, mental, and cognitive health. On the other hand, physical
exercise has been known to have a plethora of health benefits and is
widely recommended for all ages (especially aging adults) by physicians.
Xie et al (2021) reports that exercise interventions significantly
improved sleep quality in adults in a meta-analysis of 22 randomized
controlled trials. In this short research project, I plan to examine the
relationship between physical exercise and sleep trouble in different
groups of adults (20-29, 30-39, 40-49, 50-59), to see how these
relationships change as adults age. To do this, I will fit a logistic
regression with several covariates that attempt to condition on the
socioeconomic status of adults.

``` r
library(NHANES)
library(dplyr)
```

    Attaching package: 'dplyr'

    The following objects are masked from 'package:stats':

        filter, lag

    The following objects are masked from 'package:base':

        intersect, setdiff, setequal, union

``` r
library(tidyverse)
```

    ── Attaching core tidyverse packages ──────────────────────── tidyverse 2.0.0 ──
    ✔ forcats   1.0.1     ✔ readr     2.2.0
    ✔ ggplot2   4.0.3     ✔ stringr   1.6.0
    ✔ lubridate 1.9.5     ✔ tibble    3.3.1
    ✔ purrr     1.2.2     ✔ tidyr     1.3.2

    ── Conflicts ────────────────────────────────────────── tidyverse_conflicts() ──
    ✖ dplyr::filter() masks stats::filter()
    ✖ dplyr::lag()    masks stats::lag()
    ℹ Use the conflicted package (<http://conflicted.r-lib.org/>) to force all conflicts to become errors

``` r
library(ggplot2)
library(glmnet)
```

    Loading required package: Matrix

    Attaching package: 'Matrix'

    The following objects are masked from 'package:tidyr':

        expand, pack, unpack

    Loaded glmnet 5.2

``` r
library(table1)
```

    Attaching package: 'table1'

    The following objects are masked from 'package:base':

        units, units<-

``` r
library(mice)
```

    Attaching package: 'mice'

    The following object is masked from 'package:stats':

        filter

    The following objects are masked from 'package:base':

        cbind, rbind

``` r
dat <- NHANES
```

## Data Cleaning

``` r
#as.factor(dat$AgeDecade)
dat <- dat %>% filter(AgeDecade %in% c(" 20-29", " 30-39" , " 40-49", " 50-59"))
```

``` r
#Looking at Missingness, there isn't any in my variables of interest, will check additional potential confounders/variables later
sum(is.na(dat$PhysActive))
```

    [1] 0

``` r
sum(is.na(dat$SleepTrouble))
```

    [1] 0

``` r
sum(is.na(dat$AgeDecade))
```

    [1] 0

We see there is no missingness in our three variables of interest, which
helps our statistical analysis tremendously!

## EDA

It’s important to define our variavles so we understand what we’re
actually working with. The NHANES dataset defines our outcome and
exposure as follows.

SleepTrouble: Participant has told a doctor or other health professional
that they had trouble sleeping. Reported for participants aged 16 years
and older. Coded as `Yes` or `No`.

PhysActive: Participant does moderate or vigorous-intensity sports,
fitness or recreational activities (Yes or No). Reported for
participants 12 years or older.

Wow, this is already nuanced. These are self-reported scores, and sleep
trouble is only for people who went to a doctor or health professional,
this can introduce selection bias into our dataset. People with better
access to healthcare may be more likely to report sleep trouble to a
doctor. People with severe cases are also more likely to report to a
doctor, while mild cases go unchecked. This is interesting.

``` r
count_2 <- nrow(dat %>% filter(AgeDecade == " 20-29"))
count_3 <- nrow(dat %>% filter(AgeDecade == " 30-39"))
count_4 <- nrow(dat %>% filter(AgeDecade == " 40-49"))
count_5 <- nrow(dat %>% filter(AgeDecade == " 50-59"))
```

There are 1356, 1338, 1398, 1304, subjects aged 20-29, 30-39, 40-49, and
50-59 respectively. An even spread with a large number of subjects in
each category should help ease our statistical analysis.

Let’s get a sense of our data and the prevalence of exercise and sleep
trouble among adults.

``` r
dat %>% group_by(AgeDecade) %>% summarize(prop = mean(PhysActive == "Yes")) %>% ggplot(aes(x = AgeDecade, y = prop)) + geom_col(fill = "darkgreen") +
  scale_y_continuous(labels = scales::percent) + labs(x = "Age Group", y = "% Sleep Trouble", title = "Prevalence of Physical Activity Among Age Groups")
```

![](NHANES_files/figure-html/unnamed-chunk-6-1.png)

``` r
dat %>% group_by(AgeDecade) %>% summarize(prop = mean(SleepTrouble == "Yes")) %>% ggplot(aes(x = AgeDecade, y = prop)) + geom_col(fill = "maroon") +
  scale_y_continuous(labels = scales::percent) + labs(x = "Age Group", y = "% Sleep Trouble", title = "Prevalence of Sleep Trouble Among Age Groups")
```

![](NHANES_files/figure-html/unnamed-chunk-6-2.png)

We have two plots that show the proportion of sleep trouble and exercise
by age group. We see two trends here. As adults get older, they tend to
exercise less and experience more sleep trouble. Could there be a
possible causal relationship here? Maybe. It seems plausible that
exercise may lead to higher sleep quality.

``` r
ggplot(data = dat, aes(x = AgeDecade, fill = PhysActive)) + geom_bar() + facet_wrap(~SleepTrouble) + labs(x = "Age Group", y = "Number of Subjects", title = "Proportion of Physically Active Adults with Sleep Trouble\n vs. No Sleep Trouble by Age Group")
```

![](NHANES_files/figure-html/unnamed-chunk-7-1.png)

This is a plot of proportion of adults who are physically active
stratified by whether they experienced sleep trouble. From this graph we
can see some trends. The first being that a smaller proportion of adults
in every age group experience sleep trouble. Next, there seems to be a
consistent trend in exercise as adults get older among those who don’t
have sleep trouble, while there is a larger proportion of adults aged
40-49 and 50-59 who don’t exercise among those who have sleep trouble,
which could indicate a potential trend of exercise being negatively
associated with sleep trouble among older adults. Additionally, adults
aged 40-49 and 50-59 had a higher number of people experiencing sleep
trouble.

``` r
dat %>%
  group_by(AgeDecade, PhysActive) %>% summarize(prop = mean(SleepTrouble == "Yes")) %>% ggplot(aes(x = AgeDecade, y = prop, color = PhysActive, group = PhysActive)) + geom_line() + geom_point() + scale_y_continuous(labels = scales::percent) + labs(x = "Age Group", y = "Sleep Trouble Proportion", color = "Physically Active")
```

    `summarise()` has regrouped the output.
    ℹ Summaries were computed grouped by AgeDecade and PhysActive.
    ℹ Output is grouped by AgeDecade.
    ℹ Use `summarise(.groups = "drop_last")` to silence this message.
    ℹ Use `summarise(.by = c(AgeDecade, PhysActive))` for per-operation grouping
      (`?dplyr::dplyr_by`) instead.

![](NHANES_files/figure-html/unnamed-chunk-8-1.png)

This graph shows the proportion of those experiencing sleep trouble
stratified by exercise category more clearly. We see consistent
proportions up until adults aged 50-59, where sleep trouble increases
among those who are not physically active. This sparks an interesting
trend that’s worth investigating.

## Preliminary Regressions

Next, I will run regressions of exercise and age decade on sleep trouble
without additional confounders/covariates to observe baseline trends and
get a sense of the relationships.

``` r
lm1 <- glm(SleepTrouble ~ PhysActive + AgeDecade + PhysActive:AgeDecade, data = dat, family = "binomial")
summary(lm1)
```

    Call:
    glm(formula = SleepTrouble ~ PhysActive + AgeDecade + PhysActive:AgeDecade,
        family = "binomial", data = dat)

    Coefficients:
                                   Estimate Std. Error z value Pr(>|z|)
    (Intercept)                   -1.444358   0.115904 -12.462  < 2e-16 ***
    PhysActiveYes                  0.023378   0.144002   0.162 0.871033
    AgeDecade 30-39                0.046965   0.156747   0.300 0.764466
    AgeDecade 40-49                0.512800   0.145233   3.531 0.000414 ***
    AgeDecade 50-59                0.905017   0.141335   6.403 1.52e-10 ***
    PhysActiveYes:AgeDecade 30-39  0.007014   0.199663   0.035 0.971977
    PhysActiveYes:AgeDecade 40-49 -0.076909   0.187337  -0.411 0.681412
    PhysActiveYes:AgeDecade 50-59 -0.273844   0.185677  -1.475 0.140256
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    (Dispersion parameter for binomial family taken to be 1)

        Null deviance: 6097.1  on 5395  degrees of freedom
    Residual deviance: 5991.4  on 5388  degrees of freedom
    AIC: 6007.4

    Number of Fisher Scoring iterations: 4

From this preliminary logistic regression, we see that 40-49 and 50-59
year olds have a significant negative association with sleep trouble,
while younger adults do not. To interpet these results, compared to the
base group of 20-29 year olds, 40-49 and 50-59 year olds have 1.66 and
2.47 times the odds of experiencing sleep trouble, respectively. There
is not a significant effect for exercise, which can either point to no
effect or potential confounders. Additionally, there does not appear to
be effect measure modification of age on the relationship between
exercise and sleep trouble, which is interesting to note.

Next, I will aim to identify potential variables to include in my model
that could be associated with both sleep trouble and physical exercise.
Including additional covariates can help us understand more about the
relationship between these three variables, and identify potential
confounders that mitigate or accentuate the effects we saw above.

## Variable Selection

Utilizing domain knowledge, I will include Sex, Race, Poverty,
Education, BMI, General Health, and Depression. I feel that all of these
variables could be associated with sleep trouble and exercise in
meaningful ways. Depression and General Health seem especially important
as they could be potential confounders. For example, I could see
depression causing someone to exercise less and have a higher likelihood
of sleep trouble, which opens a whole new avenue of examining the
association between the two.

``` r
dat <- dat %>% select("Sex", "AgeDecade", "PhysActive", "SleepTrouble", "Race1", "Poverty", "BMI", "Education", "HealthGen", "Depressed")
```

Let’s quickly define the vague/complex ones

Sex: Sex of study participant coded as `male` or `female`

Race: Reported race of study participant: Mexican, Hispanic, White,
Black, or Other.

Education: Educational level of study participant Reported for
participants aged 20 years or older. One of `8thGrade`, `9-11thGrade`,
`HighSchool`, `SomeCollege`, or `CollegeGrad`.

Poverty: A ratio of family income to poverty guidelines. Smaller numbers
indicate more poverty

BMI: Body mass index (weight/height2 in kg/m2). Reported for
participants aged 2 years or older.

HealthGen: Self-reported rating of participant’s health in general
Reported for participants aged 12 years or older. One of `Excellent`,
`Vgood`, `Good`, `Fair`, or `Poor`.

Depressed: Self-reported number of days where participant felt down,
depressed or hopeless. Reported for participants aged 18 years or older.
One of `None`, `Several`, `Majority` (more than half the days), or
`AlmostAll`.

Let’s see the proportion of missing variables in each

``` r
vars <- c("SleepTrouble", "PhysActive", "AgeDecade",
          "Sex", "Race1", "Poverty", "Education",
          "HealthGen", "Depressed")

df <- dat[, vars]

sort(colMeans(is.na(df)) * 100, decreasing = TRUE)
```

       Depressed    HealthGen      Poverty    Education SleepTrouble   PhysActive
      11.9347665   11.7494440    7.1163825    0.1667902    0.0000000    0.0000000
       AgeDecade          Sex        Race1
       0.0000000    0.0000000    0.0000000 

We see that Depressed, General Health, and Poverty all have significant
missingness (\>5%) with 11.93%, 11.75%, and 7.12%, respectively. Let’s
compare individuals with missing vs. not missing data to see if there’s
a trend. It is important to mention that our outcome and exposures of
interest do not contain missing values.

``` r
df$Missing <- factor(
  !complete.cases(df[, vars]),
  levels = c(FALSE, TRUE),
  labels = c("Complete", "Incomplete")
)

table1(
  ~ AgeDecade + Sex + Race1 + PhysActive + SleepTrouble | Missing,
  data = df,
  overall = FALSE,
  transpose = FALSE
)
```

[TABLE]

We see that missingness differs mostly between races for complete and
incomplete subjects, but not for the other variables. This can indicate
that our data is MAR as opposed to MCAR. We will utilize multiple
imputation through MICE.

## Imputation

``` r
imp <- mice(dat, m = 10, maxit = 10, seed = 260)
```

     iter imp variable
      1   1  Poverty  BMI  Education  HealthGen  Depressed
      1   2  Poverty  BMI  Education  HealthGen  Depressed
      1   3  Poverty  BMI  Education  HealthGen  Depressed
      1   4  Poverty  BMI  Education  HealthGen  Depressed
      1   5  Poverty  BMI  Education  HealthGen  Depressed
      1   6  Poverty  BMI  Education  HealthGen  Depressed
      1   7  Poverty  BMI  Education  HealthGen  Depressed
      1   8  Poverty  BMI  Education  HealthGen  Depressed
      1   9  Poverty  BMI  Education  HealthGen  Depressed
      1   10  Poverty  BMI  Education  HealthGen  Depressed
      2   1  Poverty  BMI  Education  HealthGen  Depressed
      2   2  Poverty  BMI  Education  HealthGen  Depressed
      2   3  Poverty  BMI  Education  HealthGen  Depressed
      2   4  Poverty  BMI  Education  HealthGen  Depressed
      2   5  Poverty  BMI  Education  HealthGen  Depressed
      2   6  Poverty  BMI  Education  HealthGen  Depressed
      2   7  Poverty  BMI  Education  HealthGen  Depressed
      2   8  Poverty  BMI  Education  HealthGen  Depressed
      2   9  Poverty  BMI  Education  HealthGen  Depressed
      2   10  Poverty  BMI  Education  HealthGen  Depressed
      3   1  Poverty  BMI  Education  HealthGen  Depressed
      3   2  Poverty  BMI  Education  HealthGen  Depressed
      3   3  Poverty  BMI  Education  HealthGen  Depressed
      3   4  Poverty  BMI  Education  HealthGen  Depressed
      3   5  Poverty  BMI  Education  HealthGen  Depressed
      3   6  Poverty  BMI  Education  HealthGen  Depressed
      3   7  Poverty  BMI  Education  HealthGen  Depressed
      3   8  Poverty  BMI  Education  HealthGen  Depressed
      3   9  Poverty  BMI  Education  HealthGen  Depressed
      3   10  Poverty  BMI  Education  HealthGen  Depressed
      4   1  Poverty  BMI  Education  HealthGen  Depressed
      4   2  Poverty  BMI  Education  HealthGen  Depressed
      4   3  Poverty  BMI  Education  HealthGen  Depressed
      4   4  Poverty  BMI  Education  HealthGen  Depressed
      4   5  Poverty  BMI  Education  HealthGen  Depressed
      4   6  Poverty  BMI  Education  HealthGen  Depressed
      4   7  Poverty  BMI  Education  HealthGen  Depressed
      4   8  Poverty  BMI  Education  HealthGen  Depressed
      4   9  Poverty  BMI  Education  HealthGen  Depressed
      4   10  Poverty  BMI  Education  HealthGen  Depressed
      5   1  Poverty  BMI  Education  HealthGen  Depressed
      5   2  Poverty  BMI  Education  HealthGen  Depressed
      5   3  Poverty  BMI  Education  HealthGen  Depressed
      5   4  Poverty  BMI  Education  HealthGen  Depressed
      5   5  Poverty  BMI  Education  HealthGen  Depressed
      5   6  Poverty  BMI  Education  HealthGen  Depressed
      5   7  Poverty  BMI  Education  HealthGen  Depressed
      5   8  Poverty  BMI  Education  HealthGen  Depressed
      5   9  Poverty  BMI  Education  HealthGen  Depressed
      5   10  Poverty  BMI  Education  HealthGen  Depressed
      6   1  Poverty  BMI  Education  HealthGen  Depressed
      6   2  Poverty  BMI  Education  HealthGen  Depressed
      6   3  Poverty  BMI  Education  HealthGen  Depressed
      6   4  Poverty  BMI  Education  HealthGen  Depressed
      6   5  Poverty  BMI  Education  HealthGen  Depressed
      6   6  Poverty  BMI  Education  HealthGen  Depressed
      6   7  Poverty  BMI  Education  HealthGen  Depressed
      6   8  Poverty  BMI  Education  HealthGen  Depressed
      6   9  Poverty  BMI  Education  HealthGen  Depressed
      6   10  Poverty  BMI  Education  HealthGen  Depressed
      7   1  Poverty  BMI  Education  HealthGen  Depressed
      7   2  Poverty  BMI  Education  HealthGen  Depressed
      7   3  Poverty  BMI  Education  HealthGen  Depressed
      7   4  Poverty  BMI  Education  HealthGen  Depressed
      7   5  Poverty  BMI  Education  HealthGen  Depressed
      7   6  Poverty  BMI  Education  HealthGen  Depressed
      7   7  Poverty  BMI  Education  HealthGen  Depressed
      7   8  Poverty  BMI  Education  HealthGen  Depressed
      7   9  Poverty  BMI  Education  HealthGen  Depressed
      7   10  Poverty  BMI  Education  HealthGen  Depressed
      8   1  Poverty  BMI  Education  HealthGen  Depressed
      8   2  Poverty  BMI  Education  HealthGen  Depressed
      8   3  Poverty  BMI  Education  HealthGen  Depressed
      8   4  Poverty  BMI  Education  HealthGen  Depressed
      8   5  Poverty  BMI  Education  HealthGen  Depressed
      8   6  Poverty  BMI  Education  HealthGen  Depressed
      8   7  Poverty  BMI  Education  HealthGen  Depressed
      8   8  Poverty  BMI  Education  HealthGen  Depressed
      8   9  Poverty  BMI  Education  HealthGen  Depressed
      8   10  Poverty  BMI  Education  HealthGen  Depressed
      9   1  Poverty  BMI  Education  HealthGen  Depressed
      9   2  Poverty  BMI  Education  HealthGen  Depressed
      9   3  Poverty  BMI  Education  HealthGen  Depressed
      9   4  Poverty  BMI  Education  HealthGen  Depressed
      9   5  Poverty  BMI  Education  HealthGen  Depressed
      9   6  Poverty  BMI  Education  HealthGen  Depressed
      9   7  Poverty  BMI  Education  HealthGen  Depressed
      9   8  Poverty  BMI  Education  HealthGen  Depressed
      9   9  Poverty  BMI  Education  HealthGen  Depressed
      9   10  Poverty  BMI  Education  HealthGen  Depressed
      10   1  Poverty  BMI  Education  HealthGen  Depressed
      10   2  Poverty  BMI  Education  HealthGen  Depressed
      10   3  Poverty  BMI  Education  HealthGen  Depressed
      10   4  Poverty  BMI  Education  HealthGen  Depressed
      10   5  Poverty  BMI  Education  HealthGen  Depressed
      10   6  Poverty  BMI  Education  HealthGen  Depressed
      10   7  Poverty  BMI  Education  HealthGen  Depressed
      10   8  Poverty  BMI  Education  HealthGen  Depressed
      10   9  Poverty  BMI  Education  HealthGen  Depressed
      10   10  Poverty  BMI  Education  HealthGen  Depressed

    Warning: Number of logged events: 500

I chose these values semi-arbitrarily, utilizing baseline R
documentation and general tips. I extended m (number of generated
imputed datasets) from 5 to 10 to bolster robustness. A whole project
could be dedicated to this method, but for now we will just establish a
baseline. Now, we will run a regression on our pooled datasets.

``` r
lm2 <- with(imp, glm(SleepTrouble ~ PhysActive + AgeDecade + PhysActive:AgeDecade + Sex + Race1 + Poverty + Education + HealthGen + Depressed, family = binomial))
pooled_results <- pool(lm2)
summary(pooled_results)
```

                                term    estimate  std.error  statistic        df
    1                    (Intercept) -2.33095730 0.28196669 -8.2667824 2490.7932
    2                  PhysActiveYes  0.14589090 0.15595592  0.9354624 4177.1324
    3                AgeDecade 30-39 -0.08085758 0.17024393 -0.4749513 3261.5089
    4                AgeDecade 40-49  0.39200383 0.15907079  2.4643357 4015.8716
    5                AgeDecade 50-59  0.69550393 0.15639266  4.4471647 3929.3303
    6                        Sexmale -0.43000293 0.06946901 -6.1898528 3951.5544
    7                  Race1Hispanic -0.53998073 0.18536778 -2.9130237 4907.1512
    8                   Race1Mexican -1.01045696 0.18433991 -5.4814876 5203.7333
    9                     Race1White  0.49722477 0.11003670  4.5187178 4444.7319
    10                    Race1Other -0.40083863 0.16899133 -2.3719479 5200.8246
    11                       Poverty -0.03424078 0.02604952 -1.3144493  595.6385
    12       Education9 - 11th Grade  0.05260534 0.21203424  0.2480983 4230.1164
    13          EducationHigh School  0.20296495 0.20541610  0.9880674 4301.5359
    14         EducationSome College  0.32681918 0.20396149  1.6023573 4067.5040
    15         EducationCollege Grad  0.46112642 0.21228577  2.1721965 3668.2688
    16                HealthGenVgood -0.04885524 0.13623807 -0.3586020  815.9342
    17                 HealthGenGood  0.61372750 0.13037788  4.7072977 1677.9328
    18                 HealthGenFair  1.06687481 0.15246854  6.9973442 1699.6166
    19                 HealthGenPoor  1.43126091 0.25679809  5.5734874  522.2770
    20              DepressedSeveral  0.79771673 0.09302089  8.5756726  558.6786
    21                 DepressedMost  1.29798143 0.13000845  9.9838239  572.8741
    22 PhysActiveYes:AgeDecade 30-39  0.10605149 0.21419186  0.4951238 3904.4459
    23 PhysActiveYes:AgeDecade 40-49 -0.07497666 0.20104616 -0.3729326 4730.0078
    24 PhysActiveYes:AgeDecade 50-59 -0.12993449 0.20082346 -0.6470085 4294.3059
            p.value
    1  2.210340e-16
    2  3.496041e-01
    3  6.348535e-01
    4  1.376833e-02
    5  8.941640e-06
    6  6.635782e-10
    7  3.595630e-03
    8  4.416395e-08
    9  6.383049e-06
    10 1.773078e-02
    11 1.892010e-01
    12 8.040704e-01
    13 3.231752e-01
    14 1.091543e-01
    15 2.990469e-02
    16 7.199856e-01
    17 2.716490e-06
    18 3.739270e-12
    19 4.006512e-08
    20 9.710384e-17
    21 9.509201e-22
    22 6.205406e-01
    23 7.092153e-01
    24 5.176610e-01

``` r
summary(pooled_results, conf.int = TRUE, exponentiate = TRUE)
```

                                term   estimate  std.error  statistic        df
    1                    (Intercept) 0.09720265 0.28196669 -8.2667824 2490.7932
    2                  PhysActiveYes 1.15706995 0.15595592  0.9354624 4177.1324
    3                AgeDecade 30-39 0.92232504 0.17024393 -0.4749513 3261.5089
    4                AgeDecade 40-49 1.47994338 0.15907079  2.4643357 4015.8716
    5                AgeDecade 50-59 2.00471905 0.15639266  4.4471647 3929.3303
    6                        Sexmale 0.65050719 0.06946901 -6.1898528 3951.5544
    7                  Race1Hispanic 0.58275948 0.18536778 -2.9130237 4907.1512
    8                   Race1Mexican 0.36405259 0.18433991 -5.4814876 5203.7333
    9                     Race1White 1.64415203 0.11003670  4.5187178 4444.7319
    10                    Race1Other 0.66975813 0.16899133 -2.3719479 5200.8246
    11                       Poverty 0.96633880 0.02604952 -1.3144493  595.6385
    12       Education9 - 11th Grade 1.05401359 0.21203424  0.2480983 4230.1164
    13          EducationHigh School 1.22502953 0.20541610  0.9880674 4301.5359
    14         EducationSome College 1.38655074 0.20396149  1.6023573 4067.5040
    15         EducationCollege Grad 1.58585932 0.21228577  2.1721965 3668.2688
    16                HealthGenVgood 0.95231898 0.13623807 -0.3586020  815.9342
    17                 HealthGenGood 1.84730440 0.13037788  4.7072977 1677.9328
    18                 HealthGenFair 2.90628262 0.15246854  6.9973442 1699.6166
    19                 HealthGenPoor 4.18397149 0.25679809  5.5734874  522.2770
    20              DepressedSeveral 2.22046522 0.09302089  8.5756726  558.6786
    21                 DepressedMost 3.66189740 0.13000845  9.9838239  572.8741
    22 PhysActiveYes:AgeDecade 30-39 1.11187913 0.21419186  0.4951238 3904.4459
    23 PhysActiveYes:AgeDecade 40-49 0.92776514 0.20104616 -0.3729326 4730.0078
    24 PhysActiveYes:AgeDecade 50-59 0.87815296 0.20082346 -0.6470085 4294.3059
            p.value   conf.low conf.high
    1  2.210340e-16 0.05591791 0.1689683
    2  3.496041e-01 0.85225826 1.5708981
    3  6.348535e-01 0.66056918 1.2878038
    4  1.376833e-02 1.08343529 2.0215627
    5  8.941640e-06 1.47533560 2.7240571
    6  6.635782e-10 0.56767773 0.7454222
    7  3.595630e-03 0.40519594 0.8381343
    8  4.416395e-08 0.25363968 0.5225298
    9  6.383049e-06 1.32511343 2.0400034
    10 1.773078e-02 0.48088234 0.9328185
    11 1.892010e-01 0.91814416 1.0170632
    12 8.040704e-01 0.69552169 1.5972825
    13 3.231752e-01 0.81893012 1.8325097
    14 1.091543e-01 0.92954787 2.0682345
    15 2.990469e-02 1.04594064 2.4044861
    16 7.199856e-01 0.72885998 1.2442876
    17 2.716490e-06 1.43047576 2.3855934
    18 3.739270e-12 2.15508252 3.9193296
    19 4.006512e-08 2.52635315 6.9292044
    20 9.710384e-17 1.84966270 2.6656026
    21 9.509201e-22 2.83666785 4.7271987
    22 6.205406e-01 0.73060157 1.6921332
    23 7.092153e-01 0.62555204 1.3759817
    24 5.176610e-01 0.59235320 1.3018460

## Results

Let’s compare our MICE data to the complete case analysis for robustness

``` r
lm3 <- glm(SleepTrouble ~ PhysActive + AgeDecade + PhysActive:AgeDecade + Sex + Race1 + Poverty + Education + HealthGen + Depressed, data = dat, family = "binomial")
```

``` r
summary(pooled_results, conf.int = TRUE, exponentiate = TRUE)
```

                                term   estimate  std.error  statistic        df
    1                    (Intercept) 0.09720265 0.28196669 -8.2667824 2490.7932
    2                  PhysActiveYes 1.15706995 0.15595592  0.9354624 4177.1324
    3                AgeDecade 30-39 0.92232504 0.17024393 -0.4749513 3261.5089
    4                AgeDecade 40-49 1.47994338 0.15907079  2.4643357 4015.8716
    5                AgeDecade 50-59 2.00471905 0.15639266  4.4471647 3929.3303
    6                        Sexmale 0.65050719 0.06946901 -6.1898528 3951.5544
    7                  Race1Hispanic 0.58275948 0.18536778 -2.9130237 4907.1512
    8                   Race1Mexican 0.36405259 0.18433991 -5.4814876 5203.7333
    9                     Race1White 1.64415203 0.11003670  4.5187178 4444.7319
    10                    Race1Other 0.66975813 0.16899133 -2.3719479 5200.8246
    11                       Poverty 0.96633880 0.02604952 -1.3144493  595.6385
    12       Education9 - 11th Grade 1.05401359 0.21203424  0.2480983 4230.1164
    13          EducationHigh School 1.22502953 0.20541610  0.9880674 4301.5359
    14         EducationSome College 1.38655074 0.20396149  1.6023573 4067.5040
    15         EducationCollege Grad 1.58585932 0.21228577  2.1721965 3668.2688
    16                HealthGenVgood 0.95231898 0.13623807 -0.3586020  815.9342
    17                 HealthGenGood 1.84730440 0.13037788  4.7072977 1677.9328
    18                 HealthGenFair 2.90628262 0.15246854  6.9973442 1699.6166
    19                 HealthGenPoor 4.18397149 0.25679809  5.5734874  522.2770
    20              DepressedSeveral 2.22046522 0.09302089  8.5756726  558.6786
    21                 DepressedMost 3.66189740 0.13000845  9.9838239  572.8741
    22 PhysActiveYes:AgeDecade 30-39 1.11187913 0.21419186  0.4951238 3904.4459
    23 PhysActiveYes:AgeDecade 40-49 0.92776514 0.20104616 -0.3729326 4730.0078
    24 PhysActiveYes:AgeDecade 50-59 0.87815296 0.20082346 -0.6470085 4294.3059
            p.value   conf.low conf.high
    1  2.210340e-16 0.05591791 0.1689683
    2  3.496041e-01 0.85225826 1.5708981
    3  6.348535e-01 0.66056918 1.2878038
    4  1.376833e-02 1.08343529 2.0215627
    5  8.941640e-06 1.47533560 2.7240571
    6  6.635782e-10 0.56767773 0.7454222
    7  3.595630e-03 0.40519594 0.8381343
    8  4.416395e-08 0.25363968 0.5225298
    9  6.383049e-06 1.32511343 2.0400034
    10 1.773078e-02 0.48088234 0.9328185
    11 1.892010e-01 0.91814416 1.0170632
    12 8.040704e-01 0.69552169 1.5972825
    13 3.231752e-01 0.81893012 1.8325097
    14 1.091543e-01 0.92954787 2.0682345
    15 2.990469e-02 1.04594064 2.4044861
    16 7.199856e-01 0.72885998 1.2442876
    17 2.716490e-06 1.43047576 2.3855934
    18 3.739270e-12 2.15508252 3.9193296
    19 4.006512e-08 2.52635315 6.9292044
    20 9.710384e-17 1.84966270 2.6656026
    21 9.509201e-22 2.83666785 4.7271987
    22 6.205406e-01 0.73060157 1.6921332
    23 7.092153e-01 0.62555204 1.3759817
    24 5.176610e-01 0.59235320 1.3018460

``` r
broom::tidy(lm3, conf.int = TRUE, exponentiate = TRUE)
```

    # A tibble: 24 × 7
       term            estimate std.error statistic  p.value conf.low conf.high
       <chr>              <dbl>     <dbl>     <dbl>    <dbl>    <dbl>     <dbl>
     1 (Intercept)        0.140    0.315     -6.22  4.88e-10   0.0750     0.259
     2 PhysActiveYes      0.894    0.169     -0.663 5.07e- 1   0.643      1.25
     3 AgeDecade 30-39    0.772    0.185     -1.40  1.62e- 1   0.536      1.11
     4 AgeDecade 40-49    1.26     0.172      1.36  1.72e- 1   0.904      1.78
     5 AgeDecade 50-59    1.52     0.170      2.46  1.38e- 2   1.09       2.12
     6 Sexmale            0.654    0.0749    -5.67  1.46e- 8   0.565      0.757
     7 Race1Hispanic      0.626    0.205     -2.28  2.25e- 2   0.416      0.931
     8 Race1Mexican       0.376    0.204     -4.79  1.64e- 6   0.250      0.557
     9 Race1White         1.60     0.123      3.83  1.28e- 4   1.26       2.05
    10 Race1Other         0.633    0.195     -2.35  1.90e- 2   0.430      0.923
    # ℹ 14 more rows

``` r
#Disclaimer: This is not my code. I was able to get both tables, but did not know how to present them in an effective manner. I used AI to construct this nice table that compares them
mi <- summary(pooled_results, conf.int = TRUE, exponentiate = TRUE)

cc <- broom::tidy(lm3, conf.int = TRUE, exponentiate = TRUE)

if (!"conf.low" %in% names(mi)) {
  mi <- mi %>%
    rename(conf.low = `2.5 %`, conf.high = `97.5 %`)
}
results <- bind_rows(
  "Multiple Imputation" = mi,
  "Complete Case" = cc,
  .id = "Model"
)

results %>%
  filter(term != "(Intercept)") %>%
  mutate(
    OR_CI = sprintf("%.2f (%.2f, %.2f)",
                    estimate, conf.low, conf.high)
  ) %>%
  select(term, Model, OR_CI) %>%
  pivot_wider(names_from = Model, values_from = OR_CI) %>%
  knitr::kable(
    col.names = c("Variable",
                  "Multiple Imputation OR (95% CI)",
                  "Complete Case OR (95% CI)"),
    caption = "Comparison of Logistic Regression Results"
  )
```

| Variable | Multiple Imputation OR (95% CI) | Complete Case OR (95% CI) |
|:---|:---|:---|
| PhysActiveYes | 1.16 (0.85, 1.57) | 0.89 (0.64, 1.25) |
| AgeDecade 30-39 | 0.92 (0.66, 1.29) | 0.77 (0.54, 1.11) |
| AgeDecade 40-49 | 1.48 (1.08, 2.02) | 1.26 (0.90, 1.78) |
| AgeDecade 50-59 | 2.00 (1.48, 2.72) | 1.52 (1.09, 2.12) |
| Sexmale | 0.65 (0.57, 0.75) | 0.65 (0.56, 0.76) |
| Race1Hispanic | 0.58 (0.41, 0.84) | 0.63 (0.42, 0.93) |
| Race1Mexican | 0.36 (0.25, 0.52) | 0.38 (0.25, 0.56) |
| Race1White | 1.64 (1.33, 2.04) | 1.60 (1.26, 2.05) |
| Race1Other | 0.67 (0.48, 0.93) | 0.63 (0.43, 0.92) |
| Poverty | 0.97 (0.92, 1.02) | 0.96 (0.91, 1.01) |
| Education9 - 11th Grade | 1.05 (0.70, 1.60) | 0.92 (0.57, 1.51) |
| EducationHigh School | 1.23 (0.82, 1.83) | 0.96 (0.60, 1.55) |
| EducationSome College | 1.39 (0.93, 2.07) | 1.14 (0.72, 1.85) |
| EducationCollege Grad | 1.59 (1.05, 2.40) | 1.32 (0.82, 2.16) |
| HealthGenVgood | 0.95 (0.73, 1.24) | 0.98 (0.75, 1.30) |
| HealthGenGood | 1.85 (1.43, 2.39) | 1.87 (1.43, 2.46) |
| HealthGenFair | 2.91 (2.16, 3.92) | 3.14 (2.29, 4.33) |
| HealthGenPoor | 4.18 (2.53, 6.93) | 5.07 (2.94, 8.78) |
| DepressedSeveral | 2.22 (1.85, 2.67) | 2.20 (1.82, 2.65) |
| DepressedMost | 3.66 (2.84, 4.73) | 3.70 (2.84, 4.84) |
| PhysActiveYes:AgeDecade 30-39 | 1.11 (0.73, 1.69) | 1.60 (1.01, 2.53) |
| PhysActiveYes:AgeDecade 40-49 | 0.93 (0.63, 1.38) | 1.23 (0.80, 1.89) |
| PhysActiveYes:AgeDecade 50-59 | 0.88 (0.59, 1.30) | 1.22 (0.79, 1.86) |

Comparison of Logistic Regression Results

Above is a nice table comparing our logistic regression model on our
complete cases and multiple imputation datasets. There are a number of
interesting results. Firstly, exercise is insignificant in both. (Yes,
they have opposing effects with one being above 1 and the other being
below, but both overlap with 1 so it is hard to gauge any statistical
reasoning. The only significant age group variable was 50-59, where they
had 2.00 and 1.52 times the odds of sleep trouble compared to 20-29 year
olds. (First estimate is MI, second is CC) We see an interesting dynamic
in males, where they have 0.65 times the odds of sleep trouble than
females which is consistent in both models. All races except other were
significant when compared to the baseline of Black, with Hispanic and
Mexicans experiencing lesser odds and Whites experiencing higher odds.
Poverty remained insignificant in both models. We see an increasing
trend in education, where higher levels of education indicated
increasing odds of sleep trouble. As mentioned before, sleep trouble was
defined as a history of self-reporting to a physician. In terms of
general health, we see a decreasing relationship, where poorer health
individuals had significantly higher odds of experiencing sleep trouble.
For example, people with poor health had 4.18 and 5.07 times the odds of
experiencing sleep trouble compared to those in excellent health, which
is an enormous effect. We see a similar trend for depression, where
people who have depression most days had 3.66 and 3.70 times the odds of
experiencing sleep trouble as people who did have depression. We don’t
see any evidence of effect measure modification, as all three
interaction terms remained insignificant.

## Discussion

We’ve seen a lot of interesting trends in our data, and some disparities
between our two models. While our model did not have missingness in the
outcome, it had (\>5%) for our depression, general health, and poverty
variables which were shown to be significant in examining the
relationship between age, exercise, and physical activitiy. In terms of
this effect, we only observed that 50-59 had 2.00 and 1.52 times the
odds of sleep trouble compared to 20-29 year olds. There does not appear
to be a significant relationship between exercise and sleep trouble
themselves, however this does not rule out possible mediators. For
example, exercise is known to increase general health, which was very
significantly negatively associated with sleep trouble, so including it
in our model could explain the washed effect. We saw disparities between
race, education, and poverty levels which point towards inequitable
healthcare access. A great avenue of future research would be examining
this healthcare access and how it affects patient outcomes, as
marginalized groups are known to have lesser access to clinics,
physicians, and treatments that may cause serious adverse health
effects. Of course, one must take these findings with a grain of salt,
but the overall objective of this project has been measured (using the
assumptions and chosen statistical methodologies) finding no association
between exercise and sleep trouble, and only a moderate negative
relationship for adults aged 50-59.

## Limitations

There are several limitations in this analysis that can hinder validity
and interpretable, unbiased results. First, this was my first time
utilizing MICE imputation, and the discrepancies between my pooled
regression and complete case regression coefficients may jeopardize
validity in the entire analysis. While they did agree on most
coefficients, with most significant results staying significant and
viceversa for insignificant, a set of fresh eyes would be great in
analyzing this method. Missing observations may have systematically
differed from nonmissing ones. Secondly, there may be more covariates
that need to be included that significantly effect sleep trouble, age,
exercise, or any combination of the three. There are some interesting
relationships between the variables as well. For example, general health
may act as a mediator betweene exercise and sleep trouble, while also
reducing the likelihood of depression. These complex, bi-directional
relationships between the variables may call for a more sophisticated
method of variable selection and regression.

## Reference

Adjaye-Gbewonyo D, Ng AE, Black LI. Sleep difficulties in adults: United
States, 2020. NCHS Data Brief, no 436. Hyattsville, MD: National Center
for Health Statistics. 2022. DOI:
<https://dx.doi.org/10.15620/cdc:117490>.

Xie Y, Liu S, Chen XJ, Yu HH, Yang Y, Wang W. Effects of Exercise on
Sleep Quality and Insomnia in Adults: A Systematic Review and
Meta-Analysis of Randomized Controlled Trials. Front Psychiatry. 2021
Jun 7;12:664499. doi: 10.3389/fpsyt.2021.664499. PMID: 34163383; PMCID:
PMC8215288.
