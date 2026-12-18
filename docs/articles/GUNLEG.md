# GunLegislation

## Introduction

Firearms have been a controversial and prevalent issue throughout most,
if not all, of American history. In recent years, gun control has become
a microcosm of politics in America, sparking intense polarization. Johns
Hopkins reports that, in 2024, there was a firearm death about every 12
minutes (44,447 people). In Siegel et al (2017), the authors found that
the number of firearm laws nearly doubled between 1991 and 2016, with
notable heterogeneity between States. In this project, I plan to examine
legislative trends throughout history to see if there are any systematic
differences in gun legislation among the varying regions. While, of
course, it is known that the South is more pro-gun while the Northeast
is anti-gun, statistically verifying and getting a clearer picture of
these trends is important.

``` r
data(gunleg, package="finalproject")
```

``` r
library(ggplot2)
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
    ✔ forcats   1.0.1     ✔ stringr   1.6.0
    ✔ lubridate 1.9.5     ✔ tibble    3.3.1
    ✔ purrr     1.2.2     ✔ tidyr     1.3.2
    ✔ readr     2.2.0     

    ── Conflicts ────────────────────────────────────────── tidyverse_conflicts() ──
    ✖ dplyr::filter() masks stats::filter()
    ✖ dplyr::lag()    masks stats::lag()
    ℹ Use the conflicted package (<http://conflicted.r-lib.org/>) to force all conflicts to become errors

``` r
library(glmnet)
```

    Loading required package: Matrix

    Attaching package: 'Matrix'

    The following objects are masked from 'package:tidyr':

        expand, pack, unpack

    Loaded glmnet 5.2

## Data Cleaning

``` r
summary(is.na(gunleg))
```

       Law.ID          State         State.Postal.Abbreviation FIPS.Code
     Mode :logical   Mode :logical   Mode :logical             Mode :logical
     FALSE:1902      FALSE:1902      FALSE:1902                FALSE:1902

     Law.Class..num. Law.Class       Law.Class.Subtype Handguns.or.Long.Guns
     Mode :logical   Mode :logical   Mode :logical     Mode :logical
     FALSE:1902      FALSE:1902      FALSE:1902        FALSE:1902

       Effect        Type.of.Change  Effective.Date.Note Effective.Date.Year
     Mode :logical   Mode :logical   Mode :logical       Mode :logical
     FALSE:1902      FALSE:1902      FALSE:1902          FALSE:1902

     Effective.Date.Month Effective.Date.Day Statutory.Citation  Content
     Mode :logical        Mode :logical      Mode :logical      Mode :logical
     FALSE:1902           FALSE:1902         FALSE:1902         FALSE:1902

     Supersession.Date.Year Supersession.Date.Month Supersession.Date.Day
     Mode :logical          Mode :logical           Mode :logical
     FALSE:573              FALSE:573               FALSE:573
     TRUE :1329             TRUE :1329              TRUE :1329
     Age.for.Minimum.Age.Laws Length.of.Waiting.Period..days..handguns.
     Mode :logical            Mode :logical
     FALSE:374                FALSE:1902
     TRUE :1528
     Additional.Context.and.Notes Discrepancies
     Mode :logical                Mode :logical
     FALSE:1902                   FALSE:1902
                                                 

We see that there are no missing values in our variables of interest.

``` r
summary(gunleg$Effective.Date.Year)
```

       Min. 1st Qu.  Median    Mean 3rd Qu.    Max.
       1813    1983    1994    1989    2006    2025 

We see that there is a wide range of values. Gun legislation is
constantly changing and has been all too prevalent throughout history.
It has always been a heavily controversial topic between public safety
and freedoms. Recently, it has been the crux of severe political
polarization. The landscape of firearms looks completely different today
than even five years ago. However, looking back at trends starting from
half a century ago can give us some insight.

Next, we want to define regions of states. Thankfully, there’s a whole
section of the government dedicated to exactly this. We’ll just use the
US Census Bureau’s classifications of regions.

``` r
regions <- data.frame(StateABB = state.abb, Region = state.region)
```

Now let’s just merge them

``` r
gunleg <- gunleg %>% rename(ChangeType = Type.of.Change)
gunleg <- gunleg %>% rename(Year = Effective.Date.Year)
gunleg <- gunleg %>% rename(StateABB = State.Postal.Abbreviation)
```

``` r
gunleg <- left_join(gunleg, regions, by = "StateABB")
```

DC is not in a region but still an area of interest, because it’s right
at the heart of political change and gun legislation.

``` r
gunleg$Region <- as.character(gunleg$Region)
gunleg$Region[is.na(gunleg$Region)] <- "DC"
```

Perfect. We’re ready to do some EDA

## Exploratory Data Analysis

``` r
ggplot(gunleg, aes(x = Region, fill = Region)) + geom_bar() + labs(y = "Number of Policy Changes")
```

![](GUNLEG_files/figure-html/unnamed-chunk-9-1.png)

We see a consistent trend across all regions. The South and West tend to
have more states, which could explain the larger counts compared to the
Northeast and North Central, however the Northeast tends to have a
higher population.

``` r
ggplot(gunleg, aes(x = Region, fill = Effect)) + geom_bar(position = "fill") + scale_y_continuous(labels = scales::percent) + labs(y = "Proportion of Policy Changes")
```

![](GUNLEG_files/figure-html/unnamed-chunk-10-1.png)

We see that most gun legislation has been restrictive in every region.
North Central and South boast the largest proportion of permissive gun
legislation, which makes sense historically. Let’s see if theres a
statistically significant difference using a chi-squared test

``` r
tab <- table(gunleg$Region, gunleg$Effect)
round(prop.table(tab, margin = 1), 3)
```

                    Permissive Restrictive
      DC                 0.140       0.860
      North Central      0.266       0.734
      Northeast          0.150       0.850
      South              0.294       0.706
      West               0.216       0.784

``` r
chisq.test(tab)
```

        Pearson's Chi-squared test

    data:  tab
    X-squared = 33.101, df = 4, p-value = 1.139e-06

There is a statistically significant difference. Southern and North
Central states had significantly higher likelihoods of passing
permissive laws than expected under the null hypothesis. This is
evidence that Southern and North Central states have differing policies
than the other regions, which is of course obvious, but great to see
statistically backed up!

Let’s see how these changes changed over time.

``` r
gunleg %>% count(Year, Region) %>% ggplot(aes(x = Year, y = n, color = Region)) +
  geom_line() + labs(y = "Number of Policy Changes")
```

![](GUNLEG_files/figure-html/unnamed-chunk-12-1.png)

Woah. This graph’s a little hard to read, but provides us interesting
insights. First, we see this giant spike in about 1990ish. Let’s
truncate it starting from 1950 instead.

``` r
gunleg %>% count(Year, Region) %>% filter(Year >= 1950) %>% ggplot(aes(x = Year, y = n, color = Region)) +
  geom_line() + labs(y = "Number of Policy Changes")
```

![](GUNLEG_files/figure-html/unnamed-chunk-13-1.png)

That’s a little bit easier. It’s hard to gain insight from this graph.
We see that it ebbs and flows from year to year for about every region.
According to historical legislation, 1993 and 1994 were important years
for gun reform, with the Brady Handgun Violence Prevention and Violent
Crime Control and Law Enforcement Acts being passed.

Now, let’s look at the effect types.

``` r
ggplot(gunleg, aes(x = Region, fill = ChangeType)) + geom_bar(position = "fill") + scale_y_continuous(labels = scales::percent) + labs(y = "Proportion of Policy Changes")
```

![](GUNLEG_files/figure-html/unnamed-chunk-14-1.png)

We see similar trends in all of the regions. A large portion were
implementing a new law, with a smaller subset modifying and old one, and
repealing happens very rarely. This makes sense, new laws get passed so
frequently that kind of modify and repeal old ones in an indirect
manner.

Now I know we’re focusing on regions, but it’s possible that some
heavyweight states are disproportionally represented within their
region, which can be attributing to the effects as a whole. It’s
important to analyze these States with high influence.

``` r
gunleg %>%
  count(StateABB, Region) %>% ggplot(aes(x = reorder(StateABB, n), y = n, fill = Region)) +
  geom_col() + coord_flip() + labs(x = "State", y = "Number of Policy Changes") + theme_minimal() + theme(axis.text.y = element_text(size = 9))
```

![](GUNLEG_files/figure-html/unnamed-chunk-15-1.png)

Woah. There’s a huge disparity between the States, which make sense.
California, Hawaii, and Connecticut are the most legislatively active
States. Who would’ve guessed Hawaii? Why is this the case. Let’s look
into it with some outside research. It turns out that the kingdom that
reigned Hawaii before it became a State was already pretty anti-gun, and
this mantra continued forward throughout its tenure as a State. We see
that South Dakota, Kansas, and Montana have the three lowest policy
changes.

I think we’ve uncovered enough interesting trends, facts, and summary
statistics that give us a good foundation to work with. Let’s run some
regressions to see how policy changes have in fact changed over time.

I also think I will now restrict my analysis to 1950 and above just
because we saw how the period before was systematically different, and
not every region was available in the data.

``` r
dat <- gunleg %>% filter(Year >= 1950)
```

``` r
dat <- gunleg %>%
  filter(Year >= 1950,
         Region != "DC",
         Effect %in% c("Restrictive", "Permissive")) %>%
  mutate(
    Restrictive = as.integer(Effect == "Restrictive"),
    Region = relevel(factor(Region), ref = "South"),
  )
```

## Modeling

``` r
m3 <- glm(Restrictive ~ Region + Year + Region:Year, family = binomial, data = dat)
```

``` r
summary(m3)
```

    Call:
    glm(formula = Restrictive ~ Region + Year + Region:Year, family = binomial,
        data = dat)

    Coefficients:
                               Estimate Std. Error z value Pr(>|z|)
    (Intercept)               36.219109  14.380294   2.519 0.011780 *
    RegionNorth Central       21.102333  22.014524   0.959 0.337778
    RegionNortheast          -65.962911  22.712992  -2.904 0.003682 **
    RegionWest               -76.546998  20.202714  -3.789 0.000151 ***
    Year                      -0.017672   0.007195  -2.456 0.014042 *
    RegionNorth Central:Year  -0.010474   0.011015  -0.951 0.341652
    RegionNortheast:Year       0.033597   0.011390   2.950 0.003181 **
    RegionWest:Year            0.038608   0.010120   3.815 0.000136 ***
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    (Dispersion parameter for binomial family taken to be 1)

        Null deviance: 1755.3  on 1688  degrees of freedom
    Residual deviance: 1685.6  on 1681  degrees of freedom
    AIC: 1701.6

    Number of Fisher Scoring iterations: 4

My coefficients are a bit hard to interpret because it’s using 0 as the
reference year. So let’s center them to 1950. Also, let’s go by decade
instead.

``` r
dat <- dat %>%
  mutate(Decade = (Year - 1950) / 10)

m3 <- glm(Restrictive ~ Region * Decade,
          family = binomial, data = dat)

summary(m3)
```

    Call:
    glm(formula = Restrictive ~ Region * Decade, family = binomial,
        data = dat)

    Coefficients:
                               Estimate Std. Error z value Pr(>|z|)
    (Intercept)                 1.75859    0.36439   4.826 1.39e-06 ***
    RegionNorth Central         0.67716    0.55779   1.214 0.224746
    RegionNortheast            -0.44880    0.53836  -0.834 0.404488
    RegionWest                 -1.26232    0.49308  -2.560 0.010465 *
    Decade                     -0.17672    0.07195  -2.456 0.014042 *
    RegionNorth Central:Decade -0.10474    0.11015  -0.951 0.341652
    RegionNortheast:Decade      0.33597    0.11390   2.950 0.003181 **
    RegionWest:Decade           0.38608    0.10120   3.815 0.000136 ***
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    (Dispersion parameter for binomial family taken to be 1)

        Null deviance: 1755.3  on 1688  degrees of freedom
    Residual deviance: 1685.6  on 1681  degrees of freedom
    AIC: 1701.6

    Number of Fisher Scoring iterations: 4

Using the South as our reference region, we see that only the West
exhibits a statistically significant regional difference in 1950.
Specifically, the West had 0.28 times the odds of a legislative change
being restrictive rather than permissive compared to the South. The
North Central and Northeast regions did not differ significantly from
the South at the reference year. For each additional decade, the odds of
a restrictive legislative change in the South decreased by 16.2%, which
highlights how the South became more lenient with gun reform over time.
For interaction terms, for each additional decade, the
Northeast-to-South odds ratio increased by 39.9%, while the
West-to-South odds ratio increased by 47.1%. Both interaction effects
were statistically significant, suggesting that temporal legislative
trends in these regions differed significantly from those in the South.

Let’s visualize these reports.

``` r
newdat <- expand.grid(
  Region = levels(dat$Region),
  Year = seq(min(dat$Year), max(dat$Year))
)

newdat$Decade <- (newdat$Year - 1950) / 10

newdat$Probability <- predict(m3, newdata = newdat, type = "response")

ggplot(newdat, aes(x = Year, y = Probability, color = Region)) +
  geom_line(linewidth = 1) +
  scale_y_continuous(labels = scales::percent, limits = c(0, 1)) +
  labs(
    title = "Predicted Probability of Restrictive Policy Changes",
    x = "Year",
    y = "Predicted Probability"
  ) +
  theme_minimal()
```

![](GUNLEG_files/figure-html/unnamed-chunk-21-1.png)

We that the Northeast and West and the South and North Central exhibit
similar trends. The predicted probability of a restrictive policy change
decreases more sharply for the South and North Central compared to the
increases for the other two regions, showcasing our effect measure
modification. This makes sense because firearms have been a point of
contention in the South and a hallmark of Southern states and the
Republican Party.

## Discussion

In this project we’ve found a number of results. First, throughout
American history most gun legislation has been restrictive, which makes
sense, but this trend has not been consistent along different regions.
The South and North Central became more lenient with gun legislation
overtime, while Northeast and West became more restrictive. We saw the
the South had the highest probability of passing restrictive laws.
Additionally, we observed that gun legislation has increased over time,
which corresponds to the popularity and controversy of gun rights in
America.

## Limitations

Of course, with any statistical report there are a number of limitations
that must be mentioned. First, I did not include many covariates and
only examined regions. Regions as a whole may obscure true effects
hidden within the grouped States, where influential states may
disproportionally contribute to the effect estimates, overshadowing the
other ones. Next, these regions only serve as a proxy for underlyling
political, economic, and social issues within the States themselves.
Further variables can be added to more closely examine these mechanisms.
We also looked at legislation as a whole, looking at total number of
laws passed. Legislation varies heavily by severity, and giving an
appropriate weighting may make more sense. Finally, all inferences here
are associative and not causal, so there could be potential confounders.

## Reference

Centers for Disease Control and Prevention. National Center for Health
Statistics. Underlying Cause of Death.  Age-adjusted Gun Deaths and
Rates per 100,000. WONDER Online Database, 2018-2024. Data Collected:
March 2026 

Siegel, M., Pahn, M., Xuan, Z., Ross, C. S., Galea, S., Kalesan, B.,
Fleegler, E., & Goss, K. A. (2017). Firearm-related laws in all 50 US
states, 1991–2016. *American Journal of Public Health, 107*(7),
1122–1129.
[https://doi.org/10.2105/AJPH.2017.303701](https://doi.org/10.2105/AJPH.2017.303701?utm_source=chatgpt.com)
