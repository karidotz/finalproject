# Socioecnomic Factors on the Age at Diabetes Diagnosis

### Investigative Objectives

Type 2 diabetes is a common chronic disease vastly prevalent in both
developed and developing countries. According to a systematic analysis
on Type 2 diabetes by Agardh et al. (2011), Type 2 diabetes is more
likely to develop among those with lower socioeconomic status.

While the study focused on incidence rates of diabetes, few studies have
dealt with the potential associations between time at diagnosis and the
socioeconomic factors. The primary goal of this study is to examine the
effect of socioeconomic factors on people’s age at diabetes diagnosis,
among diabetic adults in the US, according to the National Health and
Nutrition Examination Survey (NHANES) data from 2009 to 2012.

### Data Cleaning

``` r

library(ggplot2)
library(purrr)
library(NHANES)
```

    Warning: package 'NHANES' was built under R version 4.5.2

``` r

library(dplyr)
```

    Attaching package: 'dplyr'

    The following objects are masked from 'package:stats':

        filter, lag

    The following objects are masked from 'package:base':

        intersect, setdiff, setequal, union

``` r

library(tidyr)
library(survey) 
```

    Warning: package 'survey' was built under R version 4.5.2

    Loading required package: grid

    Loading required package: Matrix

    Attaching package: 'Matrix'

    The following objects are masked from 'package:tidyr':

        expand, pack, unpack

    Loading required package: survival

    Attaching package: 'survey'

    The following object is masked from 'package:graphics':

        dotchart

``` r

library(survival)
data(NHANES)
d <- NHANESraw %>%   
  mutate(
    wt     = WTMEC2YR / 2,   # two survey cycles
    diab  = as.factor(as.integer(Diabetes == "Yes")),
    time   = ifelse(diab == 1, DiabetesAge, Age),
    income = cut(HHIncomeMid, c(0, 20000, 45000, 75000, Inf),
                 labels = c("<20k", "20-45k", "45-75k", "75k+")),
    race = as.factor(Race1), 
    education = as.factor(Education),
    smoking = as.factor(as.integer(Smoke100 =="Yes")),
    alcohol = as.factor(as.integer(Alcohol12PlusYr == "Yes")),
    exercise = as.factor(as.integer(PhysActive == "Yes")),
    sex = as.factor(as.integer(Sex == "female")),
    age = as.numeric(Age)
  ) |> select(wt, diab, time, # time: age at diagnosis 
              race, sex, BMI, age, 
              income, education, exercise, alcohol, smoking, education,
              SDMVPSU, SDMVSTRA)

adults <- d %>% filter(age >= 18, !is.na(diab), wt > 0)
```

I checked the proportion of missingness in each covariate and the
percentage was documented below:

| Covariate       | Income | Education | Exercise    | Smoking | Alcohol | BMI   |
|-----------------|--------|-----------|-------------|---------|---------|-------|
| **Missingness** | 0.11   | 0.05      | 8.355615e-5 | 0.05    | 0.14    | 0.014 |

Missingness ranged from 0.01% to 14% It seems like complete case
analysis won’t damage the validity and efficiency of our estimates for
most covariates, including education, exercise, smoking, and BMI. The
missingness percentage is higher in income and alcohol, with 11% and
14%, respectively. A complete case analysis works well with missingness
below 5% but should be examined with caution for more prevalent missing.

          income    education     exercise      smoking      alcohol          BMI
    1.062834e-01 5.138703e-02 8.355615e-05 5.030080e-02 1.395388e-01 1.370321e-02 

Creating a subset for complete case analysis:

``` r

des <- svydesign(id = ~SDMVPSU, 
                 strata = ~SDMVSTRA, 
                 weights = ~wt,
                 nest = TRUE, data = adults)

# creating subset for complete case analysis
des_a <- subset(des, !is.na(income) & !is.na(education) & !is.na(exercise) &
                  !is.na(alcohol) & !is.na(BMI) & !is.na(smoking)) 
```

### Descriptive Statistics

The boxplots below show the BMI and age distribution by diabetes status,
where diabetes diagnosis = 1 and 0 otherwise. Overall, diabetic patients
have slightly higher BMI compared to non-diabetic patients. Similar
patterns were observed in age as well: participants with diabetes are
overall a lot older than those who are not diagnosed with diabetes. The
median age of diabetic participants is ~60 years old, whereas that of
non-diabetic group is ~43 years old.

For categorical variables, including alcohol consumption, smoking,
education, income, physical exercises, race, and sex, we used barplots
to visualize the distribution among diabetic and non-diabetic group. On
average, people with diabetes skew toward lower levels in education and
household income. Around 20% of diabetes patients are college graduates,
while about 30% of the non-diabetic group are college graduates.
Similarly, about 25% of diabetes individuals have a reported household
income higher than \$75,000, yet as high as 33% of the non-diabetic
individuals fall into that income group. Participant sex distribution
among diabetes and non-diabetes group is mostly identical. For physical
activities, ~60% of the diabetes group reported “No physical activity”,
whereas ~45% of the non-diabetic group reported the same. A higher
percentage of the diabetes group has smoked 100+ cigarettes, compared to
the non-diabetes group. For alcohol, a lower share of the diabetes group
have had 12+ drinks compared to the non-diabetic group.

``` r

svyboxplot(BMI ~ factor(diab), subset(des, !is.na(BMI)),
           all.outliers = TRUE, ylab = "BMI", xlab = "Diabetes (No/Yes)", 
           main = "BMI distribution by diabetes status")
```

![](Socioeconomic-factors-on-age-at-diabetes-diagnosis_files/figure-html/unnamed-chunk-4-1.png)

``` r

svyboxplot(age ~ factor(diab), subset(des, !is.na(age)),
           all.outliers = TRUE, ylab = "Age (years)", xlab = "Diabetes (No/Yes)",
           main = "Age distribution, by diabetes status")
```

![](Socioeconomic-factors-on-age-at-diabetes-diagnosis_files/figure-html/unnamed-chunk-4-2.png)

``` r

cats <- c("income", "education", "race", "sex", "exercise", "smoking", "alcohol")

plot_df <- map_dfr(cats, function(variable) {
  tab <- svytable(as.formula(paste0("~", variable, " + diab")), des)
  as.data.frame(prop.table(tab, margin = 2) * 100) |> 
    # calculate the proportion in each category
    setNames(c("level", "diab", "pct")) |>
    mutate(variable = variable, level = as.character(level))
}) |>
  mutate(level = factor(level, levels = unique(level)),
         diab  = factor(diab, c("0", "1"), c("No diabetes", "Diabetes")))

ggplot(plot_df, aes(level, pct, fill = diab)) +
  geom_col(position = "dodge") +
  facet_wrap(~variable, scales = "free", ncol = 2) +
  labs(y= NULL, x = "Weighted % within diabetes group", 
       title = "Distribution of covariates, by diabetes status", fill = NULL) +
  theme_minimal()
```

![](Socioeconomic-factors-on-age-at-diabetes-diagnosis_files/figure-html/unnamed-chunk-4-3.png)

### Methods

We used the DiabetesAge variable as our outcome, the self-reported age
at diagnosis. The analysis was restricted to adults who are 18 years and
older. Socioeconomic factors are defined as a composite of household
income, education level, physical activity, and alcohol use. Household
income was divided into 4 levels, ranging from “lower than 20k”,
“20-45k”, “45-75k”, to “75k and more”. Education level was also defined
as a category variable of 5 levels, including completion of 8th grade,
9-11th grade, high school, some college, and graduation of college.
Physical activity is a self-reported binary variable coded as “Yes” or
“No”, indicating participants’ self-reported physical activeness.
Smoking status is a self-reported binary variable coded as yes or no,
where yes means the participant has smoked at least100 cigarettes in
lifetime. Similarly, alcohol assumption is recorded as a binary
variable, where “yes” means particpant has had at least 12 drinks in any
one year.

We fitted a logistic regression comparing these factors between
participants with and without diagnosed diabetes, adjusting for
covariates, such as age, gender, BMI, and race. Here, the analysis was
restricted to everyone 18 years and older with diabetes. Since the data
was cross-sectional, results are interpreted as associations.

### Results and Limitations

The summary of the fitted logistic regression model is printed below:

``` r

# regression 
model <- svyglm(time ~ income + education + exercise + alcohol + smoking +
                  age + BMI + sex + race, design = subset(des_a, diab == 1))
summary(model)
```

    Call:
    svyglm(formula = time ~ income + education + exercise + alcohol +
        smoking + age + BMI + sex + race, design = subset(des_a,
        diab == 1))

    Survey design:
    subset(des_a, diab == 1)

    Coefficients:
                             Estimate Std. Error t value Pr(>|t|)
    (Intercept)             -12.01149    4.04762  -2.968  0.00907 **
    income20-45k             -0.19810    1.23634  -0.160  0.87471
    income45-75k             -0.34776    1.17508  -0.296  0.77108
    income75k+               -0.49894    1.13032  -0.441  0.66482
    education9 - 11th Grade   0.58597    2.00615   0.292  0.77397
    educationHigh School      1.81235    1.62942   1.112  0.28246
    educationSome College     3.26829    1.75801   1.859  0.08151 .
    educationCollege Grad     4.40866    1.41725   3.111  0.00673 **
    exercise1                 0.91347    1.18319   0.772  0.45135
    alcohol1                  1.64751    1.31550   1.252  0.22843
    smoking1                 -0.22700    0.69836  -0.325  0.74936
    age                       0.88724    0.02922  30.368 1.42e-15 ***
    BMI                       0.09935    0.07279   1.365  0.19121
    sex1                      1.18832    0.98645   1.205  0.24586
    raceHispanic             -0.06776    1.86235  -0.036  0.97142
    raceMexican               0.85054    1.33651   0.636  0.53352
    raceWhite                -0.13292    0.83797  -0.159  0.87596
    raceOther                 1.19719    1.56085   0.767  0.45424
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    (Dispersion parameter for gaussian family taken to be 120.6015)

    Number of Fisher Scoring iterations: 2

Of all covariates, only education (college graduation) is significantly
correlated with diabetes diagnosis and time at diagnosis. People who
graduated college were diagnosed 4.4 years later than those who finished
only 8th grade, holding all other covariates fixed, on average (p-value
= 0.007). People who finished some college were diagnosed, on average,
3.3 years later than the reference level (finished 8th grade), although
the p-value is a little higher at 0.08.

For other covariates, the associations between higher household income
and earlier diagnosis are rather small and statistically not
significant. Similarly, there doesn’t seem to be significant
associations between physical exercises, alcohol, and smoking with the
age at diabetes diagnosis.

Our study remained a preliminary analysis with several limitations.
First, given that NHANES was a cross-sectional survey, exposures were
self-reported and only reflected the status quo at the time of data
collection. Second, age at diagnosis was self-reported and doesn’t fully
explain the time at which diabetes developed. An earlier diagnosis among
people with lower education levels might reflect higher severity that
raised patients’ awareness earlier, yet it also could indicate easier
healthcare access. Therefore, we need further information to better
understand potential effects of socioeconomic factors on diabetes onset
time and age of diagnosis.

### References

Agardh, E., Allebeck, P., Hallqvist, J., Moradi, T., & Sidorchuk, A.
(2011). Type 2 diabetes incidence and socio-economic position: A
systematic review and meta-analysis. *International Journal of
Epidemiology*, *40*(3), 804–818. https://doi.org/10.1093/ije/dyr029
