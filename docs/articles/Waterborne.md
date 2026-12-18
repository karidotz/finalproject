# Waterborne Disease

## Waterborne disease analysis

### Investigative Objectives

Waterborne pathogens are essential public health concerns worldwide.
Diseases like Cholera, Hepatitis A, and norovirus are all caused by
waterborne pathogens found in various bodies of water. The subtropical
climate in Florida, with more than 1000 miles of coastline, makes the
state especially vulnerable to the growth and spread of waterborne
pathogens. The large population and high-volume of tourism at Florida
also accelerated outbreak transmission (Rhoden et al., 2021). In this
study, I aim to understand whether water exposure has an association on
the number of outbreaks in Florida, from 2020 to 2023.

``` r

data(waterborne, package="finalproject") # once package is installed
```

#### Data Cleaning

``` r

library(dplyr)
```

    Attaching package: 'dplyr'

    The following objects are masked from 'package:stats':

        filter, lag

    The following objects are masked from 'package:base':

        intersect, setdiff, setequal, union

``` r

library(ggplot2)
data = bind_rows(waterborne)
data <- data[,-c(1:4)] 
  
df <- data |> filter(state == "Florida",
             year == c(2021, 2022, 2023))
```

    Warning: There was 1 warning in `filter()`.
    ℹ In argument: `year == c(2021, 2022, 2023)`.
    Caused by warning in `year == c(2021, 2022, 2023)`:
    ! longer object length is not a multiple of shorter object length

``` r

head(df)
```

    # A tibble: 6 × 19
      year  month state   primary_mode etiology    etiology_status setting illnesses
      <chr> <chr> <chr>   <chr>        <chr>       <chr>           <chr>   <chr>
    1 2021  1     Florida Food         Listeria m… Confirmed       Restau… 28
    2 2021  2     Florida Food         Norovirus … Confirmed       Restau… 31
    3 2021  2     Florida Food         Scombroid … Confirmed       Restau… 2
    4 2021  3     Florida Water        Legionella… Confirmed       Subdiv… 2
    5 2021  4     Florida Food         Norovirus   Suspected       Restau… 3
    6 2021  4     Florida Food         Neurotoxic… Suspected       Privat… 2
    # ℹ 11 more variables: deaths <chr>, water_exposure <chr>, water_type <chr>,
    #   serotype_or_genotype <chr>, hospitalizations <chr>,
    #   info_on_hospitalizations <chr>, info_on_deaths <chr>, food_vehicle <chr>,
    #   ifsac_category <chr>, food_contaminated_ingredient <chr>, animal_type <chr>

#### Descriptive Statistics

We first retrieved the histogram of all illness cases caused from
waterborne disease outbreaks in Florida and elsewhere in the U.S., from
2021 to 2023. Overall, we see a similar pattern: Illness cases are
right-skewed with most outbreaks having low infection cases. This
suggests an overall good disease control.

``` r

df |> 
  filter(!is.na(illnesses),
         !is.na(water_exposure)) |> 
  mutate(illnesses = as.numeric(illnesses)) |> 
  ggplot(aes(illnesses)) +geom_histogram()+
  labs(x = "Illness cases", y = "Count", title = "Distribution of Illness cases reported in Florida, 2021-2023")+
  theme_classic()
```

    `stat_bin()` using `bins = 30`. Pick better value with `binwidth`.

![](Waterborne_files/figure-html/unnamed-chunk-3-1.png)

``` r

data |> 
  filter(!is.na(illnesses),
         !is.na(water_exposure),
         year == c("2021", "2022", "2023"),
         state != "Florida") |> 
  mutate(illnesses = as.numeric(illnesses)) |> 
  ggplot(aes(illnesses)) +
  geom_histogram()+
  labs(x = "Illness cases", y = "Count", title = "Distribution of Illness cases reported in the U.S. (except Florida), 2021-2023")+
  theme_classic()
```

    Warning: There was 1 warning in `filter()`.
    ℹ In argument: `year == c("2021", "2022", "2023")`.
    Caused by warning in `year == c("2021", "2022", "2023")`:
    ! longer object length is not a multiple of shorter object length

    `stat_bin()` using `bins = 30`. Pick better value with `binwidth`.

![](Waterborne_files/figure-html/unnamed-chunk-3-2.png)

To better understand if specific water exposure or type contributed more
to outbreak and infection cases, I conducted more analyses focusing on
outbreaks in Florida from 2021 to 2023. After removing NA values in
illnesses and information on water exposure, we calculated the
frequencies of cases by each exposure type, as well as the average,
median, and maximum number of illnesses caused from the outbreak. The
top 3 types of water exposure with highest frequencies over the past 3
years are: Drinking water and recreational water (treated, followed by
untreated).

``` r

exposure_sum <- df |> 
  filter(!is.na(illnesses),
         !is.na(water_exposure)) |> 
  mutate(water_exposure = as.factor(water_exposure),
         illnesses= as.numeric(illnesses)) |> 
  group_by(water_exposure) |> 
  summarise(count = n(),
            mean = mean(illnesses),
            median = median(illnesses),
            max = max(illnesses)) |> 
  arrange(desc(count)) |> slice_head(n=10)
  # extract top 3 water exposures with most frequencies
  exposure_sum <- exposure_sum[1:3,]
  exposure_sum
```

    # A tibble: 3 × 5
      water_exposure                  count  mean median   max
      <fct>                           <int> <dbl>  <dbl> <dbl>
    1 Recreational water -- treated      10   2.2      2     4
    2 Drinking water                      5   3.4      3     6
    3 Recreational water -- untreated     1   2        2     2

From the graphs below, we observed that treated recreational water has
caused the highest number of outbreaks in the 2021-2023 period in
Florida, followed bydrinking water and untreated recreational water.
Comparing the median number of illness cases caused from these
outbreaks, outbreaks from drinking have higher median value than
recreational water.

``` r

  ggplot(exposure_sum, aes(x = water_exposure))+
  geom_col(aes(y = count), alpha = 0.6, fill = "lightblue")+
    labs(x = "Water exposure", 
         y = "Count",
         title = "Number of Outbreaks by Water Exposure Type, Florida, 2021-2023")+
    theme_classic()
```

![](Waterborne_files/figure-html/unnamed-chunk-5-1.png)

``` r

  ggplot(exposure_sum, aes(x = water_exposure))+
    geom_point(aes(y = mean, color = "Mean"), size = 2)+
    geom_point(aes(y = median, color = "Median"), size = 2)+
    labs(x = "Water Exposure", 
         y = "Number of Illness Cases",
         title = "Number of Illness Cases from Waterborne Pathogens, Florida, 2021-2023")+
    theme_classic()
```

![](Waterborne_files/figure-html/unnamed-chunk-5-2.png)

#### Methods

To examine the effect of water type on the number of infection cases
from each outbreak, I fitted a Poisson regression model on our data
looking for the Incidence Rate Ratio. In addition to water exposure
type, we accounted for covariates like setting, and year. In addition, I
evaluated the over-dispersion parameter of the model. A Poisson Model
should be a good fit given that over-dispersion was not observed.

#### Results and Limitations

The summary of the Poisson regression model is printed below, with
corresponding estimated IRRs and their 95% CIs. I didn’t observe any
statistically significant (p-value \< 0.05) associations between water
types and the number of infection cases. Given the small number of
outbreaks in our dataset, it is possible that potential differences were
masked by the small sample size. In the future, I would love to expand
the study to a longer time frame and account for time-varying factors
such as seasonality and changes in policies.

``` r

# Poisson
df <- df |> mutate(illnesses = as.numeric(illnesses))
m1 <- glm(illnesses ~ water_type + setting + factor(year), family = poisson, data = df)
summary(m1)
```

    Call:
    glm(formula = illnesses ~ water_type + setting + factor(year),
        family = poisson, data = df)

    Coefficients: (3 not defined because of singularities)
                                                                Estimate Std. Error
    (Intercept)                                                   1.2672     1.1261
    water_typeHot Tub/Spa/Whirlpool                              -0.5740     0.8765
    water_typeIndividual/Private                                  0.1442     1.2311
    water_typeSpring                                             -0.1058     1.3699
    water_typeTransient Noncommunity                             -0.2613     1.2970
    settingFee-based facility/membership club                     0.4682     1.2173
    settingHospital                                               0.2996     1.3077
    settingHotel/motel                                            0.1442     0.9214
    settingLong-term care/nursing home/assisted living facility   0.9928     1.2423
    settingMobile home/trailer park                               0.6124     0.8591
    settingPark - Other/Unspecified                                   NA         NA
    settingResidence - Multi-unit housing                         0.3875     1.0242
    settingResort                                                     NA         NA
    settingSubdivision/Neighborhood                                   NA         NA
    factor(year)2022                                             -0.3128     0.7444
    factor(year)2023                                             -0.4682     0.6942
                                                                z value Pr(>|z|)
    (Intercept)                                                   1.125    0.260
    water_typeHot Tub/Spa/Whirlpool                              -0.655    0.513
    water_typeIndividual/Private                                  0.117    0.907
    water_typeSpring                                             -0.077    0.938
    water_typeTransient Noncommunity                             -0.201    0.840
    settingFee-based facility/membership club                     0.385    0.701
    settingHospital                                               0.229    0.819
    settingHotel/motel                                            0.157    0.876
    settingLong-term care/nursing home/assisted living facility   0.799    0.424
    settingMobile home/trailer park                               0.713    0.476
    settingPark - Other/Unspecified                                  NA       NA
    settingResidence - Multi-unit housing                         0.378    0.705
    settingResort                                                    NA       NA
    settingSubdivision/Neighborhood                                  NA       NA
    factor(year)2022                                             -0.420    0.674
    factor(year)2023                                             -0.674    0.500

    (Dispersion parameter for poisson family taken to be 1)

        Null deviance: 5.70433  on 15  degrees of freedom
    Residual deviance: 0.21475  on  3  degrees of freedom
      (21 observations deleted due to missingness)
    AIC: 70.864

    Number of Fisher Scoring iterations: 4

``` r

# Check overdispersion 
sum(residuals(m1, type = "pearson")^2) / m1$df.residual
```

    [1] 0.07159763

``` r

# Incidence rate ratios with CIs
exp(cbind(IRR = coef(m1), 
          confint(m1)))
```

    Waiting for profiling to be done...

                                                                      IRR
    (Intercept)                                                 3.5508123
    water_typeHot Tub/Spa/Whirlpool                             0.5632514
    water_typeIndividual/Private                                1.1551229
    water_typeSpring                                            0.8995836
    water_typeTransient Noncommunity                            0.7700819
    settingFee-based facility/membership club                   1.5971263
    settingHospital                                             1.3493754
    settingHotel/motel                                          1.1551229
    settingLong-term care/nursing home/assisted living facility 2.6987508
    settingMobile home/trailer park                             1.8448771
    settingPark - Other/Unspecified                                    NA
    settingResidence - Multi-unit housing                       1.4732508
    settingResort                                                      NA
    settingSubdivision/Neighborhood                                    NA
    factor(year)2022                                            0.7314175
    factor(year)2023                                            0.6261246
                                                                     2.5 %
    (Intercept)                                                 0.32133037
    water_typeHot Tub/Spa/Whirlpool                             0.09218720
    water_typeIndividual/Private                                0.10300477
    water_typeSpring                                            0.05774268
    water_typeTransient Noncommunity                            0.05541892
    settingFee-based facility/membership club                   0.13477035
    settingHospital                                             0.10605057
    settingHotel/motel                                          0.19363432
    settingLong-term care/nursing home/assisted living facility 0.25393803
    settingMobile home/trailer park                             0.37438480
    settingPark - Other/Unspecified                                     NA
    settingResidence - Multi-unit housing                       0.22099116
    settingResort                                                       NA
    settingSubdivision/Neighborhood                                     NA
    factor(year)2022                                            0.15631797
    factor(year)2023                                            0.14553236
                                                                   97.5 %
    (Intercept)                                                 31.177216
    water_typeHot Tub/Spa/Whirlpool                              3.311019
    water_typeIndividual/Private                                14.903996
    water_typeSpring                                            14.551782
    water_typeTransient Noncommunity                            10.798471
    settingFee-based facility/membership club                   19.502167
    settingHospital                                             20.134541
    settingHotel/motel                                           8.899885
    settingLong-term care/nursing home/assisted living facility 36.765900
    settingMobile home/trailer park                             13.235053
    settingPark - Other/Unspecified                                    NA
    settingResidence - Multi-unit housing                       13.894004
    settingResort                                                      NA
    settingSubdivision/Neighborhood                                    NA
    factor(year)2022                                             3.153066
    factor(year)2023                                             2.402532

#### References

Rhoden, K., Alonso, J., Carmona, M., Pham, M., & Barnes, A. N. (2021).
Twenty years of waterborne and related disease reports in Florida, USA.
*One Health*, *13*, Article 100294.
https://doi.org/10.1016/j.onehlt.2021.100294
