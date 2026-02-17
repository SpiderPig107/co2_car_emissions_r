CO2 Emission, How does a car’s features affect its CO2 emissions?
================
25th of November 2025

# Load Environment

### load the relevant library packages

``` r
library(tidyverse)
```

    ## ── Attaching core tidyverse packages ──────────────────────── tidyverse 2.0.0 ──
    ## ✔ dplyr     1.1.4     ✔ readr     2.1.5
    ## ✔ forcats   1.0.1     ✔ stringr   1.6.0
    ## ✔ ggplot2   4.0.0     ✔ tibble    3.3.0
    ## ✔ lubridate 1.9.4     ✔ tidyr     1.3.1
    ## ✔ purrr     1.2.0     
    ## ── Conflicts ────────────────────────────────────────── tidyverse_conflicts() ──
    ## ✖ dplyr::filter() masks stats::filter()
    ## ✖ dplyr::lag()    masks stats::lag()
    ## ℹ Use the conflicted package (<http://conflicted.r-lib.org/>) to force all conflicts to become errors

``` r
library(tidyr)
library(dplyr)
library(ggplot2)
library(tibble)
library(stats)
library(corrplot)
```

    ## corrplot 0.95 loaded

``` r
library(broom)
library(lmtest)
```

    ## Loading required package: zoo
    ## 
    ## Attaching package: 'zoo'
    ## 
    ## The following objects are masked from 'package:base':
    ## 
    ##     as.Date, as.Date.numeric

``` r
library(janitor)
```

    ## 
    ## Attaching package: 'janitor'
    ## 
    ## The following objects are masked from 'package:stats':
    ## 
    ##     chisq.test, fisher.test

``` r
library(car)
```

    ## Loading required package: carData
    ## 
    ## Attaching package: 'car'
    ## 
    ## The following object is masked from 'package:dplyr':
    ## 
    ##     recode
    ## 
    ## The following object is masked from 'package:purrr':
    ## 
    ##     some

``` r
options(scipen = 999)
```

### Import Dataset

``` r
#getwd()
#setwd()

master_data <- read.csv('CO2 Emissions_Canada .csv', sep = ",")

data_description <- read.csv('Data Description .csv')
  
co2_data <- master_data
```

### Dataset overiew

``` r
str(co2_data)
```

    ## 'data.frame':    7385 obs. of  12 variables:
    ##  $ Make                            : chr  "ACURA" "ACURA" "ACURA" "ACURA" ...
    ##  $ Model                           : chr  "ILX" "ILX" "ILX HYBRID" "MDX 4WD" ...
    ##  $ Vehicle.Class                   : chr  "COMPACT" "COMPACT" "COMPACT" "SUV - SMALL" ...
    ##  $ Engine.Size.L.                  : num  2 2.4 1.5 3.5 3.5 3.5 3.5 3.7 3.7 2.4 ...
    ##  $ Cylinders                       : int  4 4 4 6 6 6 6 6 6 4 ...
    ##  $ Transmission                    : chr  "AS5" "M6" "AV7" "AS6" ...
    ##  $ Fuel.Type                       : chr  "Z" "Z" "Z" "Z" ...
    ##  $ Fuel.Consumption.City..L.100.km.: num  9.9 11.2 6 12.7 12.1 11.9 11.8 12.8 13.4 10.6 ...
    ##  $ Fuel.Consumption.Hwy..L.100.km. : num  6.7 7.7 5.8 9.1 8.7 7.7 8.1 9 9.5 7.5 ...
    ##  $ Fuel.Consumption.Comb..L.100.km.: num  8.5 9.6 5.9 11.1 10.6 10 10.1 11.1 11.6 9.2 ...
    ##  $ Fuel.Consumption.Comb..mpg.     : int  33 29 48 25 27 28 28 25 24 31 ...
    ##  $ CO2.Emissions.g.km.             : int  196 221 136 255 244 230 232 255 267 212 ...

``` r
head(co2_data)
```

    ##    Make      Model Vehicle.Class Engine.Size.L. Cylinders Transmission
    ## 1 ACURA        ILX       COMPACT            2.0         4          AS5
    ## 2 ACURA        ILX       COMPACT            2.4         4           M6
    ## 3 ACURA ILX HYBRID       COMPACT            1.5         4          AV7
    ## 4 ACURA    MDX 4WD   SUV - SMALL            3.5         6          AS6
    ## 5 ACURA    RDX AWD   SUV - SMALL            3.5         6          AS6
    ## 6 ACURA        RLX      MID-SIZE            3.5         6          AS6
    ##   Fuel.Type Fuel.Consumption.City..L.100.km. Fuel.Consumption.Hwy..L.100.km.
    ## 1         Z                              9.9                             6.7
    ## 2         Z                             11.2                             7.7
    ## 3         Z                              6.0                             5.8
    ## 4         Z                             12.7                             9.1
    ## 5         Z                             12.1                             8.7
    ## 6         Z                             11.9                             7.7
    ##   Fuel.Consumption.Comb..L.100.km. Fuel.Consumption.Comb..mpg.
    ## 1                              8.5                          33
    ## 2                              9.6                          29
    ## 3                              5.9                          48
    ## 4                             11.1                          25
    ## 5                             10.6                          27
    ## 6                             10.0                          28
    ##   CO2.Emissions.g.km.
    ## 1                 196
    ## 2                 221
    ## 3                 136
    ## 4                 255
    ## 5                 244
    ## 6                 230

``` r
class(co2_data)
```

    ## [1] "data.frame"

### Rename columns

``` r
co2_data <- co2_data %>% 
  rename(make = Make,
         model = Model, 
         vehicle_class = Vehicle.Class,
         engine_size_l = Engine.Size.L.,
         cylinders = Cylinders,
         transmission = Transmission,
         fuel_type = Fuel.Type,
         fuel_consumption_city_l_100_km = Fuel.Consumption.City..L.100.km.,
         fuel_consumption_hwy_l_100_km = Fuel.Consumption.Hwy..L.100.km.,
         fuel_consumption_comb_l_100_km = Fuel.Consumption.Comb..L.100.km., 
         fuel_consumption_comb_mpg = Fuel.Consumption.Comb..mpg., 
         co2_emissions_g_km = CO2.Emissions.g.km.)
```

# Data Cleaning

``` r
#Removing any hidden/ extra space
co2_data<- clean_names(co2_data) 

#Checking any missing values
colSums(is.na(co2_data)) #no NAs in all columns
```

    ##                           make                          model 
    ##                              0                              0 
    ##                  vehicle_class                  engine_size_l 
    ##                              0                              0 
    ##                      cylinders                   transmission 
    ##                              0                              0 
    ##                      fuel_type fuel_consumption_city_l_100_km 
    ##                              0                              0 
    ##  fuel_consumption_hwy_l_100_km fuel_consumption_comb_l_100_km 
    ##                              0                              0 
    ##      fuel_consumption_comb_mpg             co2_emissions_g_km 
    ##                              0                              0

``` r
#Duplication checking
sum(duplicated(co2_data)) # 1103 duplication
```

    ## [1] 1103

``` r
co2_data <- co2_data[!duplicated(co2_data), ]

#Check for any negative values
co2_data[co2_data$engine_size_l <= 0, ]                     #no zeros/ negative values
```

    ##  [1] make                           model                         
    ##  [3] vehicle_class                  engine_size_l                 
    ##  [5] cylinders                      transmission                  
    ##  [7] fuel_type                      fuel_consumption_city_l_100_km
    ##  [9] fuel_consumption_hwy_l_100_km  fuel_consumption_comb_l_100_km
    ## [11] fuel_consumption_comb_mpg      co2_emissions_g_km            
    ## <0 rows> (or 0-length row.names)

``` r
co2_data[co2_data$cylinders <= 0, ]                         #no zeros/ negative values
```

    ##  [1] make                           model                         
    ##  [3] vehicle_class                  engine_size_l                 
    ##  [5] cylinders                      transmission                  
    ##  [7] fuel_type                      fuel_consumption_city_l_100_km
    ##  [9] fuel_consumption_hwy_l_100_km  fuel_consumption_comb_l_100_km
    ## [11] fuel_consumption_comb_mpg      co2_emissions_g_km            
    ## <0 rows> (or 0-length row.names)

``` r
co2_data[co2_data$fuel_consumption_city_l_100_km <= 0, ]    #no zeros/ negative values
```

    ##  [1] make                           model                         
    ##  [3] vehicle_class                  engine_size_l                 
    ##  [5] cylinders                      transmission                  
    ##  [7] fuel_type                      fuel_consumption_city_l_100_km
    ##  [9] fuel_consumption_hwy_l_100_km  fuel_consumption_comb_l_100_km
    ## [11] fuel_consumption_comb_mpg      co2_emissions_g_km            
    ## <0 rows> (or 0-length row.names)

``` r
co2_data[co2_data$fuel_consumption_comb_l_100_km <= 0, ]    #no zeros/ negative values
```

    ##  [1] make                           model                         
    ##  [3] vehicle_class                  engine_size_l                 
    ##  [5] cylinders                      transmission                  
    ##  [7] fuel_type                      fuel_consumption_city_l_100_km
    ##  [9] fuel_consumption_hwy_l_100_km  fuel_consumption_comb_l_100_km
    ## [11] fuel_consumption_comb_mpg      co2_emissions_g_km            
    ## <0 rows> (or 0-length row.names)

``` r
co2_data[co2_data$fuel_consumption_comb_mpg <= 0, ]         #no zeros/ negative values
```

    ##  [1] make                           model                         
    ##  [3] vehicle_class                  engine_size_l                 
    ##  [5] cylinders                      transmission                  
    ##  [7] fuel_type                      fuel_consumption_city_l_100_km
    ##  [9] fuel_consumption_hwy_l_100_km  fuel_consumption_comb_l_100_km
    ## [11] fuel_consumption_comb_mpg      co2_emissions_g_km            
    ## <0 rows> (or 0-length row.names)

``` r
co2_data[co2_data$co2_emissions_g_km <= 0, ]                #no zeros/ negative values
```

    ##  [1] make                           model                         
    ##  [3] vehicle_class                  engine_size_l                 
    ##  [5] cylinders                      transmission                  
    ##  [7] fuel_type                      fuel_consumption_city_l_100_km
    ##  [9] fuel_consumption_hwy_l_100_km  fuel_consumption_comb_l_100_km
    ## [11] fuel_consumption_comb_mpg      co2_emissions_g_km            
    ## <0 rows> (or 0-length row.names)

# Understanding dataset

``` r
summary(co2_data)
```

    ##      make              model           vehicle_class      engine_size_l  
    ##  Length:6282        Length:6282        Length:6282        Min.   :0.900  
    ##  Class :character   Class :character   Class :character   1st Qu.:2.000  
    ##  Mode  :character   Mode  :character   Mode  :character   Median :3.000  
    ##                                                           Mean   :3.162  
    ##                                                           3rd Qu.:3.700  
    ##                                                           Max.   :8.400  
    ##    cylinders      transmission        fuel_type        
    ##  Min.   : 3.000   Length:6282        Length:6282       
    ##  1st Qu.: 4.000   Class :character   Class :character  
    ##  Median : 6.000   Mode  :character   Mode  :character  
    ##  Mean   : 5.619                                        
    ##  3rd Qu.: 6.000                                        
    ##  Max.   :16.000                                        
    ##  fuel_consumption_city_l_100_km fuel_consumption_hwy_l_100_km
    ##  Min.   : 4.20                  Min.   : 4.000               
    ##  1st Qu.:10.10                  1st Qu.: 7.500               
    ##  Median :12.10                  Median : 8.700               
    ##  Mean   :12.61                  Mean   : 9.071               
    ##  3rd Qu.:14.70                  3rd Qu.:10.300               
    ##  Max.   :30.60                  Max.   :20.600               
    ##  fuel_consumption_comb_l_100_km fuel_consumption_comb_mpg co2_emissions_g_km
    ##  Min.   : 4.10                  Min.   :11.00             Min.   : 96.0     
    ##  1st Qu.: 8.90                  1st Qu.:22.00             1st Qu.:208.0     
    ##  Median :10.60                  Median :27.00             Median :246.0     
    ##  Mean   :11.02                  Mean   :27.41             Mean   :251.2     
    ##  3rd Qu.:12.70                  3rd Qu.:32.00             3rd Qu.:289.0     
    ##  Max.   :26.10                  Max.   :69.00             Max.   :522.0

``` r
str(co2_data)
```

    ## 'data.frame':    6282 obs. of  12 variables:
    ##  $ make                          : chr  "ACURA" "ACURA" "ACURA" "ACURA" ...
    ##  $ model                         : chr  "ILX" "ILX" "ILX HYBRID" "MDX 4WD" ...
    ##  $ vehicle_class                 : chr  "COMPACT" "COMPACT" "COMPACT" "SUV - SMALL" ...
    ##  $ engine_size_l                 : num  2 2.4 1.5 3.5 3.5 3.5 3.5 3.7 3.7 2.4 ...
    ##  $ cylinders                     : int  4 4 4 6 6 6 6 6 6 4 ...
    ##  $ transmission                  : chr  "AS5" "M6" "AV7" "AS6" ...
    ##  $ fuel_type                     : chr  "Z" "Z" "Z" "Z" ...
    ##  $ fuel_consumption_city_l_100_km: num  9.9 11.2 6 12.7 12.1 11.9 11.8 12.8 13.4 10.6 ...
    ##  $ fuel_consumption_hwy_l_100_km : num  6.7 7.7 5.8 9.1 8.7 7.7 8.1 9 9.5 7.5 ...
    ##  $ fuel_consumption_comb_l_100_km: num  8.5 9.6 5.9 11.1 10.6 10 10.1 11.1 11.6 9.2 ...
    ##  $ fuel_consumption_comb_mpg     : int  33 29 48 25 27 28 28 25 24 31 ...
    ##  $ co2_emissions_g_km            : int  196 221 136 255 244 230 232 255 267 212 ...

``` r
length(unique(co2_data$make))                  # 42 unique values won't be included in lm
```

    ## [1] 42

``` r
length(unique(co2_data$model))                 # 2052 unique values won't be included in lm
```

    ## [1] 2053

``` r
length(unique(co2_data$vehicle_class))         # 16 unique values is included in lm
```

    ## [1] 16

``` r
length(unique(co2_data$transmission))          # 27 unique values won't be included in lm
```

    ## [1] 27

``` r
length(unique(co2_data$fuel_type))             # 5 unique values is included in lm
```

    ## [1] 5

Dependent variable: co2_emission_g_km

Numeric variables: 1) engine_size_l; 2) cylinders; 3)
fuel_consumption_city_l_100_km; 4) fuel_consumption_hwy_l_100_km; 5)
fuel_consumption_comb_l_100_km; 6) fuel_consumption_comb_mpg

Categorical variables: 1) make - 42; 2) model - 2053; 3) vehicle_class -
16; 4) transmission - 27; 5) fuel_type - 5

## Correlation between different numerical variables

``` r
co2_data_numeric <- co2_data %>%
  select(where(is.numeric))

corrplot(cor(co2_data_numeric), method = "circle", cl.pos = "r", tl.cex = 0.8) 
```

![](co2_model_files/figure-gfm/unnamed-chunk-7-1.png)<!-- -->

``` r
pairs(co2_data[ ,c('engine_size_l', 'cylinders', 'fuel_consumption_comb_l_100_km', 'co2_emissions_g_km')],
      cex.labels = 0.8)
```

![](co2_model_files/figure-gfm/unnamed-chunk-8-1.png)<!-- -->
Observation: 1) The correlation between all numerical variables is high
2) The fuel_consumption_comb_l_100_km variable is a combination between
fuel_consumption_city_l_100_km and fuel_consumption_hwy_l_100_km,
therefore, only fuel_consumption_comb_l_100_km will be used in our
regression models, because of multicollinearity

## Visualise differences in CO2 emissions by selected categorical variables

``` r
# Check which levels have low number of observations
table(co2_data$vehicle_class)   # VAN - CARGO - 22
```

    ## 
    ##                  COMPACT                FULL-SIZE                 MID-SIZE 
    ##                      903                      508                      983 
    ##              MINICOMPACT                  MINIVAN     PICKUP TRUCK - SMALL 
    ##                      274                       61                      133 
    ##  PICKUP TRUCK - STANDARD  SPECIAL PURPOSE VEHICLE STATION WAGON - MID-SIZE 
    ##                      475                       65                       45 
    ##    STATION WAGON - SMALL               SUBCOMPACT              SUV - SMALL 
    ##                      214                      533                     1006 
    ##           SUV - STANDARD               TWO-SEATER              VAN - CARGO 
    ##                      613                      381                       22 
    ##          VAN - PASSENGER 
    ##                       66

``` r
table(co2_data$fuel_type)       # N (Natural gas) - 1
```

    ## 
    ##    D    E    N    X    Z 
    ##  147  330    1 3039 2765

``` r
# Visualise the differences in co2_emission by selected categorical variables
par(mfrow = c(1, 2))
boxplot(co2_emissions_g_km ~ vehicle_class, 
        data = co2_data, 
        main = "CO2 vs Vehicle Class")  # Significant difference
boxplot(co2_emissions_g_km ~ fuel_type, 
        data = co2_data, 
        main = "CO2 vs Fuel Type")      # Significant difference
```

![](co2_model_files/figure-gfm/unnamed-chunk-9-1.png)<!-- -->

# Multiple Linear Regression Models

## Numerical Variables

### Model

``` r
model_num <- lm(co2_emissions_g_km ~ engine_size_l + fuel_consumption_comb_l_100_km , data = co2_data)

summary(model_num)
```

    ## 
    ## Call:
    ## lm(formula = co2_emissions_g_km ~ engine_size_l + fuel_consumption_comb_l_100_km, 
    ##     data = co2_data)
    ## 
    ## Residuals:
    ##      Min       1Q   Median       3Q      Max 
    ## -120.329   -6.125    1.805   11.164   66.915 
    ## 
    ## Coefficients:
    ##                                Estimate Std. Error t value            Pr(>|t|)
    ## (Intercept)                     61.8945     1.0900   56.78 <0.0000000000000002
    ## engine_size_l                   13.6459     0.3415   39.96 <0.0000000000000002
    ## fuel_consumption_comb_l_100_km  13.2618     0.1582   83.83 <0.0000000000000002
    ##                                   
    ## (Intercept)                    ***
    ## engine_size_l                  ***
    ## fuel_consumption_comb_l_100_km ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 21.14 on 6279 degrees of freedom
    ## Multiple R-squared:  0.8729, Adjusted R-squared:  0.8729 
    ## F-statistic: 2.156e+04 on 2 and 6279 DF,  p-value: < 0.00000000000000022

``` r
plot(model_num)
```

![](co2_model_files/figure-gfm/unnamed-chunk-10-1.png)<!-- -->![](co2_model_files/figure-gfm/unnamed-chunk-10-2.png)<!-- -->![](co2_model_files/figure-gfm/unnamed-chunk-10-3.png)<!-- -->![](co2_model_files/figure-gfm/unnamed-chunk-10-4.png)<!-- -->

``` r
vif(model_num)
```

    ##                  engine_size_l fuel_consumption_comb_l_100_km 
    ##                       3.054733                       3.054733

Interpretation: The adjusted R-squared means that the model explains
87.29% of the variation in CO₂ emissions. As for our residuals, which
are the differences between predicted and actual CO₂ emissions, 50% of
predictions are off by around –6.1 to +11.2 g/km. The model
underestimated the most by –120.3 g/km and overestimated by around 66.9
g/km. If our predictors are all 0 (which cannot happen), the model would
predict 61.89 g/km (our intercept). An increase of engine size by 1
liter increases CO₂ emissions by around 13.65 g/km, and for each extra 1
L/100 km of fuel consumption, CO₂ emissions increase by about 13.26
g/km.

### Residuals diagnostics numerical

``` r
#Shapiro Test - Distribution of Residual Curve

set.seed(123)
resid_sample_num <- sample(model_num$residuals, 5000)
shapiro.test(resid_sample_num) # The max observations for shapiro test is 5000. Our regression model is made from over 6000 observations
```

    ## 
    ##  Shapiro-Wilk normality test
    ## 
    ## data:  resid_sample_num
    ## W = 0.86206, p-value < 0.00000000000000022

``` r
ggplot(tibble(residuals = resid_sample_num), aes(x = residuals)) +
  geom_histogram() +
  labs(title = "Histogram of Sampled Residual", x = "Residuals", y = "Count")
```

    ## `stat_bin()` using `bins = 30`. Pick better value `binwidth`.

![](co2_model_files/figure-gfm/unnamed-chunk-11-1.png)<!-- -->

``` r
# Interpretation: p-value is < 0.05. This means that the residual distribution is skewed (the dataset has some extremely low or high co2_emission_g_km). The visualisation of the residuals shows that the distribution is skewed to the left.
```

``` r
# Goldfeld-Quant Test - Heteroskedasticity/ Homoskedasticity

gqtest(model_num)
```

    ## 
    ##  Goldfeld-Quandt test
    ## 
    ## data:  model_num
    ## GQ = 0.79071, df1 = 3138, df2 = 3138, p-value = 1
    ## alternative hypothesis: variance increases from segment 1 to 2

``` r
# Interpretation: GQ = 0.79 This means that the variance in the second group is about 79% smaller of the variance in the first group. The p-value is > 0.05. This means that the difference in variance is NOT unusual and tiny, meaning the two groups had the almost the same variance. Homoskedasticity is present.
```

``` r
# Durbin-Watson Test - Autocorrelation

dwtest(model_num)
```

    ## 
    ##  Durbin-Watson test
    ## 
    ## data:  model_num
    ## DW = 1.6389, p-value < 0.00000000000000022
    ## alternative hypothesis: true autocorrelation is greater than 0

``` r
resid_tibble_num <- tibble(fitted = fitted(model_num), 
                       residual = residuals(model_num))

ggplot(resid_tibble_num,
       aes(x = fitted, y = residual)) +
  geom_point()
```

![](co2_model_files/figure-gfm/unnamed-chunk-13-1.png)<!-- -->

``` r
# Interpretation: p-value < 0.05. Autocorrelation does not exist.
```

## Categorical variables

``` r
levels(factor(co2_data$fuel_type))      # Baseline fuel_type - Diesel
```

    ## [1] "D" "E" "N" "X" "Z"

``` r
levels(factor(co2_data$vehicle_class))  # Baseline vehicle_class - Compact
```

    ##  [1] "COMPACT"                  "FULL-SIZE"               
    ##  [3] "MID-SIZE"                 "MINICOMPACT"             
    ##  [5] "MINIVAN"                  "PICKUP TRUCK - SMALL"    
    ##  [7] "PICKUP TRUCK - STANDARD"  "SPECIAL PURPOSE VEHICLE" 
    ##  [9] "STATION WAGON - MID-SIZE" "STATION WAGON - SMALL"   
    ## [11] "SUBCOMPACT"               "SUV - SMALL"             
    ## [13] "SUV - STANDARD"           "TWO-SEATER"              
    ## [15] "VAN - CARGO"              "VAN - PASSENGER"

``` r
model_cat <- lm(co2_emissions_g_km ~ fuel_type + vehicle_class, 
                data = co2_data)

summary(model_cat)
```

    ## 
    ## Call:
    ## lm(formula = co2_emissions_g_km ~ fuel_type + vehicle_class, 
    ##     data = co2_data)
    ## 
    ## Residuals:
    ##      Min       1Q   Median       3Q      Max 
    ## -148.519  -26.640   -3.862   23.550  238.632 
    ## 
    ## Coefficients:
    ##                                       Estimate Std. Error t value
    ## (Intercept)                            180.327      3.881  46.462
    ## fuel_typeE                              12.578      4.377   2.874
    ## fuel_typeN                              23.845     43.529   0.548
    ## fuel_typeX                              14.123      3.700   3.817
    ## fuel_typeZ                              58.513      3.787  15.450
    ## vehicle_classFULL-SIZE                  48.108      2.410  19.961
    ## vehicle_classMID-SIZE                    8.827      2.003   4.407
    ## vehicle_classMINICOMPACT                 3.829      3.022   1.267
    ## vehicle_classMINIVAN                    66.867      5.781  11.566
    ## vehicle_classPICKUP TRUCK - SMALL       84.696      4.106  20.630
    ## vehicle_classPICKUP TRUCK - STANDARD   106.081      2.573  41.236
    ## vehicle_classSPECIAL PURPOSE VEHICLE    37.433      5.597   6.688
    ## vehicle_classSTATION WAGON - MID-SIZE   19.671      6.624   2.970
    ## vehicle_classSTATION WAGON - SMALL      -3.200      3.315  -0.965
    ## vehicle_classSUBCOMPACT                 16.248      2.388   6.805
    ## vehicle_classSUV - SMALL                32.583      2.028  16.063
    ## vehicle_classSUV - STANDARD             94.679      2.289  41.370
    ## vehicle_classTWO-SEATER                 44.528      2.709  16.437
    ## vehicle_classVAN - CARGO               167.752      9.439  17.773
    ## vehicle_classVAN - PASSENGER           203.207      5.604  36.258
    ##                                                   Pr(>|t|)    
    ## (Intercept)                           < 0.0000000000000002 ***
    ## fuel_typeE                                        0.004068 ** 
    ## fuel_typeN                                        0.583842    
    ## fuel_typeX                                        0.000136 ***
    ## fuel_typeZ                            < 0.0000000000000002 ***
    ## vehicle_classFULL-SIZE                < 0.0000000000000002 ***
    ## vehicle_classMID-SIZE                      0.0000106369051 ***
    ## vehicle_classMINICOMPACT                          0.205084    
    ## vehicle_classMINIVAN                  < 0.0000000000000002 ***
    ## vehicle_classPICKUP TRUCK - SMALL     < 0.0000000000000002 ***
    ## vehicle_classPICKUP TRUCK - STANDARD  < 0.0000000000000002 ***
    ## vehicle_classSPECIAL PURPOSE VEHICLE       0.0000000000246 ***
    ## vehicle_classSTATION WAGON - MID-SIZE             0.002990 ** 
    ## vehicle_classSTATION WAGON - SMALL                0.334354    
    ## vehicle_classSUBCOMPACT                    0.0000000000110 ***
    ## vehicle_classSUV - SMALL              < 0.0000000000000002 ***
    ## vehicle_classSUV - STANDARD           < 0.0000000000000002 ***
    ## vehicle_classTWO-SEATER               < 0.0000000000000002 ***
    ## vehicle_classVAN - CARGO              < 0.0000000000000002 ***
    ## vehicle_classVAN - PASSENGER          < 0.0000000000000002 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 43.36 on 6262 degrees of freedom
    ## Multiple R-squared:  0.4669, Adjusted R-squared:  0.4652 
    ## F-statistic: 288.6 on 19 and 6262 DF,  p-value: < 0.00000000000000022

``` r
plot(model_cat)
```

    ## Warning: not plotting observations with leverage one:
    ##   2233

![](co2_model_files/figure-gfm/unnamed-chunk-14-1.png)<!-- -->![](co2_model_files/figure-gfm/unnamed-chunk-14-2.png)<!-- -->![](co2_model_files/figure-gfm/unnamed-chunk-14-3.png)<!-- -->![](co2_model_files/figure-gfm/unnamed-chunk-14-4.png)<!-- -->

``` r
hist(model_cat$residuals)
```

![](co2_model_files/figure-gfm/unnamed-chunk-14-5.png)<!-- -->

``` r
vif(model_cat)
```

    ##                   GVIF Df GVIF^(1/(2*Df))
    ## fuel_type     1.507321  4        1.052630
    ## vehicle_class 1.507321 15        1.013772

Interpretation: Baseline fuel_type - Diesel Baseline vehicle_class -
Compact

Intercept = 180.32. This is the expected co2_emissions_g_km for the
baseline car (Diesel and is Compact).

Residual standard error = 43.36. So the “typical” difference between the
predicted value and the actual value is on average 43.36 g per km.

Adjusted R-squared is 0.46. So 46% of the differences in
co2_emission_g_km can be explained by fuel_type and vehicle_class.

**Fuel Type Coefficients** Among fuel_type, fuel_typeZ has the highest
coefficient (58.51). This means that on average, compact cars with
premium gasoline emits 58.31 g/km more co2 emissions than compact cars
with diesel. Std error for fuel_typeZ is 3.78, meaning that if we were
to re-ran the regression model with random sample, the coefficient would
be between 54.72 and 62.3.

t-value and p-value for all fuel_types (except for fuel_typeN) are above
2 and below 0.05. This means that the effects are real and unlikely due
to random noise.

The coefficient for fuel_typeN (Natural Gas) is unreliable as the
t-and-p-value are below 2 and above 0.05. This is unsurprising as there
is only one observation in the dataset for fuel_typeN.

**Vehicle Class Coefficients** Among vehicle_class, VAN - PASSENGER has
the highest coefficient (203.2). This means that on average, passanger
vans with diesel emits 203.2 g/km more co2 emissions than compact cars
with diesel. Std error for VAN - PASSENGER is 5.60, meaning that if we
were to re-ran the regression model with random sample, the coefficient
would be between 197.6 and 208.8.

t-value and p-value for all vehicle class (except for STATION WAGON -
SMALL and MINICOMPACT) are above 2 and below 0.05. This means that the
effects are real and unlikely due to random noise.

\###We are not entirely sure whether the shapiro, gq and dw tests can be
done on linear regression with categorical variables.### \###
Categorical residuals diagnostics

``` r
# Shapiro Test - Distribution of Residual Curve

set.seed(123)
resid_sample_cat <- sample(model_cat$residuals, 5000)
shapiro.test(resid_sample_cat) # The max observations for shapiro test is 5000. Our regression model is made from over 6000 observations
```

    ## 
    ##  Shapiro-Wilk normality test
    ## 
    ## data:  resid_sample_cat
    ## W = 0.97749, p-value < 0.00000000000000022

``` r
ggplot(tibble(residuals = resid_sample_cat), aes(x = residuals)) +
  geom_histogram() +
  labs(title = "Histogram of Sampled Residual - Categorical Residuals", x = "Residuals", y = "Count")
```

    ## `stat_bin()` using `bins = 30`. Pick better value `binwidth`.

![](co2_model_files/figure-gfm/unnamed-chunk-15-1.png)<!-- -->

``` r
# Interpretation: p-value is < 0.05. This means that the residual distribution is skewed (the dataset has some extremely low or high co2_emission_g_km). The visualisation of the residuals shows that the distribution is skewed to the right.
```

``` r
# Goldfeld-Quant Test - Heteroskedasticity/ Homoskedasticity

gqtest(model_cat)
```

    ## 
    ##  Goldfeld-Quandt test
    ## 
    ## data:  model_cat
    ## GQ = 1.0509, df1 = 3121, df2 = 3121, p-value = 0.08278
    ## alternative hypothesis: variance increases from segment 1 to 2

``` r
# Interpretation: GQ = 1.05 This means that the variance in the second group is slightly higher than the first group. The p-value is > 0.05. This means that the difference in variance is NOT unusual and tiny, meaning the two groups had the almost the same variance. Homoskedasticity is present.
```

``` r
# Durbin-Watson Test - Autocorrelation

dwtest(model_cat)
```

    ## 
    ##  Durbin-Watson test
    ## 
    ## data:  model_cat
    ## DW = 0.93172, p-value < 0.00000000000000022
    ## alternative hypothesis: true autocorrelation is greater than 0

``` r
resid_tibble_cat <- tibble(fitted = fitted(model_cat), 
                           residual = residuals(model_cat))

ggplot(resid_tibble_cat,
       aes(x = fitted, y = residual)) +
  geom_point() +
  labs(title = "Residuals Distribution - Numerical Variables")
```

![](co2_model_files/figure-gfm/unnamed-chunk-17-1.png)<!-- -->

``` r
# Interpretation: p-value < 0.05. Autocorrelation does not exist.
```

## Combined Variables

### Model

``` r
model_com <- lm(co2_emissions_g_km ~ engine_size_l + fuel_type,
                data = co2_data)

summary(model_com)
```

    ## 
    ## Call:
    ## lm(formula = co2_emissions_g_km ~ engine_size_l + fuel_type, 
    ##     data = co2_data)
    ## 
    ## Residuals:
    ##      Min       1Q   Median       3Q      Max 
    ## -110.536  -17.842   -1.628   18.025  137.872 
    ## 
    ## Coefficients:
    ##               Estimate Std. Error t value             Pr(>|t|)    
    ## (Intercept)   141.6757     2.6161  54.155 < 0.0000000000000002 ***
    ## engine_size_l  36.9424     0.2927 126.223 < 0.0000000000000002 ***
    ## fuel_typeE    -18.7145     3.0530  -6.130       0.000000000933 ***
    ## fuel_typeN    -61.6685    30.5236  -2.020               0.0434 *  
    ## fuel_typeX    -10.4956     2.5704  -4.083       0.000044956511 ***
    ## fuel_typeZ     -2.8460     2.5882  -1.100               0.2715    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 30.42 on 6276 degrees of freedom
    ## Multiple R-squared:  0.737,  Adjusted R-squared:  0.7368 
    ## F-statistic:  3517 on 5 and 6276 DF,  p-value: < 0.00000000000000022

``` r
plot(model_com)
```

    ## Warning: not plotting observations with leverage one:
    ##   2233

![](co2_model_files/figure-gfm/unnamed-chunk-18-1.png)<!-- -->![](co2_model_files/figure-gfm/unnamed-chunk-18-2.png)<!-- -->![](co2_model_files/figure-gfm/unnamed-chunk-18-3.png)<!-- -->![](co2_model_files/figure-gfm/unnamed-chunk-18-4.png)<!-- -->

``` r
vif(model_com) # no multicollinearity
```

    ##                   GVIF Df GVIF^(1/(2*Df))
    ## engine_size_l 1.083712  1        1.041015
    ## fuel_type     1.083712  4        1.010100

``` r
hist(model_com$residuals)
```

![](co2_model_files/figure-gfm/unnamed-chunk-18-5.png)<!-- -->
Interpretation: Baseline fuel_type - Diesel

Intercept = 141.67. This is the expected co2_emissions_g_km for the
baseline (Diesel and 0 engine_size_l).

Residual standard error = 30.42. So the “typical” difference between the
predicted value and the actual value is on average 30.42 g per km.

Adjusted R-squared is 0.73. So 73% of the differences in
co2_emission_g_km can be explained by fuel_type and engine_size_l.

**Engine Size Coefficients** The coefficient for engine_size_l is 36.94.
This means that for every litre increase in engine size, the co2
emission increase by 36.94 g/km. Std error for engine_size_l is 0.29,
meaning that if we were to re-ran the regression model with random
sample, the coefficient would be between 36.65 and 37.23.

t-value and p-value are above 2 and below 0.05. This means that the
effects are real and unlikely due to random noise.

**Fuel Type Coefficients** The coefficient for fuel_typeX (regular
gasoline) is -10.49. This means that co2 emission is 10.49 lower on cars
with regular gasoline, controlling for engine size. Std error is 2.57,
meaning that if we were to re-ran the regression model with random
sample, the coefficient would be between -13.06 and -7.92.

t-value and p-value for all fuel types except for fuel_typeZ (premium
gasoline) are less than -2 and below 0.05. This means that the effects
are real and unlikely due to random noise.

### Residuals diagnostics for combined model

``` r
#Shapiro Test - Distribution of Residual Curve

set.seed(123)
resid_sample_com <- sample(model_com$residuals, 5000)
shapiro.test(resid_sample_com) # The max observations for shapiro test is 5000. Our regression model is made from over 6000 observations
```

    ## 
    ##  Shapiro-Wilk normality test
    ## 
    ## data:  resid_sample_com
    ## W = 0.98314, p-value < 0.00000000000000022

``` r
ggplot(tibble(residuals = resid_sample_com), aes(x = residuals)) +
  geom_histogram() +
  labs(title = "Histogram of Sampled Residual", x = "Residuals", y = "Count")
```

    ## `stat_bin()` using `bins = 30`. Pick better value `binwidth`.

![](co2_model_files/figure-gfm/unnamed-chunk-19-1.png)<!-- -->

``` r
# Interpretation: p-value is < 0.05. This means that the residual distribution is skewed (the dataset has some extremely low or high co2_emission_g_km). The visualisation of the residuals shows that the distribution is almost a normal one.
```

``` r
# Goldfeld-Quant Test - Heteroskedasticity/ Homoskedasticity

gqtest(model_com)
```

    ## 
    ##  Goldfeld-Quandt test
    ## 
    ## data:  model_com
    ## GQ = 0.99563, df1 = 3135, df2 = 3135, p-value = 0.5488
    ## alternative hypothesis: variance increases from segment 1 to 2

``` r
# Interpretation: GQ = 0.99 This means that the variance in the second group is about 99% smaller of the variance in the first group. The p-value is > 0.05. This means that the difference in variance is NOT unusual and tiny, meaning the two groups had the almost the same variance. Homoskedasticity is present.
```

``` r
# Durbin-Watson Test - Autocorrelation

dwtest(model_com)
```

    ## 
    ##  Durbin-Watson test
    ## 
    ## data:  model_com
    ## DW = 0.95085, p-value < 0.00000000000000022
    ## alternative hypothesis: true autocorrelation is greater than 0

``` r
resid_tibble_com <- tibble(fitted = fitted(model_com), 
                       residual = residuals(model_com))

ggplot(resid_tibble_com,
       aes(x = fitted, y = residual)) +
  geom_point()
```

![](co2_model_files/figure-gfm/unnamed-chunk-21-1.png)<!-- -->

``` r
# Interpretation: p-value < 0.05. Autocorrelation does not exist.
```

# In conclusion, and based on the models we have, our combined model is the best firt our research questions.
