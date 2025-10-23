Writing function
================
Rene Chi
2025-10-23

``` r
library(tidyverse)
```

    ## ── Attaching core tidyverse packages ──────────────────────── tidyverse 2.0.0 ──
    ## ✔ dplyr     1.1.4     ✔ readr     2.1.5
    ## ✔ forcats   1.0.0     ✔ stringr   1.5.1
    ## ✔ ggplot2   3.5.2     ✔ tibble    3.3.0
    ## ✔ lubridate 1.9.4     ✔ tidyr     1.3.1
    ## ✔ purrr     1.1.0     
    ## ── Conflicts ────────────────────────────────────────── tidyverse_conflicts() ──
    ## ✖ dplyr::filter() masks stats::filter()
    ## ✖ dplyr::lag()    masks stats::lag()
    ## ℹ Use the conflicted package (<http://conflicted.r-lib.org/>) to force all conflicts to become errors

``` r
library(rvest)
```

    ## 
    ## Attaching package: 'rvest'
    ## 
    ## The following object is masked from 'package:readr':
    ## 
    ##     guess_encoding

``` r
library(readxl)
library(httr)
```

## Start small!

Everyone love Z scores

``` r
x_vec = rnorm(20, 10, 3.5)

(x_vec - mean(x_vec)/sd(x_vec))
```

    ##  [1]  9.492832  2.011240  4.010422  6.264561  6.393484  6.132232  2.888499
    ##  [8]  6.847175  3.753493  7.682005 12.028221  4.757987  6.287549  8.838937
    ## [15]  8.679589  4.491767  5.958557  3.764322 10.989332 11.801221

Write a function to compute z scores.

``` r
z_scores = function(x){
  
  if(!is.numeric(x)) {
    error("The input x should be numeric")
  }
  
  if(length(x) < 5){
    stop("Only compute z scores when the input has 5 or more numbers")
  }
  
  z = (x - mean(x)) / sd(x)
  z
}
```

Let’s try our function

``` r
z_scores(x = x_vec)
```

    ##  [1]  0.97513216 -1.59447984 -0.90784484 -0.13364292 -0.08936324 -0.17909236
    ##  [7] -1.29317819  0.06646035 -0.99608906  0.35318941  1.84593169 -0.65108780
    ## [13] -0.12574751  0.75054692  0.69581738 -0.74252324 -0.23874264 -0.99236979
    ## [19]  1.48911689  1.76796662

``` r
num_vec = rnorm(123, 14, 0.4)

z_scores(x = num_vec)
```

    ##   [1]  0.816153391 -0.532586596 -0.218271978  1.326708858 -0.935055525
    ##   [6] -1.990139231  1.791502559  0.308706464 -0.839643904 -0.910360740
    ##  [11] -0.893810503 -0.391533761 -0.418367857  1.149485813  0.939610372
    ##  [16] -1.398690291 -1.257472642  0.106955386  0.305504869  2.182390777
    ##  [21]  0.852044290 -0.953383543  0.662132600 -1.692394799 -0.199954042
    ##  [26]  1.065421716 -0.545327313 -0.049249610 -1.654641113 -0.804587811
    ##  [31]  0.570113787  0.952946265  0.870928329  0.575666770  1.035694075
    ##  [36] -0.974670982 -0.119018024 -1.940070716 -0.700079919  0.320931866
    ##  [41]  0.476871027  0.006101211  0.124444116  1.321246189  1.547230334
    ##  [46] -1.197402646 -0.350009935  0.022012526  0.069764054  1.378876118
    ##  [51] -0.356693539 -0.598555072 -0.965794820 -1.045195613  0.305484782
    ##  [56] -0.495647512  0.089178374  0.259073280  0.156928724  0.415461834
    ##  [61]  0.813024062  0.462904001 -0.073826777  0.404868577  0.821117954
    ##  [66] -1.294135358  0.461956956  1.023435438 -0.394383402  1.333643651
    ##  [71] -1.202975148 -1.338295263  1.880180393  1.001900847 -0.069213239
    ##  [76] -0.539982541 -1.184679767 -1.241088041 -0.192300209  0.126481180
    ##  [81] -0.991193291  0.134139083  0.626949656 -1.518524449  0.316003782
    ##  [86] -0.480254154  1.191345128  1.213063347  0.200343022  0.472668235
    ##  [91]  0.186430706  1.296825540  0.367369779  0.239987375  0.443596550
    ##  [96] -1.312664618 -1.160011216 -0.817911908  0.717151795  0.268804004
    ## [101] -2.087692617  0.494094723 -0.402579883 -0.838779124  1.867900028
    ## [106] -1.070744898 -0.220814531  1.620554422  0.515668973  0.388432259
    ## [111]  0.019287407 -1.937946021  1.745808288 -0.748592462 -1.612561563
    ## [116] -0.448372922 -2.218427927  1.215549594  1.948094148 -0.108701094
    ## [121] -0.446684767  1.423301882  1.133493687

Let’s break our function…

``` r
z_scores(3)
```

    ## Error in z_scores(3): Only compute z scores when the input has 5 or more numbers

## Let’s compute some stuff

Let’s compute and return the mean and sd of a numeric vector

``` r
mean_and_sd = function(x){
  if (!is.numeric(x)) {
    error("The input x should be numeric")
  }
  
  if (length(x) < 5) {
    stop("Only compute z scores when the input has 5 or more numbers")
  }
  mean_x = mean(x, na.rm = TRUE)
  sd_x = sd(x, na.rm = TRUE)
  
  tibble(
    mean = mean_x,
    sd = sd_x
  )
}

mean_and_sd(x_vec)
```

    ## # A tibble: 1 × 2
    ##    mean    sd
    ##   <dbl> <dbl>
    ## 1  10.1  2.91

## Make up data

``` r
sim_df =
  tibble(
    x = rnorm(30, 3, 2)
  )

sim_df |> 
  summarize(
    mu_hat = mean(x),
    sigma_hat = sd(x)
  )
```

    ## # A tibble: 1 × 2
    ##   mu_hat sigma_hat
    ##    <dbl>     <dbl>
    ## 1   2.96      2.05

Write a function to do simulations

``` r
sim_mean_sd = function(n = 30, mu = 3, sigma = 2){
  sim_df =
  tibble(
    x = rnorm(n, mu, sigma)
  )

sim_df |> 
  summarize(
    mu_hat = mean(x),
    sigma_hat = sd(x)
  )
}
```

Let’s run this function.

``` r
sim_mean_sd(n = 3900) 
```

    ## # A tibble: 1 × 2
    ##   mu_hat sigma_hat
    ##    <dbl>     <dbl>
    ## 1   2.97      1.96

``` r
sim_mean_sd(50) ## 50 goes to the first parameter not have default value 
```

    ## # A tibble: 1 × 2
    ##   mu_hat sigma_hat
    ##    <dbl>     <dbl>
    ## 1   3.08      1.76

import LOTR data

``` r
fellowship_ring = 
  read_excel("./LotR_Words.xlsx", range = "B3:D6") |> 
  mutate(movie = "Fellowship of the Ring")

two_towers =
  read_excel("./LotR_Words.xlsx", range = "F3:H6") |> 
  mutate(movie = "Two towers")

return_of_the_king =
  read_excel("./LotR_Words.xlsx", range = "J3:L6") |> 
  mutate(movie = "Fellowship of the Ring")

lotr_df =
  bind_rows(fellowship_ring, two_towers, return_of_the_king) |>
  janitor::clean_names() |>
  pivot_longer(
    female:male,
    names_to = "sex",
    values_to = "words") |> 
  mutate(race = str_to_lower(race)) |> 
  select(movie, everything())
```

Turns this into a function

``` r
lotr_import = function(cell_range, movie_title) {
  
  df =
    read_excel("./LotR_Words.xlsx", range = cell_range) |> 
    mutate(movie = movie_title)
  
  df
}

fellowship = lotr_import(cell_range = "B3:D6", movie_title = "Fellowship")
two_towers = lotr_import(cell_range = "F3:H6", movie_title = "Two Towers")
return = lotr_import(cell_range = "J3:L6", movie_title = "Return")

bind_rows(fellowship, two_towers, return)
```

    ## # A tibble: 9 × 4
    ##   Race   Female  Male movie     
    ##   <chr>   <dbl> <dbl> <chr>     
    ## 1 Elf      1229   971 Fellowship
    ## 2 Hobbit     14  3644 Fellowship
    ## 3 Man         0  1995 Fellowship
    ## 4 Elf       331   513 Two Towers
    ## 5 Hobbit      0  2463 Two Towers
    ## 6 Man       401  3589 Two Towers
    ## 7 Elf       183   510 Return    
    ## 8 Hobbit      2  2673 Return    
    ## 9 Man       268  2459 Return

``` r
nsduh_url = "http://samhda.s3-us-gov-west-1.amazonaws.com/s3fs-public/field-uploads/2k15StateFiles/NSDUHsaeShortTermCHG2015.htm"

nsduh_html = read_html(nsduh_url)

data_marj = 
  nsduh_html |> 
  html_table() |> 
  nth(1) |>
  slice(-1) |> 
  select(-contains("P Value")) |>
  pivot_longer(
    -State,
    names_to = "age_year", 
    values_to = "percent") |>
  separate(age_year, into = c("age", "year"), sep = "\\(") |>
  mutate(
    year = str_replace(year, "\\)", ""),
    percent = str_replace(percent, "[a-c]$", ""),
    percent = as.numeric(percent)) |>
  filter(!(State %in% c("Total U.S.", "Northeast", "Midwest", "South", "West")))
```

write an import function

``` r
nsduh_import = function(html, table_num) {
  data =
    html |> 
    html_table() |> 
    nth(table_num) |>
    slice(-1) |> 
    select(-contains("P Value")) |>
    pivot_longer(
      -State,
      names_to = "age_year", 
      values_to = "percent") |>
    separate(age_year, into = c("age", "year"), sep = "\\(") |>
    mutate(
      year = str_replace(year, "\\)", ""),
      percent = str_replace(percent, "[a-c]$", ""),
      percent = as.numeric(percent),
      name = table_name) |>
    filter(!(State %in% c("Total U.S.", "Northeast", "Midwest", "South", "West")))
  
  data
}
```
