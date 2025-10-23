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

    ##  [1]  2.933774  6.170514  7.860616 11.873054  6.628946 12.762528  7.975735
    ##  [8] 10.787888  5.531067  5.451444  3.097642  4.832886  5.125810 18.786779
    ## [15]  6.136034 11.944897  4.969429  4.280928  5.743880 11.763992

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

    ##  [1] -1.19289063 -0.38835183  0.03174774  1.02909749 -0.27440189  1.25018912
    ##  [7]  0.06036220  0.75936363 -0.54729571 -0.56708728 -1.15215888 -0.72083869
    ## [13] -0.64802829  2.74760450 -0.39692242  1.04695524 -0.68689891 -0.85803603
    ## [19] -0.49439794  1.00198858

``` r
num_vec = rnorm(123, 14, 0.4)

z_scores(x = num_vec)
```

    ##   [1]  0.61639633  0.95724444  0.55743502 -0.27566935 -1.05088187 -0.55036715
    ##   [7]  0.85754205  0.98967668  0.32913194 -0.39528045  1.24405319 -0.37188828
    ##  [13]  1.58011145 -0.69513125  0.48575077 -1.00083898 -0.16608615 -0.50048760
    ##  [19] -0.05363459 -1.83805616  0.91052345  0.35774062 -0.42526698  0.36940465
    ##  [25]  0.75372657 -0.44037788 -1.40811990  0.43454664  0.45598680  0.69649960
    ##  [31] -0.59379854  1.12752132 -1.69401727 -0.08814598  0.29534143 -0.96239442
    ##  [37]  1.53528800  0.70794049 -0.04460369 -0.33759941 -1.98663899  0.06002742
    ##  [43] -0.25949508  1.26951135 -0.49386913  0.04994882 -1.27655947  0.48527393
    ##  [49] -0.79964050 -0.34115984  0.80238999  0.86886762 -1.19976493 -1.14979745
    ##  [55]  0.41272109 -1.39244229 -0.78951886 -2.19164364 -2.49517936 -1.06647016
    ##  [61] -0.64226041 -0.25051399  0.56124672 -1.73885409 -0.70434567  0.50829078
    ##  [67]  0.93294907 -0.46038156  0.37282104  1.32492220 -1.05531550  1.21116453
    ##  [73] -1.34126238  0.74926069  0.55424545 -1.52598323  0.14798724  0.05178284
    ##  [79]  1.18738178  2.88918305 -0.24177715  1.08488234  0.28916475  0.39454614
    ##  [85] -1.24251886 -0.87835972  0.55821776 -0.72403744  0.96593991 -0.94029729
    ##  [91] -1.37417743 -0.54018086  0.37098707  0.41316486 -0.80400430 -1.73485212
    ##  [97]  0.30715631  0.47002036 -0.42969712  2.52884594 -0.45477480  0.44514899
    ## [103]  0.62954899 -0.49679542  2.04408401  1.44693034 -1.32144759 -0.16181959
    ## [109]  1.74132427  0.37582029  0.71264438  0.26104731  1.17376269  0.22696857
    ## [115]  1.24937592  0.52867878 -0.30898344 -0.97403468 -1.29876749  0.41676508
    ## [121]  0.43163320  1.63010974 -0.41833733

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
    ## 1  10.3  4.02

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
    ## 1   2.84      2.37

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
    ## 1   3.00      1.97

``` r
sim_mean_sd(50) ## 50 goes to the first parameter not have default value 
```

    ## # A tibble: 1 × 2
    ##   mu_hat sigma_hat
    ##    <dbl>     <dbl>
    ## 1   3.40      1.93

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
      percent = as.numeric(percent) ) |>
    filter(!(State %in% c("Total U.S.", "Northeast", "Midwest", "South", "West")))
  
  data
}

nsduh_import(nsduh_html, table_num = 1)
```

    ## # A tibble: 510 × 4
    ##    State   age   year      percent
    ##    <chr>   <chr> <chr>       <dbl>
    ##  1 Alabama 12+   2013-2014    9.98
    ##  2 Alabama 12+   2014-2015    9.6 
    ##  3 Alabama 12-17 2013-2014    9.9 
    ##  4 Alabama 12-17 2014-2015    9.71
    ##  5 Alabama 18-25 2013-2014   27.0 
    ##  6 Alabama 18-25 2014-2015   26.1 
    ##  7 Alabama 26+   2013-2014    7.1 
    ##  8 Alabama 26+   2014-2015    6.81
    ##  9 Alabama 18+   2013-2014    9.99
    ## 10 Alabama 18+   2014-2015    9.59
    ## # ℹ 500 more rows
