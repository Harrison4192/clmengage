
<!-- README.md is generated from README.Rmd. Edit this file and knit it. -->

# marketengage

<!-- badges: start -->

[![R-CMD-check](https://github.com/Harrison4192/marketengage/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/Harrison4192/marketengage/actions/workflows/R-CMD-check.yaml)
[![pkgdown](https://github.com/Harrison4192/marketengage/actions/workflows/pkgdown.yaml/badge.svg)](https://github.com/Harrison4192/marketengage/actions/workflows/pkgdown.yaml)
<!-- badges: end -->

`marketengage` is a modular R package for studying whether engagement
and reach in other channels differ before and after marketing exposure.
It keeps product matching, time-window construction, analysis-unit
definitions, missing-value handling, and statistical summaries explicit
and reusable.

The package supports:

- symmetric 14-, 30-, 60-, or custom-day windows;
- strict same-product and same-entity activity matching;
- content-item, interaction, and content-pack analysis units;
- overall, message, message-pair, duration, content-count, threshold,
  and segment analyses;
- paired activity and reach tests;
- dynamic analysis periods with complete activity coverage; and
- deterministic fictional data for examples, testing, and training.

## Installation

``` r
# install.packages("pak")
pak::pak("Harrison4192/marketengage")
```

## Example

``` r
library(marketengage)

synthetic <- simulate_marketing_project(n_entities = 40, seed = 42)

result <- run_marketing_analysis(
  exposure = synthetic$exposure,
  activity = synthetic$activity,
  config = marketing_config(
    windows = c(`2 weeks` = 14, `1 month` = 30, `2 months` = 60),
    duration_threshold = 60
  )
)

result
```

    ## <marketing_analysis>
    ##   exposure period: 2026-01-01 to 2026-03-31
    ##   activity reference: 2025-11-02 to 2026-05-30
    ##   products: ALPHA, BETA, GAMMA
    ##   result tables: 13

``` r
head(result$overall)
```

    ## # A tibble: 6 × 17
    ##   product window_days window_label activity units entities before_total
    ##   <chr>         <int> <fct>        <chr>    <int>    <int>        <int>
    ## 1 ALPHA            14 14 days      bplus      152       32           25
    ## 2 ALPHA            14 14 days      edetail    152       32           33
    ## 3 ALPHA            14 14 days      fue        152       32           16
    ## 4 ALPHA            14 14 days      webinar    152       32           11
    ## 5 ALPHA            30 30 days      bplus      152       32           38
    ## 6 ALPHA            30 30 days      edetail    152       32           57
    ## # ℹ 10 more variables: after_total <int>, activity_change <dbl>,
    ## #   activity_change_per_100_units <dbl>, reach_before <dbl>, reach_after <dbl>,
    ## #   reach_change_pp <dbl>, reach_discordant_units <int>,
    ## #   activity_p_value <dbl>, reach_p_value <dbl>, direction <chr>

``` r
head(result$message_pair)
```

    ## # A tibble: 6 × 19
    ##   product window_days window_label message_1 message_2 activity units entities
    ##   <chr>         <int> <fct>        <chr>     <chr>     <chr>    <int>    <int>
    ## 1 ALPHA            14 14 days      Efficacy  Safety    bplus        6        6
    ## 2 ALPHA            14 14 days      Efficacy  Safety    edetail      6        6
    ## 3 ALPHA            14 14 days      Efficacy  Safety    fue          6        6
    ## 4 ALPHA            14 14 days      Efficacy  Safety    webinar      6        6
    ## 5 ALPHA            30 30 days      Efficacy  Safety    bplus        6        6
    ## 6 ALPHA            30 30 days      Efficacy  Safety    edetail      6        6
    ## # ℹ 11 more variables: before_total <int>, after_total <int>,
    ## #   activity_change <dbl>, activity_change_per_100_units <dbl>,
    ## #   reach_before <dbl>, reach_after <dbl>, reach_change_pp <dbl>,
    ## #   reach_discordant_units <int>, activity_p_value <dbl>, reach_p_value <dbl>,
    ## #   direction <chr>

Use the high-level runner for the complete methodology or compose the
exported unit builders, window matcher, and analysis modules for a
narrower study. See the [workflow
article](https://harrison4192.github.io/marketengage/articles/marketengage-workflow.html)
and [methodology
reference](https://harrison4192.github.io/marketengage/articles/methodology.html).
