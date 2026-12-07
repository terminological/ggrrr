# Distributions and normal mixtures

## Specify a distribution on the original scale

The reparameterised distributions follow R’s naming convention. The
prefixes `d`, `p`, `q` and `r` give the density or mass, cumulative
probability, quantile and random draws, respectively.

| Distribution | Function family | Parameters |
|----|----|----|
| Log-normal | [`dlnorm2()`](https://terminological.github.io/ggrrr/reference/dlnorm2.md), [`plnorm2()`](https://terminological.github.io/ggrrr/reference/plnorm2.md), [`qlnorm2()`](https://terminological.github.io/ggrrr/reference/qlnorm2.md), [`rlnorm2()`](https://terminological.github.io/ggrrr/reference/rlnorm2.md) | Mean and standard deviation on the original scale |
| Gamma | [`dgamma2()`](https://terminological.github.io/ggrrr/reference/dgamma2.md), [`pgamma2()`](https://terminological.github.io/ggrrr/reference/pgamma2.md), [`qgamma2()`](https://terminological.github.io/ggrrr/reference/qgamma2.md), [`rgamma2()`](https://terminological.github.io/ggrrr/reference/rgamma2.md) | Mean and standard deviation |
| Negative binomial | [`dnbinom2()`](https://terminological.github.io/ggrrr/reference/dnbinom2.md), [`pnbinom2()`](https://terminological.github.io/ggrrr/reference/pnbinom2.md), [`qnbinom2()`](https://terminological.github.io/ggrrr/reference/qnbinom2.md), [`rnbinom2()`](https://terminological.github.io/ggrrr/reference/rnbinom2.md) | Mean and standard deviation |
| Beta | [`dbeta2()`](https://terminological.github.io/ggrrr/reference/dbeta2.md), [`pbeta2()`](https://terminological.github.io/ggrrr/reference/pbeta2.md), [`qbeta2()`](https://terminological.github.io/ggrrr/reference/qbeta2.md), [`rbeta2()`](https://terminological.github.io/ggrrr/reference/rbeta2.md) | Mean probability and relative variability `kappa` |

For example, if a positive measurement has a mean of 10 and a standard
deviation of 3, work with those values throughout.

``` r

limits <- ggrrr::qlnorm2(c(0.025, 0.975), mean = 10, sd = 3)
limits
#> [1]  5.387753 17.028085
ggrrr::plnorm2(limits, mean = 10, sd = 3)
#> [1] 0.025 0.975

ggrrr::qgamma2(c(0.1, 0.9), mean = 10, sd = 3)
#> [1]  6.399146 13.985512
ggrrr::qnbinom2(c(0.1, 0.9), mean = 10, sd = 5)
#> [1]  4 17
ggrrr::qbeta2(c(0.1, 0.9), prob = 0.4, kappa = 0.2)
#> [1] 0.3331450 0.4678617
```

## Draw categories and wedge-distributed values

[`rbern()`](https://terminological.github.io/ggrrr/reference/rbern.md)
returns logical draws.
[`rcategorical()`](https://terminological.github.io/ggrrr/reference/rcategorical.md)
normalises the supplied weights and can return named categories as a
factor. The wedge family includes
[`qwedge()`](https://terminological.github.io/ggrrr/reference/qwedge.md)
and
[`rwedge()`](https://terminological.github.io/ggrrr/reference/rwedge.md)
for quantiles and draws on the unit interval. A positive slope `a` tilts
the density towards larger values.

``` r

set.seed(36)
ggrrr::rbern(6, prob = 0.4)
#> [1] FALSE FALSE FALSE  TRUE FALSE  TRUE
ggrrr::rcategorical(6, prob = c(low = 1, middle = 3, high = 2), factor = TRUE)
#> [1] high   middle low    middle middle middle
#> Levels: low middle high
ggrrr::qwedge(c(0.25, 0.5, 0.75), a = 0.4)
#> [1] 0.2912878 0.5495098 0.7838822
```

## Combine normal distributions

Use mixture quantiles when observations can come from more than one
component. Specify a mean, standard deviation and optional weight for
each component. The mixture CDF averages the component CDFs using their
relative weights, and its quantiles come from the combined CDF.

``` r

means <- c(8, 12)
sds <- c(1, 2)
weights <- c(1, 3)

bounds <- ggrrr::qmixnorm(c(0.025, 0.5, 0.975), means, sds, weights)
bounds
#>   q.0.025     q.0.5   q.0.975 
#>  6.333130  9.332774 15.289506
round(ggrrr::pmixnorm(bounds, means, sds, weights), 3)
#> q.0.025   q.0.5 q.0.975 
#>   0.025   0.500   0.975
```

[`pmixnorm()`](https://terminological.github.io/ggrrr/reference/pmixnorm.md)
and
[`qmixnorm()`](https://terminological.github.io/ggrrr/reference/qmixnorm.md)
are deprecated package aliases. For new code, import the mixture
standalone and use
[`.pmixnorm()`](https://terminological.github.io/ggrrr/reference/dot-pmixnorm.md)
and
[`.qmixnorm()`](https://terminological.github.io/ggrrr/reference/dot-qmixnorm.md).

## Use the standalones

``` r

pkgtools::use_standalone("terminological/ggrrr", "distributions")
pkgtools::use_standalone("terminological/ggrrr", "mixture-distributions")
```

The distribution functions above keep their names in the copied file.
The mixture standalone also supplies probability and quantile helpers
for log-normal, gamma and beta mixtures.
