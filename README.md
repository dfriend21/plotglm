
## `plotglm`

Provides functions for plotting the predicted values for 1- and
2-covariate GLMs.

### Installation

``` r
# first install the 'remotes' package if you don't have it already
install.packages("remotes")
remotes::install_github("dfriend21/plotglm")
```

### Usage

The primary function is `plot_glm()` - this function can be used with
both 1- and 2-covariate GLMs. Run `?plot_glm` for more details.

``` r
library(plotglm)
mod <- glm(vs ~ mpg, data = mtcars, family = binomial)
plot_glm(mod)
```

![](README_files/figure-gfm/unnamed-chunk-1-1.png)<!-- -->

``` r
mod <- glm(vs ~ mpg + disp, data = mtcars, family = binomial)
plot_glm(mod)
```

![](README_files/plotglm_3d.png)
