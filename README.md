## `plotglm`

Provides functions for plotting the predicted values for 1- and 2-covariate GLMs.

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